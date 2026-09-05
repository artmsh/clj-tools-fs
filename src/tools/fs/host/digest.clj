(ns tools.fs.host.digest
  "Vendored digest algorithms backing `tools.fs.hash`'s `:blake3`
  (default, charter art/clj-tools-fs#1 decision 7) and `:sha-256` (JDK
  native) options.

  JVM Clojure + Babashka only, deliberately not `.cljc`: BLAKE3 needs
  32-bit wraparound arithmetic (`long` masked to `0xFFFFFFFF` throughout,
  to dodge `int` sign headaches — perf is not the point here, a correct
  port is) that clz's runtime doesn't support yet — probed directly
  (`int-array` is an undefined var under clz v48). `tools.fs.hash`
  is the portable alg-tag layer that clz (and everything else) can load
  regardless; decision 13's clz host does not fall back to this namespace
  at all — `tools.fs.host.clz` calls clz's own `crypto/blake3` /
  `fs/hash-file`, accelerated in Zig (art/clz#341), and
  `tools.fs.host.clz-test` pins those against this implementation's
  values so the two stay in agreement.

  BLAKE3: unkeyed default-hash mode only (`tools.fs` never needs
  keyed_hash or derive_key) operating on a fully-materialized byte
  array — `hash-file` reads a whole file into memory before calling
  this, so the simpler whole-input recursive tree definition applies
  directly (`hash-subtree`, splitting at the largest power-of-two chunk
  count below the total) rather than the incremental
  chaining-value-stack construction a streaming hasher needs. Verified
  against the official BLAKE3 test vectors — see
  `test/tools/fs/host/digest_test.clj` and
  `test/tools/fs/host/blake3_vectors.edn`."
  (:import [java.security MessageDigest]))

;; ---------------------------------------------------------------------
;; BLAKE3 constants

(def ^:private iv
  (long-array [0x6A09E667 0xBB67AE85 0x3C6EF372 0xA54FF53A
               0x510E527F 0x9B05688C 0x1F83D9AB 0x5BE0CD19]))

(def ^:private msg-permutation [2 6 3 10 7 0 4 13 1 11 12 5 9 14 15 8])

(def ^:private chunk-start-flag 1)
(def ^:private chunk-end-flag 2)
(def ^:private parent-flag 4)
(def ^:private root-flag 8)

(def ^:private chunk-len 1024)
(def ^:private block-len 64)

;; ---------------------------------------------------------------------
;; 32-bit-word compression function

(defn- u32 ^long [^long x] (bit-and x 0xFFFFFFFF))

(defn- rotr32 ^long [^long x ^long n]
  (u32 (bit-or (unsigned-bit-shift-right x n) (bit-shift-left x (- 32 n)))))

(defn- g! [^longs state a b c d mx my]
  (aset state a (u32 (+ (aget state a) (aget state b) mx)))
  (aset state d (rotr32 (bit-xor (aget state d) (aget state a)) 16))
  (aset state c (u32 (+ (aget state c) (aget state d))))
  (aset state b (rotr32 (bit-xor (aget state b) (aget state c)) 12))
  (aset state a (u32 (+ (aget state a) (aget state b) my)))
  (aset state d (rotr32 (bit-xor (aget state d) (aget state a)) 8))
  (aset state c (u32 (+ (aget state c) (aget state d))))
  (aset state b (rotr32 (bit-xor (aget state b) (aget state c)) 7)))

(defn- round! [^longs state ^longs m]
  (g! state 0 4 8 12 (aget m 0) (aget m 1))
  (g! state 1 5 9 13 (aget m 2) (aget m 3))
  (g! state 2 6 10 14 (aget m 4) (aget m 5))
  (g! state 3 7 11 15 (aget m 6) (aget m 7))
  (g! state 0 5 10 15 (aget m 8) (aget m 9))
  (g! state 1 6 11 12 (aget m 10) (aget m 11))
  (g! state 2 7 8 13 (aget m 12) (aget m 13))
  (g! state 3 4 9 14 (aget m 14) (aget m 15)))

(defn- permute ^longs [^longs m]
  (let [m2 (long-array 16)]
    (dotimes [i 16] (aset m2 i (aget m ^long (nth msg-permutation i))))
    m2))

(defn- compress
  "Full 16-word compression output — the raw state after 7 rounds and the
  final feed-forward XOR. Callers take either the first 8 words (a
  chaining value, for chunk/parent chaining) or all 16 (64 bytes of XOF
  output, for the finalized root call)."
  ^longs [^longs cv ^longs block-words counter blen flags]
  (let [state (long-array 16)]
    (dotimes [i 8] (aset state i (aget cv i)))
    (aset state 8 (aget iv 0)) (aset state 9 (aget iv 1))
    (aset state 10 (aget iv 2)) (aset state 11 (aget iv 3))
    (aset state 12 (u32 counter))
    (aset state 13 (u32 (unsigned-bit-shift-right counter 32)))
    (aset state 14 blen)
    (aset state 15 flags)
    (loop [m block-words, round 0]
      (round! state m)
      (when (< round 6)
        (recur (permute m) (inc round))))
    (dotimes [i 8]
      (aset state i (bit-xor (aget state i) (aget state (+ i 8))))
      (aset state (+ i 8) (bit-xor (aget state (+ i 8)) (aget cv i))))
    state))

(defn- first8 ^longs [^longs state16]
  (let [out (long-array 8)]
    (dotimes [i 8] (aset out i (aget state16 i)))
    out))

;; ---------------------------------------------------------------------
;; bytes <-> little-endian 32-bit words

(defn- ub ^long [b] (bit-and (long b) 0xFF))

(defn- pad64 ^bytes [^bytes input ^long off ^long len]
  (let [out (byte-array 64)]
    (when (pos? len) (System/arraycopy input off out 0 len))
    out))

(defn- words16 ^longs [^bytes padded]
  (let [m (long-array 16)]
    (dotimes [i 16]
      (let [base (* i 4)]
        (aset m i (bit-or (ub (aget padded base))
                           (bit-shift-left (ub (aget padded (+ base 1))) 8)
                           (bit-shift-left (ub (aget padded (+ base 2))) 16)
                           (bit-shift-left (ub (aget padded (+ base 3))) 24)))))
    m))

;; ---------------------------------------------------------------------
;; chunk / parent "Output" descriptors — unresolved compress-function
;; inputs. Resolved to a chaining value (`cv-of`, non-root: for tree
;; merging) or to output bytes (`digest`, root only: adds ROOT flag and
;; uses the output-block counter, always 0 — `tools.fs` only ever
;; needs the default 32-byte hash, the first output block).

(defn- chunk-output [^bytes input ^long start ^long len ^long chunk-idx]
  (let [nblocks (max 1 (long (Math/ceil (/ (double len) block-len))))]
    (loop [cv iv, i 0]
      (let [boff (* i block-len)
            blen (max 0 (min block-len (- len boff)))
            words (words16 (pad64 input (+ start boff) blen))
            last? (= i (dec nblocks))
            flags (cond-> 0
                    (= i 0) (bit-or chunk-start-flag)
                    last? (bit-or chunk-end-flag))]
        (if last?
          {:input-cv cv :block-words words :counter chunk-idx :block-len blen :flags flags}
          (recur (first8 (compress cv words chunk-idx block-len flags)) (inc i)))))))

(defn- cv-of ^longs [{:keys [input-cv block-words counter block-len flags]}]
  (first8 (compress input-cv block-words counter block-len flags)))

(defn- parent-output [^longs left-cv ^longs right-cv]
  (let [words (long-array 16)]
    (dotimes [i 8] (aset words i (aget left-cv i)))
    (dotimes [i 8] (aset words (+ i 8) (aget right-cv i)))
    {:input-cv iv :block-words words :counter 0 :block-len block-len :flags parent-flag}))

(defn- hash-subtree [^bytes input ^long start ^long len ^long chunk-idx]
  (if (<= len chunk-len)
    (chunk-output input start len chunk-idx)
    (let [total-chunks (long (Math/ceil (/ (double len) chunk-len)))
          left-chunks (Long/highestOneBit (dec total-chunks))
          split (* left-chunks chunk-len)
          left (hash-subtree input start split chunk-idx)
          right (hash-subtree input (+ start split) (- len split) (+ chunk-idx left-chunks))]
      (parent-output (cv-of left) (cv-of right)))))

(defn digest
  "32-byte BLAKE3 digest of `input` (unkeyed default hash mode), as a byte
  array."
  ^bytes [^bytes input]
  (let [len (alength input)
        out (hash-subtree input 0 len 0)
        ;; root finalization: same input-cv/block-words/block-len as the
        ;; last chaining-value compression would use, ROOT flag added, and
        ;; the counter here is the XOF output-block index (always 0 for
        ;; the default 32-byte hash — the first 8 of the 16 output words).
        state (compress (:input-cv out) (:block-words out) 0 (:block-len out)
                         (bit-or (:flags out) root-flag))
        result (byte-array 32)]
    (dotimes [i 8]
      (let [w (aget state i)]
        (aset result (* i 4) (unchecked-byte w))
        (aset result (+ (* i 4) 1) (unchecked-byte (unsigned-bit-shift-right w 8)))
        (aset result (+ (* i 4) 2) (unchecked-byte (unsigned-bit-shift-right w 16)))
        (aset result (+ (* i 4) 3) (unchecked-byte (unsigned-bit-shift-right w 24)))))
    result))

;; ---------------------------------------------------------------------
;; public: hex-encoded digests

(defn- byte->hex ^String [b]
  (let [s (Integer/toHexString (bit-and (long b) 0xFF))]
    (if (= 1 (count s)) (str "0" s) s)))

(defn to-hex
  "Lowercase hex encoding of a byte array."
  ^String [^bytes bs]
  (apply str (map byte->hex bs)))

(defn blake3-hex
  "64-char lowercase hex BLAKE3 digest of `input` (default unkeyed mode)."
  ^String [^bytes input]
  (to-hex (digest input)))

(defn sha256-hex
  "64-char lowercase hex SHA-256 digest of `input`, via the JDK's own
  `MessageDigest` (no vendoring needed — every JVM ships one)."
  ^String [^bytes input]
  (to-hex (.digest (MessageDigest/getInstance "SHA-256") input)))
