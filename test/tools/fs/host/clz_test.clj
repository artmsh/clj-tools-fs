(ns tools.fs.host.clz-test
  "Real-disk integration tests for the clz `Host` adapter (art/clj-tools-fs#28,
  charter decision 13's last leg). Plain `.clj` and fenced the same way
  `tools.fs.host.jvm-test` is, mirror-image: this one is loaded *only* by
  the clz leg of `script/test-all.sh` and never by `clojure -M:test` or
  `bb test`, because every assertion below bottoms out in a clz builtin.

  Deliberately parallel to `tools.fs.host.jvm-test` rather than a subset:
  the whole point of a third host is that the same contracts hold on it.
  Where the two differ, the difference is asserted here explicitly (the
  capability map's `:parallel-hash? false`, and the three contracts
  `tools.fs.host.clz` enforces in Clojure because the builtin underneath
  is looser — see that namespace's docstring)."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [tools.fs :as fs]
            [tools.fs.hash :as hash]
            [tools.fs.host :as host]
            [tools.fs.host.clz :as clz]
            [tools.fs.journal :as journal]
            [tools.fs.oracle-replay :as replay]))

(def ^:private h (clz/host))

;; --- scratch trees ----------------------------------------------------
;; clz has no `Files/createTempDirectory` and no `java.io.File`; TMPDIR (or
;; /tmp) plus a pid+clock+counter name is the portable equivalent here.

(def ^:private tmp-counter (atom 0))

(defn- tmp-dir! []
  (let [base (or (sys/getenv "TMPDIR") "/tmp")
        base (if (str/ends-with? base "/") (subs base 0 (dec (count base))) base)
        path (str base "/clj-tools-fs-clz-test-"
                   (host/process-id h) "-" (host/now-ms h) "-" (swap! tmp-counter inc))]
    (host/make-dir! h path)
    path))

(defn- rm-tree!
  "Recursive teardown through the `Host` itself. clz *has* `fs/rm-tree`,
  but `fs` here is the alias for `tools.fs` — aliasing a namespace shadows
  the same-named builtin namespace on clz, so nothing in this file can
  reach `fs/...` builtins, only the adapter can. Doing teardown through
  the protocol is the honest version anyway: a leaked scratch tree would
  mean the adapter's own remove/list methods are broken."
  [path]
  (when-let [entry (host/lstat h path)]
    (if (= :dir (:type entry))
      (do (doseq [child (host/list-dir h path)] (rm-tree! (str path "/" child)))
          (host/remove-dir! h path))
      (host/remove-file! h path))))

(defmacro with-tmp-tree [[sym] & body]
  `(let [~sym (tmp-dir!)]
     (try ~@body (finally (rm-tree! ~sym)))))

(defn- threw? [f]
  (try (f) false (catch Exception _ true)))

;; --- snapshot ---------------------------------------------------------

(deftest snapshot-lstat-never-follows
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (host/make-symlink! h (str root "/link") "a.txt")
    (let [snap (fs/snapshot root {:host h})]
      (is (= :file (:type (fs/get-entry snap "a.txt"))))
      (is (= :symlink (:type (fs/get-entry snap "link"))))
      (is (= "a.txt" (:target (fs/get-entry snap "link"))))
      (is (= 5 (:size (fs/get-entry snap "a.txt")))))))

(deftest snapshot-does-not-recurse-through-symlinked-dirs
  (with-tmp-tree [root]
    (host/make-dir! h (str root "/real"))
    (spit (str root "/real/f.txt") "x")
    (host/make-symlink! h (str root "/alias") "real")
    (let [snap (fs/snapshot root {:host h})]
      (is (= :symlink (:type (fs/get-entry snap "alias"))))
      (is (some? (fs/get-entry snap "real/f.txt")))
      (is (nil? (fs/get-entry snap "alias/f.txt"))
          "walking a symlinked dir would have produced this entry"))))

(deftest lstat-carries-the-full-identity-tuple
  ;; `with-attrs`' hash memo keys on (alg dev ino size mtime-ms), so a
  ;; :dev/:ino that is absent or constant would silently break dedupe
  ;; rather than fail loudly.
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (spit (str root "/b.txt") "hello")
    (let [a (host/lstat h (str root "/a.txt"))
          b (host/lstat h (str root "/b.txt"))]
      (is (every? #(contains? a %) [:type :size :mtime-ms :mode :nlink :ino :dev]))
      (is (= 1 (:nlink a)))
      (is (= (:dev a) (:dev b)) "same volume")
      (is (not= (:ino a) (:ino b)) "distinct files have distinct inodes"))))

(deftest lstat-of-a-missing-path-is-nil-not-a-throw
  (with-tmp-tree [root]
    (is (nil? (host/lstat h (str root "/nope"))))
    (is (nil? (host/lstat h (str root "/nope/deeper"))))))

(deftest list-dir-returns-basenames-not-full-paths
  ;; clz's `fs/list-dir` yields full paths; the protocol wants basenames,
  ;; and `snapshot` joins them onto the parent itself — an unadapted
  ;; passthrough would produce "/tmp/x//tmp/x/a.txt" keys.
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "x")
    (host/make-dir! h (str root "/d"))
    (is (= ["a.txt" "d"] (sort (host/list-dir h root))))))

(deftest batched-walk-snapshots-exactly-what-the-per-entry-walk-does
  ;; `(clz/host)` batches through `fs/list-dir-stat` on clz v51+; the same
  ;; record with batching off takes `tools.fs/snapshot`'s per-entry path.
  ;; Every entry kind the walk distinguishes is here, symlinks of all three
  ;; flavours included, since `:target` is where the two paths differ most.
  (if-not (clz/batched-walk?)
    (println "   batched-walk test skipped — this clz predates art/clz#352 (needs v51+)")
    (with-tmp-tree [root]
      (host/make-dir! h (str root "/d"))
      (host/make-dir! h (str root "/d/e"))
      (host/make-dir! h (str root "/empty"))
      (spit (str root "/a.txt") "hello")
      (spit (str root "/d/e/deep.txt") "x")
      (host/make-symlink! h (str root "/to-file") "a.txt")
      (host/make-symlink! h (str root "/d/to-dir") "e")
      (host/make-symlink! h (str root "/dangling") "nope")
      (let [batched (fs/snapshot root {:host (clz/->ClzHost true false)})
            per-entry (fs/snapshot root {:host (clz/->ClzHost false false)})]
        (is (= ["a.txt" "d" "d/e" "d/e/deep.txt" "d/to-dir" "dangling" "empty" "to-file"]
               (keys batched)))
        (is (= per-entry batched))
        (is (= "nope" (:target (fs/get-entry batched "dangling"))))
        (is (= [["a.txt" (host/lstat h (str root "/a.txt"))]]
               (filter #(= "a.txt" (first %)) (host/list-dir-stat h root))))))))

(deftest realpath-and-read-link-are-the-only-following-primitives
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (host/make-symlink! h (str root "/link") "a.txt")
    (is (= "a.txt" (host/read-link h (str root "/link")))
        "verbatim target, not resolved and not joined against the parent")
    (is (str/ends-with? (host/realpath h (str root "/link")) "/a.txt"))
    (is (= (host/realpath h root) (host/realpath h (str root "/."))))))

;; --- adapted contracts ------------------------------------------------
;; The three places `tools.fs.host.clz` does work the builtin does not.

(deftest make-dir-refuses-an-existing-path-and-a-missing-parent
  ;; `fs/make-dir!` is mkdir-p and idempotent; `Host/make-dir!` is neither,
  ;; and `apply!`'s :mkdir leans on the difference (a silent mkdir-p would
  ;; paper over exactly the drift its :pre clause exists to catch).
  (with-tmp-tree [root]
    (host/make-dir! h (str root "/d"))
    (is (threw? #(host/make-dir! h (str root "/d")))
        "existing directory")
    (spit (str root "/f.txt") "x")
    (is (threw? #(host/make-dir! h (str root "/f.txt")))
        "existing file")
    (is (threw? #(host/make-dir! h (str root "/missing/deeper")))
        "missing parent — not silently mkdir-p'd")
    (is (nil? (host/lstat h (str root "/missing")))
        "and nothing was created on the way")
    (is (threw? #(host/make-dir! h (str root "/f.txt/under")))
        "parent exists but is not a directory")))

(deftest rename-is-no-replace
  ;; POSIX rename(2) — which `fs/rename` is — clobbers silently. So does
  ;; the JVM adapter's ATOMIC_MOVE; both now pre-check, which is what lets
  ;; the cross-host oracle replay below mean anything.
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "A")
    (spit (str root "/b.txt") "B")
    (is (threw? #(host/rename! h (str root "/a.txt") (str root "/b.txt"))))
    (is (= "A" (slurp (str root "/a.txt"))) "source untouched")
    (is (= "B" (slurp (str root "/b.txt"))) "destination not clobbered")
    (host/rename! h (str root "/a.txt") (str root "/c.txt"))
    (is (nil? (host/lstat h (str root "/a.txt"))))
    (is (= "A" (slurp (str root "/c.txt"))))))

(deftest rename-refuses-a-destination-that-is-a-dangling-symlink
  ;; the pre-check is an `lstat`, i.e. never-follow: a symlink pointing at
  ;; nothing still occupies the name, and `rename(2)` would have replaced
  ;; it.
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "A")
    (host/make-symlink! h (str root "/dangling") "nowhere")
    (is (threw? #(host/rename! h (str root "/a.txt") (str root "/dangling"))))
    (is (= :symlink (:type (host/lstat h (str root "/dangling")))))))

(deftest read-file-answers-nil-for-a-missing-path
  ;; clz's `slurp` throws FileNotFound; the protocol wants nil, and
  ;; `journal/journal-state` reads "is there a journal at all?" this way.
  (with-tmp-tree [root]
    (is (nil? (host/read-file h (str root "/nope"))))
    ;; A dangling symlink is the same answer, not a throw: `slurp` follows
    ;; the link, and what it finds at the far end is a missing path. Same
    ;; nil as the JVM host's `NoSuchFileException` branch — a divergence
    ;; here would show up as a phantom journal on one host only.
    (host/make-symlink! h (str root "/dangling") "nowhere")
    (is (nil? (host/read-file h (str root "/dangling"))))
    (spit (str root "/a.txt") "hello")
    (is (= "hello" (host/read-file h (str root "/a.txt"))))))

(deftest available?-answers-true-on-a-clz-that-carries-the-primitives
  ;; This leg only runs at all when `script/test-all.sh`'s inline probe
  ;; passed, so the answer here is known — what it pins is that the
  ;; namespace-level predicate agrees with the shell one.
  (is (true? (clz/available?))))

;; --- writes and durability -------------------------------------------

(deftest write-and-copy-are-no-replace
  (with-tmp-tree [root]
    (host/write-file! h (str root "/a.txt") "hello" :fsync)
    (is (= "hello" (slurp (str root "/a.txt"))))
    (is (threw? #(host/write-file! h (str root "/a.txt") "other" :fsync)))
    (is (= "hello" (slurp (str root "/a.txt"))))
    (host/copy-file! h (str root "/a.txt") (str root "/b.txt") :fsync)
    (is (= "hello" (slurp (str root "/b.txt"))))
    (is (threw? #(host/copy-file! h (str root "/a.txt") (str root "/b.txt") :fsync)))))

(deftest write-leaves-no-tmp-file-behind
  ;; the tmp+publish discipline is inside `fs/write-atomic!`; this is the
  ;; observable half of it — a sibling tmp must never survive the call, on
  ;; success or on the no-replace failure.
  (with-tmp-tree [root]
    (host/write-file! h (str root "/a.txt") "hello" :barrier)
    (is (threw? #(host/write-file! h (str root "/a.txt") "other" :barrier)))
    (is (= ["a.txt"] (host/list-dir h root)))))

(deftest apply-honors-every-durability-rank
  (with-tmp-tree [root]
    (is (= :barrier (:durability-max (fs/host-capabilities h))))
    (doseq [d [:none :fsync :barrier]]
      (let [result (fs/apply! root [(fs/mkdir (name d))
                                    (fs/write (str (name d) "/a.txt") "durable")]
                              {:host h :durability d})]
        (is (= :ok (:status result)) (str d))
        (is (= "durable" (slurp (str root "/" (name d) "/a.txt"))) (str d))))))

(deftest append-file-appends-and-creates
  (with-tmp-tree [root]
    (host/append-file! h (str root "/log") "one\n" :fsync)
    (host/append-file! h (str root "/log") "two\n" :barrier)
    (is (= "one\ntwo\n" (host/read-file h (str root "/log"))))))

(deftest create-file-is-exclusive
  (with-tmp-tree [root]
    (host/create-file! h (str root "/lock") "pid=1")
    (is (= "pid=1" (host/read-file h (str root "/lock"))))
    (is (threw? #(host/create-file! h (str root "/lock") "pid=2")))
    (is (= "pid=1" (host/read-file h (str root "/lock"))) "loser never wrote")))

(deftest remove-file-refuses-a-directory-and-removes-a-symlink-not-its-target
  ;; All three symlink flavours, because clz's `fs/delete!` gets two of
  ;; them wrong on its own (it follows the path to decide): it throws
  ;; `IsDir` on a symlink-to-directory, and silently unlinks *nothing* on a
  ;; dangling one. The adapter routes symlinks to `fs/rm-tree`, which
  ;; unlinks the link itself and never descends through it.
  (with-tmp-tree [root]
    (host/make-dir! h (str root "/d"))
    (is (threw? #(host/remove-file! h (str root "/d")))
        "a real directory is never this method's business")

    (spit (str root "/a.txt") "hello")
    (host/make-symlink! h (str root "/to-file") "a.txt")
    (host/remove-file! h (str root "/to-file"))
    (is (nil? (host/lstat h (str root "/to-file"))))
    (is (= "hello" (slurp (str root "/a.txt"))) "target survived")

    (spit (str root "/d/inside.txt") "keep me")
    (host/make-symlink! h (str root "/to-dir") "d")
    (host/remove-file! h (str root "/to-dir"))
    (is (nil? (host/lstat h (str root "/to-dir"))))
    (is (= "keep me" (slurp (str root "/d/inside.txt")))
        "the directory it pointed at is untouched, contents and all")

    (host/make-symlink! h (str root "/dangling") "../nowhere/at/all")
    (host/remove-file! h (str root "/dangling"))
    (is (nil? (host/lstat h (str root "/dangling")))
        "really gone — not a silent no-op reported as success")))

(deftest apply-rm-removes-a-symlink-through-a-real-plan
  ;; the same hazard, reached the way callers actually reach it.
  (with-tmp-tree [root]
    (fs/apply! root [(fs/mkdir "d") (fs/write "d/f.txt" "keep me") (fs/symlink "l" "d")]
               {:host h})
    (is (= :ok (:status (fs/apply! root [(fs/rm "l")] {:host h}))))
    (is (nil? (fs/get-entry (fs/snapshot root {:host h}) "l")))
    (is (= "keep me" (slurp (str root "/d/f.txt"))))))

(deftest remove-dir-refuses-a-non-empty-directory
  (with-tmp-tree [root]
    (host/make-dir! h (str root "/d"))
    (spit (str root "/d/f.txt") "x")
    (is (threw? #(host/remove-dir! h (str root "/d"))))
    (host/remove-file! h (str root "/d/f.txt"))
    (host/remove-dir! h (str root "/d"))
    (is (nil? (host/lstat h (str root "/d"))))))

;; --- metadata ops -----------------------------------------------------

(deftest chmod-follows-a-symlink-to-its-target
  ;; the one deliberate follow in the protocol — there is no portable
  ;; lchmod. Same behaviour as the JVM adapter, asserted rather than
  ;; assumed because `fs/chmod` is a different syscall wrapper.
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (host/make-symlink! h (str root "/link") "a.txt")
    (let [link-mode-before (bit-and (:mode (host/lstat h (str root "/link"))) 4095)]
      (host/chmod! h (str root "/link") 384)  ; 0600
      (is (= 384 (bit-and (:mode (host/lstat h (str root "/a.txt"))) 4095))
          "target's permission bits changed")
      (is (= link-mode-before (bit-and (:mode (host/lstat h (str root "/link"))) 4095))
          "the link itself did not"))))

(deftest chmod-ignores-the-type-bits-lstat-packs-into-mode
  ;; a caller handing lstat's own :mode straight back must not turn a file
  ;; into something else — the adapter masks to 0o7777.
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (host/chmod! h (str root "/a.txt") (:mode (host/lstat h (str root "/a.txt"))))
    (is (= :file (:type (host/lstat h (str root "/a.txt")))))))

(deftest set-mtime-never-follows
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (host/make-symlink! h (str root "/link") "a.txt")
    (let [target-before (:mtime-ms (host/lstat h (str root "/a.txt")))]
      (host/set-mtime! h (str root "/link") 1000000)
      (is (= 1000000 (:mtime-ms (host/lstat h (str root "/link")))))
      (is (= target-before (:mtime-ms (host/lstat h (str root "/a.txt"))))
          "the link's target keeps its own mtime"))))

(deftest make-symlink-stores-its-target-verbatim-and-refuses-an-occupied-path
  (with-tmp-tree [root]
    (host/make-symlink! h (str root "/dangling") "../nowhere/at/all")
    (is (= "../nowhere/at/all" (host/read-link h (str root "/dangling")))
        "not resolved, not joined, not validated")
    (is (= :symlink (:type (host/lstat h (str root "/dangling")))))
    (is (threw? #(host/make-symlink! h (str root "/dangling") "other")))))

(deftest apply-chmod-symlink-and-utimes-through-a-real-plan
  (with-tmp-tree [root]
    (let [result (fs/apply! root [(fs/write "a.txt" "hello")
                                  (fs/chmod "a.txt" 384)
                                  (fs/utimes "a.txt" 1234000)
                                  (fs/symlink "l" "a.txt")]
                            {:host h})]
      (is (= :ok (:status result)))
      (let [snap (fs/snapshot root {:host h})]
        (is (= 384 (bit-and (:mode (fs/get-entry snap "a.txt")) 4095)))
        (is (= 1234000 (:mtime-ms (fs/get-entry snap "a.txt"))))
        (is (= "a.txt" (:target (fs/get-entry snap "l"))))))))

;; --- process identity -------------------------------------------------

(deftest process-id-is-a-string-and-its-own-pid-is-alive
  (is (string? (host/process-id h)))
  (is (re-matches #"[0-9]+" (host/process-id h)))
  (is (true? (host/process-alive? h (host/process-id h)))))

(deftest process-alive-defaults-to-true-when-liveness-is-undeterminable
  ;; the protocol's explicit default: a false negative would let a live
  ;; writer's lock be stolen, a false positive only delays reclaiming a
  ;; dead one.
  (is (true? (host/process-alive? h "not-a-pid")))
  (is (true? (host/process-alive? h ""))))

(deftest now-ms-is-wall-clock-epoch-millis
  (let [now (host/now-ms h)]
    (is (integer? now))
    (is (> now 1700000000000) "plausibly after 2023")))

;; --- capabilities -----------------------------------------------------

(deftest capabilities-are-honest-about-this-tier
  (let [caps (fs/host-capabilities h)]
    (is (= :barrier (:durability-max caps))
        "fs/write-atomic! syncs content, publishes, then syncs the parent dir")
    (is (= :probe (:folding-tier caps))
        "fold behaviour is a property of the volume, not the runtime")
    (is (= :poll (:watch-tier caps)))
    (is (= hash/algs (:hash-algs caps))
        "both algs accelerated — no fallback to the vendored portable BLAKE3,
         which clz could not run anyway (it needs int-array)")
    (is (false? (:parallel-hash? caps))
        "clz has no threads; this is the one capability that differs from
         the JVM host, and with-attrs must not spawn futures here")
    (is (= (if (clz/anchored-resolution?) :dirfd :path) (:resolution caps))
        "what snapshot/apply! get once they anchor this host on their root")
    (is (= :path (:resolution (fs/host-capabilities (clz/->ClzHost true false)))))))

(deftest apply-throws-before-any-io-when-durability-exceeds-host-max
  ;; :barrier is this host's max, so the check can only be exercised
  ;; through a capability-shadowing wrapper.
  (with-tmp-tree [root]
    (let [capped (reify tools.fs.host/Host
                   (lstat [_ p] (host/lstat h p))
                   (list-dir [_ p] (host/list-dir h p))
                   (realpath [_ p] (host/realpath h p))
                   (read-link [_ p] (host/read-link h p))
                   (make-dir! [_ p] (host/make-dir! h p))
                   (remove-dir! [_ p] (host/remove-dir! h p))
                   (remove-file! [_ p] (host/remove-file! h p))
                   (rename! [_ f t] (host/rename! h f t))
                   (chmod! [_ p m] (host/chmod! h p m))
                   (set-mtime! [_ p t] (host/set-mtime! h p t))
                   (make-symlink! [_ p t] (host/make-symlink! h p t))
                   (write-file! [_ p c d] (host/write-file! h p c d))
                   (copy-file! [_ f t d] (host/copy-file! h f t d))
                   (read-file [_ p] (host/read-file h p))
                   (append-file! [_ p l d] (host/append-file! h p l d))
                   (create-file! [_ p c] (host/create-file! h p c))
                   (process-id [_] (host/process-id h))
                   (now-ms [_] (host/now-ms h))
                   (process-alive? [_ p] (host/process-alive? h p))
                   (hash-file [_ p a] (host/hash-file h p a))
                   (hash-string [_ s a] (host/hash-string h s a))
                   (capabilities [_] {:durability-max :none :folding-tier :probe
                                      :watch-tier :poll :hash-algs #{}}))]
      (is (threw? #(fs/apply! root [(fs/write "a.txt" "x")] {:host capped :durability :barrier})))
      (is (empty? (fs/entries (fs/snapshot root {:host capped})))))))

;; --- hashing (charter decision 7, accelerated on this host) -----------

;; Expected values produced by `tools.fs.host.digest` — the vendored
;; portable BLAKE3/SHA-256 the JVM host uses, itself pinned to the official
;; BLAKE3 test vectors by `tools.fs.host.digest-test`. Hard-coded here
;; rather than recomputed because clz cannot run that implementation (no
;; `int-array`), which is exactly what makes them worth pinning: this is a
;; cross-implementation check of clz's Zig digest against the reference,
;; not clz agreeing with itself.
(def ^:private digest-vectors
  [{:s ""             :blake3 "af1349b9f5f9a1a6a0404dea36dcc9499bcb25c9adc112b7cc9a93cae41f3262"
                      :sha-256 "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"}
   {:s "abc"          :blake3 "6437b3ac38465133ffb63b75273a8db548c558465d79db03fd359c6cd5bd9d85"
                      :sha-256 "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"}
   {:s "hello"        :blake3 "ea8f163db38682925e4491c5e58d4bb3506ef8c14eb78a86e908c5624a67200f"
                      :sha-256 "2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824"}
   {:s "hello world"  :blake3 "d74981efa70a0c880b8d8c1985d075dbcbf679b99a5f9914e5aaf96b831a9e24"
                      :sha-256 "b94d27b9934d3e08a52e52d7da7dabfac484efe37a5380ee9088f7ace2efcde9"}])

;; 1200 and 4100 bytes: past BLAKE3's 1024-byte chunk boundary and past its
;; 4096-byte subtree-merge boundary respectively. A digest that agrees on
;; short inputs and disagrees here is a chunk-chaining or tree-merge bug —
;; the same reason `blake3_vectors.edn` carries those lengths.
(def ^:private long-vectors
  [{:s (apply str (repeat 300 "abcd"))
    :blake3 "0ccd1da38129e47065a5cd0c56ebea961f4edc10f5e08aa915455cb6edd8d7d5"
    :sha-256 "a971fa9604fd6120fa93fd8e1c909938915b1761965ddbb680816fdf5b0bf4e5"}
   {:s (apply str (repeat 1025 "abcd"))
    :blake3 "f114ff3e86cefa1fd404be40197e49e2f4e80854ccfc87a0051251898661d921"
    :sha-256 "bebb0d54be592169e88527fc2999471ff8902701e6982cfbc75790b3a0ccd3f7"}])

(deftest hash-string-matches-the-reference-implementation
  (doseq [{:keys [s] :as v} (concat digest-vectors long-vectors)]
    (is (= (hash/tag :blake3 (:blake3 v)) (host/hash-string h s :blake3))
        (str "blake3 of " (count s) " bytes"))
    (is (= (hash/tag :sha-256 (:sha-256 v)) (host/hash-string h s :sha-256))
        (str "sha-256 of " (count s) " bytes"))))

(deftest hash-file-matches-hash-string-over-the-same-bytes
  ;; `fs/hash-file` streams rather than reading whole, so its chunking is a
  ;; separate code path from `crypto/blake3` over an in-memory string.
  (with-tmp-tree [root]
    (doseq [[i {:keys [s] :as v}] (map-indexed vector (concat digest-vectors long-vectors))]
      (let [p (str root "/f" i)]
        (spit p s)
        (is (= (hash/tag :blake3 (:blake3 v)) (host/hash-file h p :blake3)) (str "file " i))
        (is (= (hash/tag :sha-256 (:sha-256 v)) (host/hash-file h p :sha-256)) (str "file " i))))))

(deftest hash-file-of-a-missing-path-is-nil
  (with-tmp-tree [root]
    (is (nil? (host/hash-file h (str root "/nope") :blake3)))))

(deftest with-attrs-hashes-files-only-and-sequentially
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (host/make-dir! h (str root "/d"))
    (host/make-symlink! h (str root "/l") "a.txt")
    (let [enriched (fs/with-attrs (fs/snapshot root {:host h}) {:host h :root root})]
      (is (= (hash/tag :blake3 "ea8f163db38682925e4491c5e58d4bb3506ef8c14eb78a86e908c5624a67200f")
             (:hash (fs/get-entry enriched "a.txt"))))
      (is (not (contains? (fs/get-entry enriched "d") :hash)) "dirs are never hashed")
      (is (not (contains? (fs/get-entry enriched "l") :hash)) "symlinks are never hashed"))))

(deftest with-attrs-sha-256-selectable-and-cache-keeps-algs-separate
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [cache (atom {})
          snap (fs/snapshot root {:host h})
          b3 (fs/with-attrs snap {:host h :root root :cache cache})
          s2 (fs/with-attrs snap {:host h :root root :cache cache :alg :sha-256})]
      (is (= :blake3 (:alg (hash/parse-tag (:hash (fs/get-entry b3 "a.txt"))))))
      (is (= (hash/tag :sha-256 "2cf24dba5fb0a30e26e83b2ac5b9e29e1b161e5c1fa7425e73043362938b9824")
             (:hash (fs/get-entry s2 "a.txt"))))
      (is (= 2 (count @cache)) "one cache entry per alg"))))

(deftest with-attrs-rejects-an-unsupported-alg
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (is (threw? #(fs/with-attrs (fs/snapshot root {:host h}) {:host h :root root :alg :md5})))))

(deftest merkle-hash-is-deterministic-and-sensitive-to-every-ancestor
  (with-tmp-tree [root]
    (host/make-dir! h (str root "/d"))
    (spit (str root "/d/a.txt") "hello")
    (spit (str root "/other.txt") "x")
    (let [snap-hash (fn [] (:hash (fs/merkle-hash
                                   (fs/with-attrs (fs/snapshot root {:host h}) {:host h :root root})
                                   {:host h})))
          before (snap-hash)]
      (is (= before (snap-hash)) "deterministic across independent snapshots")
      (spit (str root "/d/a.txt") "goodbye")
      (is (not= before (snap-hash)) "a leaf change reaches the root hash"))))

;; --- case folding (charter decision 12) -------------------------------

(deftest probe-answers-a-real-volume-without-touching-it
  (with-tmp-tree [root]
    (spit (str root "/Readme.md") "hello")
    (spit (str root "/notes.txt") "x")
    (let [before (fs/snapshot root {:host h})
          {:keys [tier evidence dir]} (fs/probe-folding h root)]
      (is (contains? #{:sensitive :ascii :unicode} tier))
      (is (= root dir))
      (is (contains? #{:folds :distinct} (:ascii evidence)))
      (is (= before (fs/snapshot root {:host h}))
          "non-mutating: not one entry added, removed or restatted differently"))))

(deftest probe-agrees-with-what-the-volume-actually-does
  (with-tmp-tree [root]
    (spit (str root "/Readme.md") "hello")
    (let [tier (:tier (fs/probe-folding h root))
          folds-in-fact? (some? (host/lstat h (str root "/README.MD")))]
      (is (= folds-in-fact? (not= :sensitive tier))))))

(deftest probe-of-an-empty-directory-is-unknown-here-too
  (with-tmp-tree [root]
    (is (= :unknown (:tier (fs/probe-folding h root))))
    (is (threw? #(fs/resolve-case-mode :auto h root)))))

;; --- journal, lock, recover!, rollback! (wave 2) ----------------------

(defmacro with-tmp-tree+journal [[root-sym journal-sym] & body]
  `(with-tmp-tree [~root-sym]
     (let [~journal-sym (str ~root-sym ".journal")]
       (try ~@body
            (finally
              (rm-tree! (journal/trash-dir ~journal-sym))
              (rm-tree! ~journal-sym)
              (rm-tree! (journal/lock-path ~journal-sym)))))))

(deftest apply-with-journal-writes-full-record-set-and-releases-lock
  (with-tmp-tree+journal [root journal-path]
    (let [result (fs/apply! root [(fs/mkdir "sub") (fs/write "sub/a.txt" "hi")]
                            {:host h :journal journal-path})]
      (is (= :ok (:status result)))
      (let [state (journal/journal-state h journal-path)]
        (is (true? (:done? state)))
        (is (= 2 (:completed-count state))))
      (is (nil? (host/read-file h (journal/lock-path journal-path)))
          "lock released on a clean return"))))

(deftest apply-with-journal-refuses-a-concurrent-live-lock
  (with-tmp-tree+journal [root journal-path]
    (journal/acquire-lock! h journal-path)
    (is (threw? #(fs/apply! root [(fs/mkdir "sub")] {:host h :journal journal-path})))
    (is (nil? (fs/get-entry (fs/snapshot root {:host h}) "sub"))
        "refused before any IO")))

(deftest recover-is-a-no-op-without-a-journal-and-idempotent-after-one
  (with-tmp-tree+journal [root journal-path]
    (is (= {:status :nothing-to-recover} (fs/recover! root {:host h :journal journal-path})))
    (fs/apply! root [(fs/mkdir "sub")] {:host h :journal journal-path})
    (is (= {:status :already-complete} (fs/recover! root {:host h :journal journal-path})))))

(deftest recover-reaps-a-stale-orphaned-lock
  (with-tmp-tree+journal [root journal-path]
    (journal/acquire-lock! h journal-path 0)
    (fs/recover! root {:host h :journal journal-path :lock-stale-ms 0})
    (is (nil? (host/read-file h (journal/lock-path journal-path))))))

(deftest journaled-rm-trash-stages-and-rollback-restores-the-bytes
  (with-tmp-tree+journal [root journal-path]
    (fs/apply! root [(fs/write "a.txt" "hello")] {:host h})
    (let [result (fs/apply! root [(fs/rm "a.txt")] {:host h :journal journal-path})]
      (is (= :ok (:status result)))
      (is (nil? (host/lstat h (str root "/a.txt"))))
      (is (= "hello" (host/read-file h (journal/trash-file-path journal-path 0)))
          "staged in trash, not unlinked")
      (is (= :ok (:status (fs/rollback! root {:host h :journal journal-path}))))
      (is (= "hello" (slurp (str root "/a.txt"))) "restored byte-for-byte"))))

(deftest rollback-undoes-a-full-plan-in-reverse-order
  (with-tmp-tree+journal [root journal-path]
    (fs/apply! root [(fs/mkdir "sub") (fs/write "sub/a.txt" "hi") (fs/mv "sub" "sub2")]
               {:host h :journal journal-path})
    (is (= :ok (:status (fs/rollback! root {:host h :journal journal-path}))))
    (is (empty? (fs/entries (fs/snapshot root {:host h})))
        "back to the empty tree it started from")))

(deftest apply-without-a-journal-unlinks-rm-outright
  (with-tmp-tree [root]
    (fs/apply! root [(fs/write "a.txt" "hello")] {:host h})
    (fs/apply! root [(fs/rm "a.txt")] {:host h})
    (is (nil? (host/lstat h (str root "/a.txt"))))
    (is (= [] (host/list-dir h root)) "no trash directory anywhere near root")))

;; --- drift ------------------------------------------------------------

(deftest apply-drift-aborts-at-the-offending-op
  (with-tmp-tree [root]
    (fs/apply! root [(fs/mkdir "sub")] {:host h})
    (let [plan [(fs/write "sub/a.txt" "one") (fs/write "gone/b.txt" "two")]
          result (fs/apply! root plan {:host h})]
      (is (= :aborted (:status result)))
      (is (= 1 (count (:completed result))))
      (is (= "one" (slurp (str root "/sub/a.txt")))
          "everything before the failure stayed applied"))))

;; --- select over a real tree ------------------------------------------

(deftest select-over-a-real-tree
  (with-tmp-tree [root]
    (host/make-dir! h (str root "/photos"))
    (spit (str root "/photos/a.jpg") "12345")
    (spit (str root "/photos/b.txt") "x")
    (let [snap (fs/snapshot root {:host h})]
      (is (= ["photos/a.jpg"] (map first (fs/select snap [:glob "**/*.jpg"])))))))

;; --- the oracle, on a real clz filesystem (charter decision 15) --------

(def ^:private corpus-path "test/tools/fs/oracle_corpus.edn")

(deftest oracle-corpus-replays-on-the-path-tier-too
  ;; The test above runs anchored whenever this clz has handles; this one
  ;; pins the fallback tier to the same corpus.
  (doseq [{:keys [seed expected]} (edn/read-string (slurp corpus-path))]
    (with-tmp-tree [root]
      (let [{:keys [applied match? real]} (replay/run-seed (clz/->ClzHost true false) root seed)]
        (is (= :ok (:status applied)) (str "seed " seed " applied"))
        (is match? (str "seed " seed ": real tree diverged from simulate"))
        (is (= expected real) (str "seed " seed ": diverged from the recorded projection"))))))

(deftest oracle-corpus-replays-against-a-real-clz-filesystem
  (testing "apply! + re-snapshot ≡ simulate ≡ the corpus' recorded
            projection — the same seeds tools.fs.replay-test already
            replays through `simulate` alone, now driven through real
            syscalls on the third host"
    (doseq [{:keys [seed expected]} (edn/read-string (slurp corpus-path))]
      (with-tmp-tree [root]
        (let [{:keys [applied match? real]} (replay/run-seed h root seed)]
          (is (= :ok (:status applied)) (str "seed " seed " applied"))
          (is match? (str "seed " seed ": real tree diverged from simulate"))
          (is (= expected real)
              (str "seed " seed ": real tree diverged from the recorded projection")))))))

;; --- dirfd-anchored resolution (charter decision 2, art/clj-tools-fs#41)

(def ^:private path-tier (clz/->ClzHost true false))

(defmacro ^:private when-anchored [& body]
  `(if-not (clz/anchored-resolution?)
     (println "   anchored test skipped — this clz predates art/clz#492")
     (do ~@body)))

(defn- shape
  "A snapshot minus the identity and clock fields two trees never share."
  [snap]
  (into (sorted-map)
        (map (fn [[k e]] [k (select-keys e [:type :size :mode :target])]))
        snap))

(deftest anchor-matches-both-spellings-of-the-root
  (when-anchored
    (with-tmp-tree [root]
      (spit (str root "/a.txt") "x")
      (let [real (host/realpath h root)
            a (host/anchor h root)]
        (is (not (identical? h a)))
        (is (= :file (:type (host/lstat a (str root "/a.txt")))))
        (is (= :file (:type (host/lstat a (str real "/a.txt")))))
        (is (= :dirfd (:resolution (host/capabilities a))))
        (is (identical? path-tier (host/anchor path-tier root)) "no handles, no anchor")
        (is (identical? h (host/anchor h (str root "/missing"))) "nothing to anchor on")))))

(deftest anchored-and-path-tiers-apply-the-same-plan-identically
  ;; Every op kind, journaled so `rm` trash-stages across the anchor
  ;; boundary, then rolled back so the reverse renames cross it too.
  (when-anchored
    (let [plan [(fs/mkdir "d")
                (fs/mkdir "d/e")
                (fs/write "d/a.txt" "hello")
                (fs/write "d/e/b.txt" "bye")
                (fs/copy "d/a.txt" "d/c.txt")
                (fs/symlink "d/to-a" "a.txt")
                (fs/symlink "dangling" "nope")
                (fs/chmod "d/a.txt" 384)
                (fs/utimes "d/c.txt" 1234000)
                (fs/mv "d/e" "d/f")]
          run (fn [host-impl]
                (with-tmp-tree+journal [root journal-path]
                  (let [r1 (fs/apply! root plan {:host host-impl :durability :barrier})
                        r2 (fs/apply! root [(fs/rm "d/c.txt")] {:host host-impl :journal journal-path})
                        after (fs/snapshot root {:host host-impl})
                        _ (fs/rollback! root {:host host-impl :journal journal-path})
                        rolled (fs/snapshot root {:host host-impl})]
                    {:status [(:status r1) (:status r2)]
                     :after (shape after)
                     :rolled (shape rolled)
                     :mtime (:mtime-ms (fs/get-entry rolled "d/c.txt"))})))
          anchored (run h)
          path (run path-tier)]
      (is (= [:ok :ok] (:status anchored)))
      (is (= path anchored))
      (is (= 1234000 (:mtime anchored)))
      (is (nil? (get (:after anchored) "d/c.txt")))
      (is (= 384 (bit-and 4095 (:mode (get (:rolled anchored) "d/a.txt"))))))))

(deftest a-symlink-planted-over-an-ancestor-cannot-redirect-a-write
  ;; `:write`'s `:pre` lstats the immediate parent only, so swap the
  ;; grandparent: `a/b` still lstats as a directory through the path tier
  ;; (it follows `a`), and the write lands outside the tree. Anchored, the
  ;; descent refuses `a` itself.
  (when-anchored
    (doseq [[label host-impl escapes?] [["path" path-tier true] ["anchored" h false]]]
      (with-tmp-tree [root]
        (with-tmp-tree [outside]
          (host/make-dir! h (str root "/a"))
          (host/make-dir! h (str root "/a/b"))
          (host/make-dir! h (str outside "/b"))
          (let [plan [(fs/write "a/b/new.txt" "payload")]]
            (host/rename! h (str root "/a") (str root "/a-old"))
            (host/make-symlink! h (str root "/a") outside)
            (let [outcome (try (fs/apply! root plan {:host host-impl})
                               (catch Exception e (ex-data e)))]
              (is (= escapes? (some? (host/lstat h (str outside "/b/new.txt"))))
                  (str label ": write escaped through the planted symlink?"))
              (when-not escapes?
                (is (= :symlink-ancestor (:reason outcome)) label)))))))))

(deftest anchored-refuses-dot-segments
  (when-anchored
    (with-tmp-tree [root]
      (let [a (host/anchor h root)]
        (is (threw? #(host/lstat a (str root "/../etc"))))))))

(deftest anchored-operations-close-every-handle-they-open
  ;; Each anchored call opens root-to-parent handles; one missed close per
  ;; call exhausts descriptors only on a long enough run, so count them.
  ;; clz has no `fs` builtin in reach here (see rm-tree!), but the host's
  ;; own list-dir over /dev/fd lists this process's open descriptors.
  (when-anchored
    (with-tmp-tree [root]
      (let [open-fds #(count (host/list-dir path-tier "/dev/fd"))
            before (open-fds)]
        (fs/apply! root [(fs/mkdir "a") (fs/mkdir "a/b") (fs/write "a/b/f" "x")
                         (fs/symlink "a/b/l" "f") (fs/mv "a/b/f" "a/b/g")]
                   {:host h})
        (dotimes [_ 20] (fs/snapshot root {:host h}))
        (let [a (host/anchor h root)]
          (dotimes [_ 20]
            (host/lstat a (str root "/a/b/g"))
            (host/lstat a (str root "/a/missing/x"))
            (try (host/lstat a (str root "/a/b/l/x")) (catch Exception _ nil))))
        (is (= before (open-fds)))))))
