(ns corevector.fs.oracle-gen
  "Deterministic, portable case generator for the wave-1 oracle: given only
  an integer `seed`, `gen-case` produces the exact same `{:snapshot ...
  :plan ...}` pair on every host. It's built on a tiny hand-rolled PRNG
  (Park-Miller MINSTD: `seed' = seed * 48271 mod (2^31 - 1)`) rather than
  `clojure.test.check`'s generators, specifically so it works without
  test.check — which is JVM-only (test-scope dep, see deps.edn's `:oracle`
  alias) — on Babashka and clz too.

  Division of labour: `corevector.fs.oracle-runner` (JVM, test.check) only
  searches and shrinks over the *seed* — an integer — never over generated
  structure directly; every seed it reports is reproducible anywhere via
  this namespace. `corevector.fs.replay-test` (portable) replays committed
  seeds through this same generator.

  Generated plans are check-valid *by construction*: each candidate op is
  validated against the running virtual snapshot (`plan/kind-satisfied?`,
  the same predicate `check` and `apply!` use) before being accepted, so
  every case this produces is meaningful oracle input, not mostly-discarded
  noise."
  (:require [clojure.string :as str]
            [corevector.fs.plan :as plan]))

(def ^:private modulus 2147483647) ; 2^31 - 1, a Mersenne prime
(def ^:private multiplier 48271)   ; MINSTD

(defn- normalize-seed [seed]
  (let [m (mod seed modulus)]
    (if (zero? m) 1 m)))

(defn- next-state [state] (mod (* state multiplier) modulus))

(defn- draw
  "-> [state' value-in-[0,n)]. n must be positive."
  [state n]
  (let [state' (next-state state)]
    [state' (mod state' n)]))

(defn- draw-nth [state coll]
  (let [[state' i] (draw state (count coll))]
    [state' (nth coll i)]))

(def ^:private names ["a" "b" "c" "d" "e"])
(def ^:private ascii-chars "abcdefghijklmnopqrstuvwxyz0123456789 ")

(defn- gen-content [state]
  (let [[state len] (draw state 12)]
    (loop [state state, n len, out (StringBuilder.)]
      (if (zero? n)
        [state (str out)]
        (let [[state c] (draw-nth state (seq ascii-chars))]
          (recur state (dec n) (.append out c)))))))

;; ---------------------------------------------------------------------
;; initial synthetic snapshot

(defn- dir-entry [] {:type :dir :size 0 :mtime-ms 0 :mode 0755 :nlink 1 :ino -1 :dev -1})
(defn- file-entry [size] {:type :file :size size :mtime-ms 0 :mode 0644 :nlink 1 :ino -1 :dev -1})

(defn- ensure-parent-dirs [snap path]
  (let [segs (butlast (str/split path #"/"))]
    (loop [snap snap, prefix "", segs segs]
      (if (empty? segs)
        snap
        (let [seg (first segs)
              p (if (= prefix "") seg (str prefix "/" seg))]
          (recur (if (contains? snap p) snap (assoc snap p (dir-entry)))
                 p
                 (rest segs)))))))

(defn- gen-initial-snapshot
  "-> `[state snap file-content]`. `file-content` (path -> string) is the
  actual content backing each `:file` entry in `snap` — needed only to
  materialize the case onto a real disk (`corevector.fs.oracle-runner`);
  `snap` itself carries just `:type`/`:size` (plus the other, unused-by-
  `simulate` shape fields), matching a real `corevector.fs/snapshot`
  entry."
  [state]
  (let [[state n] (draw state 6)]
    (loop [state state, i 0, snap (sorted-map), file-content {}]
      (if (= i n)
        [state snap file-content]
        (let [[state name1] (draw-nth state names)
              [state depth2?] (draw state 2)
              [state name2] (draw-nth state names)
              path (if (and (pos? depth2?) (not= name1 name2))
                     (str name1 "/" name2)
                     name1)
              [state as-dir?] (draw state 3)
              parent-blocked? (and (not= path name1) (= :file (:type (get snap name1))))]
          (if (or (contains? snap path) parent-blocked?)
            ;; collision with an earlier draw, or `name1` was already
            ;; claimed as a file by an earlier draw (can't have a child
            ;; under a file): skip, don't force it.
            (recur state (inc i) snap file-content)
            (let [snap (ensure-parent-dirs snap path)]
              (if (zero? as-dir?)
                (let [[state content] (gen-content state)]
                  (recur state (inc i)
                         (assoc snap path (file-entry (plan/utf8-byte-length content)))
                         (assoc file-content path content)))
                (recur state (inc i) (assoc snap path (dir-entry)) file-content)))))))))

;; ---------------------------------------------------------------------
;; plan generation — every candidate op is validated against the running
;; virtual snapshot before being accepted, using the exact same predicate
;; `check`/`apply!` use (`plan/kind-satisfied?`), so the result is always
;; check-valid.

(defn- no-children? [snap path]
  (empty? (subseq snap >= (str path "/") < (str path "/￿"))))

(defn- present-paths [snap] (vec (keys snap)))
(defn- non-dir-paths [snap] (mapv key (filter #(not= :dir (:type (val %))) snap)))
(defn- empty-dir-paths [snap] (mapv key (filter #(and (= :dir (:type (val %))) (no-children? snap (key %))) snap)))
(defn- dir-paths-including-root [snap] (into [""] (map key (filter #(= :dir (:type (val %))) snap))))

(defn- not-under? [path ancestor]
  (not (or (= path ancestor) (str/starts-with? path (str ancestor "/")))))

(defn- gen-new-path [state snap exclude-subtree-of]
  (let [dirs (cond->> (dir-paths-including-root snap)
               exclude-subtree-of (filter #(not-under? % exclude-subtree-of))
               true vec)]
    (if (empty? dirs)
      [state nil]
      (let [[state dir] (draw-nth state dirs)
            [state name] (draw-nth state names)
            path (if (= dir "") name (str dir "/" name))]
        (if (contains? snap path) [state nil] [state path])))))

(def ^:private op-kinds [:mkdir :write :rm :rmdir :mv :copy])

(defn- try-gen-op [state snap]
  (let [[state kind] (draw-nth state op-kinds)]
    (case kind
      :mkdir (let [[state path] (gen-new-path state snap nil)]
               [state (when path (plan/mkdir path))])
      :write (let [[state path] (gen-new-path state snap nil)
                   [state content] (gen-content state)]
               [state (when path (plan/write path content))])
      :rm (let [paths (non-dir-paths snap)]
            (if (empty? paths) [state nil]
                (let [[state p] (draw-nth state paths)] [state (plan/rm p)])))
      :rmdir (let [paths (empty-dir-paths snap)]
               (if (empty? paths) [state nil]
                   (let [[state p] (draw-nth state paths)] [state (plan/rmdir p)])))
      :mv (let [paths (present-paths snap)]
            (if (empty? paths) [state nil]
                (let [[state from] (draw-nth state paths)
                      [state to] (gen-new-path state snap from)]
                  [state (when to (plan/mv from to))])))
      :copy (let [paths (non-dir-paths snap)]
              (if (empty? paths) [state nil]
                  (let [[state from] (draw-nth state paths)
                        [state to] (gen-new-path state snap nil)]
                    [state (when to (plan/copy from to))]))))))

(defn- gen-plan [state snap]
  ;; `check`'s canonical ordering can permute :mkdir ops relative to each
  ;; other, and :rm/:rmdir ops relative to each other, so validating each
  ;; candidate purely against a sequential (generation-order) fold isn't
  ;; enough — two removals picked independently-valid-in-generation-order
  ;; can still conflict once reordered by depth. So: pick a candidate using
  ;; a *simulated* current-state heuristic (cheap, usually right), but the
  ;; only thing that decides whether it's kept is running the real `check`
  ;; against the whole accumulated plan — the exact function `apply!` and
  ;; the property test itself trust, so there's no second copy of the
  ;; ordering semantics to drift out of sync with the first.
  (let [[state n] (draw state 8)]
    (loop [state state, i 0, plan []]
      (if (= i n)
        [state plan]
        (let [heuristic-state (plan/simulate snap plan)
              [state op] (try-gen-op state heuristic-state)]
          (if (nil? op)
            (recur state (inc i) plan)
            (let [candidate (conj plan op)]
              (if (:ok? (plan/check snap candidate))
                (recur state (inc i) candidate)
                (recur state (inc i) plan)))))))))

(defn gen-case
  "-> `{:snapshot init-snap :plan plan :file-content {path -> string}}`,
  deterministic in `seed`. `plan` is check-valid against `init-snap` by
  construction. `file-content` backs every `:file` entry in `init-snap` —
  see `gen-initial-snapshot`."
  [seed]
  (let [state (normalize-seed seed)
        [state snap file-content] (gen-initial-snapshot state)
        [_ plan] (gen-plan state snap)]
    {:snapshot snap :plan plan :file-content file-content}))

(defn project
  "Oracle comparison view: `:type` and `:size` for every path, EXCEPT
  `:size` is dropped for `:dir` entries — a real directory's on-disk size
  is filesystem/host metadata (block layout, entry-table growth) that no
  portable `simulate` could ever predict, and the charter's oracle
  equivalence (`apply!` + re-snapshot ≡ `simulate`, projected on `:type
  :size`, paths) is only meaningful for the parts of the model `simulate`
  actually claims to compute."
  [snap]
  (into (sorted-map)
        (map (fn [[p e]] [p (if (= :dir (:type e)) {:type :dir} (select-keys e [:type :size]))]))
        snap))
