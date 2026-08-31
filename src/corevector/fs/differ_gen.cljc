(ns corevector.fs.differ-gen
  "Deterministic, portable case generator for the wave-3 differ property
  (art/corevector-fs#6 exit criterion: `simulate(plan-diff(a,b))` applied
  to `a` ≡ `b`, generative over random edit sequences). Same shape as
  `corevector.fs.oracle-gen`, for the same reason: a tiny hand-rolled PRNG
  (Park-Miller MINSTD), not `clojure.test.check`, so the property runs
  portably — JVM Clojure, Babashka, clz — with every seed reproducible
  anywhere from just that integer.

  `gen-case seed` -> `{:old snap :desired snap}`. `old` reuses
  `corevector.fs.oracle-gen`'s initial-snapshot generator (a seed's
  `:snapshot`, its `:plan` discarded — this namespace only needs a
  synthetic starting tree, not wave-1's op sequence). `desired` is built
  by applying a short, PRNG-chosen sequence of real
  `corevector.fs.editor` calls (`move`/`rewrite-names`/`write-content`)
  to `old` — exactly the shape `plan-diff` is contracted to converge on
  (its docstring's totality clause), so every generated case is
  meaningful property input, not mostly-discarded noise.

  Each candidate edit is validated against the *live*, already-edited snap
  (same shape as `oracle-gen/try-gen-op`'s validate-against-running-state
  discipline) — i.e. exactly the preconditions the real
  `corevector.fs.editor` functions themselves enforce (`from` present, `to`
  absent), and nothing beyond them: every legal `editor` sequence is fair
  game, including the path-reuse shapes (`move a b` then `write-content a`,
  `move a b` then `move c a`) this generator used to hold back. Those were
  excluded while `plan-diff`'s op ordering reasoned about a path's state
  against the *old* snapshot rather than against what earlier ops in the
  same emitted plan had already done to it (art/corevector-fs#22); ordering
  is now derived by `plan/schedule` against a threaded virtual snapshot, so
  the restriction is gone and the sweep covers them."
  (:require [clojure.string :as str]
            [corevector.fs.editor :as editor]
            [corevector.fs.oracle-gen :as og]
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

(def ^:private names ["a" "b" "c" "d" "e" "f"])
(def ^:private ascii-chars "abcdefghijklmnopqrstuvwxyz0123456789 ")

(defn- gen-content [state]
  (let [[state len] (draw state 12)]
    (loop [state state, n len, out (StringBuilder.)]
      (if (zero? n)
        [state (str out)]
        (let [[state c] (draw-nth state (seq ascii-chars))]
          (recur state (dec n) (.append out c)))))))

;; ---------------------------------------------------------------------
;; path helpers — same shape as oracle-gen's

(defn- not-under? [path ancestor]
  (not (or (= path ancestor) (str/starts-with? path (str ancestor "/")))))

(defn- dir-paths-including-root [snap]
  (into [""] (map key (filter #(= :dir (:type (val %))) snap))))

(defn- gen-new-path
  "A path not currently present in `snap`, under some existing dir (or the
  root), excluding `exclude-subtree-of`'s own subtree — not a
  cross-op-history restriction, just single-op self-consistency: `move`
  should never target a destination inside the thing it's moving (`relocate`
  would otherwise either throw, or — for a not-yet-existing nested target —
  produce a confusing-but-technically-legal move-into-own-subdirectory that
  isn't the shape this property is after)."
  [state snap exclude-subtree-of]
  (let [dirs (cond->> (dir-paths-including-root snap)
               exclude-subtree-of (filter #(not-under? % exclude-subtree-of))
               true vec)]
    (if (empty? dirs)
      [state nil]
      (let [[state dir] (draw-nth state dirs)
            [state name] (draw-nth state names)
            path (if (= dir "") name (str dir "/" name))]
        (if (contains? snap path) [state nil] [state path])))))

(def ^:private op-kinds [:move :rename :write])

(defn- try-gen-edit
  "-> `[state edit-or-nil]`, `edit` a `(fn [snap] -> snap')` (or `nil` if
  this draw didn't land on a valid candidate against the current,
  already-edited `snap` — skipped, not retried, same discard-and-move-on
  shape as `oracle-gen/try-gen-op`)."
  [state snap]
  (let [[state kind] (draw-nth state op-kinds)
        present (vec (keys snap))]
    (case kind
      :move
      (if (empty? present)
        [state nil]
        (let [[state from] (draw-nth state present)
              [state to] (gen-new-path state snap from)]
          (if (or (nil? to) (= to from))
            [state nil]
            [state #(editor/move % from to)])))

      :rename
      (if (empty? present)
        [state nil]
        (let [[state from] (draw-nth state present)
              parent (plan/parent-path from)
              [state name2] (draw-nth state names)
              to (if (= parent "") name2 (str parent "/" name2))]
          (if (or (= to from) (contains? snap to))
            [state nil]
            [state #(editor/rewrite-names % from name2)])))

      :write
      (let [non-dir (vec (filter #(not= :dir (:type (get snap %))) present))
            [state overwrite?] (draw state 2)]
        (if (and (pos? overwrite?) (seq non-dir))
          (let [[state path] (draw-nth state non-dir)
                [state content] (gen-content state)]
            [state #(editor/write-content % path content)])
          (let [[state path] (gen-new-path state snap nil)]
            (if (nil? path)
              [state nil]
              (let [[state content] (gen-content state)]
                [state #(editor/write-content % path content)]))))))))

(defn- gen-edits [state old]
  (let [[state n] (draw state 6)]
    (loop [state state, i 0, snap old]
      (if (= i n)
        [state snap]
        (let [[state edit] (try-gen-edit state snap)]
          (recur state (inc i) (if edit (edit snap) snap)))))))

(defn gen-case
  "-> `{:old snap :desired snap}`, deterministic in `seed`. `desired`
  carries a real `corevector.fs.editor/intent-log` recording every edit
  applied — the shape `plan-diff` is documented to converge on."
  [seed]
  (let [old (:snapshot (og/gen-case seed))
        ;; decorrelate the edit-sequence PRNG from oracle-gen's own
        ;; internal draws over the same seed, by re-normalizing a
        ;; seed-derived integer rather than reusing oracle-gen's
        ;; already-advanced state (which it doesn't expose).
        edit-state (normalize-seed (+ seed 1000003))
        [_ desired] (gen-edits edit-state old)]
    {:old old :desired desired}))
