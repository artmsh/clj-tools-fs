(ns corevector.fs.differ
  "`plan-diff`: `(old-snap, desired-snap) -> plan` (art/corevector-fs#6,
  charter decision 9, slice 2). Three passes, in order, each consuming the
  paths it accounts for so later passes never double-handle them:

  1. **Intent log first** (`corevector.fs.editor/intent-log` on
     `desired`): every recorded `move`/`rewrite-name` becomes a real
     `plan/mv`; every `write-content` becomes a `plan/write` (preceded by
     a `plan/rm` if that path already existed in `old` — an overwrite).
  2. **Merkle-guess pairing, always** (not gated on step 1 finding
     anything — see below): whatever's left in `old` but not `desired`
     (`only-old`) is paired against whatever's left in `desired` but not
     `old` (`only-desired`) by matching `:file` `:hash`, and each matched
     pair becomes a `plan/mv` too.
  3. **Generic remainder diff** on what's left after 1 and 2: `only-old`
     paths become `rm`/`rmdir`, `only-desired` `:dir`/`:symlink` entries
     become `mkdir`/`symlink` (their content is always fully known — a
     directory has none, a symlink's `:target` string *is* its content),
     paths common to both get `chmod`/`utimes` when `desired` specifies a
     mode/mtime the old entry lacks, plus an implied-parent `mkdir` pass
     over every emitted create-ish op's ancestor chain (charter design
     example 6's bulk-restructure: `fs/move`d paths need not have an
     already-`mkdir`'d parent).

  **Why Merkle-guess always runs, not just when `desired` carries no
  intent log at all**: `corevector.fs.hash` is deliberately pure
  tag-string manipulation with no digest computation (that's
  `corevector.fs.host.digest`, JVM/bb-only, not clz-portable — see that
  namespace's docstring). So a `:file` entry `plan-diff` must create has
  exactly two possible content sources: a `write-content` intent carrying
  literal bytes, or an old-side path whose `:hash` matches (relocated via
  `mv`, bytes never touched). Gating pairing on \"no intent log at all\"
  would make a *mixed* `desired` (some `fs/move` calls plus one
  hand-edited rename) permanently unreconstructable on that one path —
  the only available reconstruction withheld for no reason. So step 2 is
  an always-on remainder pass, not a fallback mode.

  **Contract**: `plan-diff` is total — it never throws for a
  content-mismatch it can't resolve. It converges (`simulate ∘ plan-diff`
  applied to `old` reproduces `desired`) for every path whose content is
  derivable from one of the two sources above; a path asserting `:file`
  content from neither, or changing `:type` at the same path (out of
  scope for this slice), is left un-reconciled in the returned plan and
  reported via `warnings`.

  **Lost-rename lint**: every pairing step-2 makes is *also* a warning
  (`:kind :lost-rename`) — ideally every rename would already be in
  `desired`'s intent log; needing Merkle-guess to find one at all means
  either `desired` carries no intent log (`:reason :no-intent-log`,
  informational — expected for a hand-built `desired`) or it does and
  this particular rename slipped through uncaptured (`:reason
  :unrecorded-rename` — the case worth fixing by calling `fs/move`).

  Warnings live in `::warnings` metadata on the *returned* plan vector
  (mirrors `corevector.fs.editor`'s intent-log-in-metadata contract) —
  attached only after `plan/canonical-order` + `plan/fuse` have both run,
  since both rebuild the plan vector via `mapv`/`into` and metadata does
  not survive that; see `warnings` below."
  (:require [clojure.string :as str]
            [corevector.fs.editor :as editor]
            [corevector.fs.plan :as plan]))

;; ---------------------------------------------------------------------
;; step 1: intent log

(defn- subtree-paths [snap path]
  (into (sorted-set) (map first) (plan/subtree-range snap path)))

(defn- live-subtree
  "Paths currently in `live` (a flat path set, not a snap) at-or-under
  `root` — the same subtree membership rule `plan/subtree-range` applies
  to a real sorted-map snap, just against the intent-log's running virtual
  path set instead."
  [live root]
  (into (sorted-set) (filter #(or (= % root) (str/starts-with? % (str root "/")))) live))

(defn- consume-intents
  "-> `{:ops [...] :consumed-old #{} :consumed-desired #{}}`. Processes
  `desired`'s intent log in order, literally (each entry becomes one op
  against the state it names) — a `write-content` later carried elsewhere
  by a `move`/`rewrite-name` costs one extra, un-fused `write` op (`fuse`
  only chains `mv`-`mv`, not `write`-`mv`); still correct, just not
  minimal. A moved-then-moved-again subtree *does* fuse: two `mv` hops in
  a row is exactly what `plan/fuse`'s mv-chain rewrite collapses.

  Internally threads `:live` — the intent log's own running *virtual*
  path set, seeded from `old`'s paths and updated by every entry exactly
  as the real `corevector.fs.editor` call updated its snapshot value (a
  `move`/`rewrite-name` relocates its whole subtree's paths; a
  `write-content` adds its one path). A `write-content path` entry's
  `pre-exists?` (whether it needs a preceding `rm`) has to check *this*,
  not `(contains? old path)`: by the time this op actually runs, an
  earlier entry in the same intent log may have already changed whether
  `path` is occupied — moved something away from it (`(move snap \"d\"
  \"f\")` then `(write-content snap \"d\" ...)`, an ordinary \"move this
  out of the way, put something new here\" edit: `path` reads as
  present in `old` but is actually vacant by the time this op runs), or
  moved something *onto* it (`(write-content snap \"p\" ...)` then
  `(move snap \"p\" \"q\")` then `(write-content snap \"q\" ...)`: `q`
  reads as absent from `old` but is actually occupied — by the first
  write, relocated — by the time this second write to it runs). Getting
  `pre-exists?` wrong either way produces an unsatisfiable plan: a
  missing `rm` before a `write` whose precondition needs the path
  absent, or a spurious `rm` hoisted (by `plan-diff`'s removals-first
  reorder) ahead of the `mv` whose precondition needs the path present."
  [old desired]
  (-> (reduce
       (fn [acc {:keys [type from to path content]}]
         (case type
           (:move :rewrite-name)
           (let [from-paths (subtree-paths old from)
                 to-paths (subtree-paths desired to)
                 live-from (live-subtree (:live acc) from)
                 live-to (into (sorted-set) (map #(plan/rewrite-prefix % from to)) live-from)]
             (-> acc
                 (update :ops conj (plan/mv from to))
                 (update :consumed-old into from-paths)
                 (update :consumed-desired into to-paths)
                 (update :live #(-> (reduce disj % live-from) (into live-to)))))
           :write-content
           (let [pre-exists? (contains? (:live acc) path)]
             (-> acc
                 (update :ops (fn [ops] (cond-> ops
                                           pre-exists? (conj (plan/rm path))
                                           true (conj (plan/write path content)))))
                 (update :consumed-old (fn [s] (cond-> s (contains? old path) (conj path))))
                 (update :consumed-desired conj path)
                 (update :live conj path)))))
       {:ops [] :consumed-old (sorted-set) :consumed-desired (sorted-set) :live (set (keys old))}
       (editor/intent-log desired))
      (dissoc :live)))

;; ---------------------------------------------------------------------
;; step 2: Merkle-guess pairing (always-on remainder pass, not a fallback)

(defn- file-hash [entry]
  (when (= :file (:type entry)) (:hash entry)))

(defn- merkle-pair
  "Pairs `old-only` against `desired-only` (both already-sorted path seqs)
  by matching `:file` `:hash`, deterministically: sorted order on both
  sides, first-available match, each old-side path used at most once.
  `intent-log?` only picks each warning's `:reason` — see this
  namespace's docstring for why pairing itself always runs."
  [old desired old-only desired-only intent-log?]
  (let [del-by-hash (-> (group-by #(file-hash (get old %)) old-only) (dissoc nil))]
    (loop [creates desired-only, buckets del-by-hash
           ops [] consumed-old (sorted-set) consumed-desired (sorted-set) warnings []]
      (if (empty? creates)
        {:ops ops :consumed-old consumed-old :consumed-desired consumed-desired :warnings warnings}
        (let [c (first creates)
              h (file-hash (get desired c))
              candidates (get buckets h)]
          (if (and h (seq candidates))
            (let [from (first candidates)]
              (recur (rest creates) (update buckets h next)
                     (conj ops (plan/mv from c))
                     (conj consumed-old from)
                     (conj consumed-desired c)
                     (conj warnings {:kind :lost-rename :from from :to c
                                     :reason (if intent-log? :unrecorded-rename :no-intent-log)})))
            (recur (rest creates) buckets ops consumed-old consumed-desired warnings)))))))

;; ---------------------------------------------------------------------
;; step 3: generic remainder diff

(defn- delete-ops [old only-old]
  (mapv (fn [p] (if (= :dir (:type (get old p))) (plan/rmdir p) (plan/rm p))) only-old))

(defn- create-ops+warnings
  "`only-desired` entries with fully-known content (`:dir` — none needed;
  `:symlink` — its `:target` string *is* its content) become ops. A
  `:file` (or unrecognized type) surviving to this point has no content
  source left (see namespace docstring) — warned, not emitted."
  [desired only-desired]
  (reduce (fn [{:keys [ops warnings]} p]
            (let [e (get desired p)]
              (case (:type e)
                :dir {:ops (conj ops (plan/mkdir p)) :warnings warnings}
                :symlink {:ops (conj ops (plan/symlink p (:target e))) :warnings warnings}
                {:ops ops :warnings (conj warnings {:kind :unreconciled :path p :reason :no-content})})))
          {:ops [] :warnings []}
          only-desired))

(defn- content-equal?
  [old-e desired-e]
  (case (:type old-e)
    :dir true
    :file (and (= (:size old-e) (:size desired-e))
               (let [oh (:hash old-e), dh (:hash desired-e)]
                 (or (and (nil? oh) (nil? dh)) (= oh dh))))
    :symlink (= (:target old-e) (:target desired-e))
    false))

(defn- attr-ops-for
  "`chmod`/`utimes` only when `desired-e` explicitly specifies a differing
  mode/mtime — a hand-built `desired` entry that omits those keys (nil)
  means \"caller doesn't care\", not \"set it to nil\"."
  [path old-e desired-e]
  (cond-> []
    (and (some? (:mode desired-e)) (not= (:mode old-e) (:mode desired-e)))
    (conj (plan/chmod path (:mode desired-e)))
    (and (some? (:mtime-ms desired-e)) (not= (:mtime-ms old-e) (:mtime-ms desired-e)))
    (conj (plan/utimes path (:mtime-ms desired-e)))))

(defn- common-diff
  "Paths present in both, not consumed by steps 1-2. Same-type +
  content-equal -> attr-ops only. Otherwise unreconstructable in this
  slice (a content change with no `write-content` intent covering it, or
  a `:type` change at the same path — both declared out of scope for
  slice 2, see namespace docstring) -> warned, no op."
  [old desired common]
  (reduce (fn [{:keys [ops warnings]} p]
            (let [old-e (get old p), desired-e (get desired p)]
              (cond
                (not= (:type old-e) (:type desired-e))
                {:ops ops :warnings (conj warnings {:kind :unreconciled :path p :reason :type-change})}

                (content-equal? old-e desired-e)
                {:ops (into ops (attr-ops-for p old-e desired-e)) :warnings warnings}

                :else
                {:ops ops :warnings (conj warnings {:kind :unreconciled :path p :reason :no-content})})))
          {:ops [] :warnings []}
          common))

;; ---------------------------------------------------------------------
;; public API
;;
;; implied parent mkdirs (charter design example 6: fs/move into a
;; not-yet-existing parent is allowed at the value-editor level) are
;; `plan/implied-mkdirs` — shared with `corevector.fs.reconcile`, see that
;; fn's docstring.

(defn plan-diff
  "`(old-snap, desired-snap) -> plan`. See namespace docstring for the
  three-pass algorithm, the always-on Merkle-guess rationale, the
  totality/convergence contract, and the lost-rename lint. Diagnostics
  (never thrown) ride along as `::warnings` metadata — read with
  `warnings`."
  [old desired]
  (let [{ops1 :ops c-old1 :consumed-old c-des1 :consumed-desired} (consume-intents old desired)
        old-a (apply dissoc old c-old1)
        desired-a (apply dissoc desired c-des1)
        only-old-a (remove #(contains? desired-a %) (keys old-a))
        only-desired-a (remove #(contains? old-a %) (keys desired-a))

        {ops2 :ops c-old2 :consumed-old c-des2 :consumed-desired warnings2 :warnings}
        (merkle-pair old desired only-old-a only-desired-a (some? (editor/intent-log desired)))

        old-b (apply dissoc old-a c-old2)
        desired-b (apply dissoc desired-a c-des2)
        only-old-b (remove #(contains? desired-b %) (keys old-b))
        only-desired-b (remove #(contains? old-b %) (keys desired-b))
        common-b (filter #(contains? desired-b %) (keys old-b))

        del-ops (delete-ops old-b only-old-b)
        {create-ops :ops create-warnings :warnings} (create-ops+warnings desired-b only-desired-b)
        {attr-ops :ops attr-warnings :warnings} (common-diff old-b desired-b common-b)

        base-ops (vec (concat ops1 ops2 del-ops create-ops attr-ops))
        implied (plan/implied-mkdirs base-ops old)
        combined (into base-ops implied)
        ;; canonical-order only reorders :mkdir ops among themselves (and
        ;; :rm/:rmdir among themselves) — it never hoists an op across a
        ;; slot it wasn't already in. Every mkdir here (implied or an
        ;; explicit create) must run before anything that could target a
        ;; path under it, and every removal must run before a same-path
        ;; create that follows it (a write-content overwrite is exactly
        ;; `rm p` then `write p`) — so removals go first, then mkdirs,
        ;; then everything else, *before* canonical-order sees the plan;
        ;; canonical-order then fixes up depth order within each group.
        removals (vec (filter #(#{:rm :rmdir} (:op %)) combined))
        mkdirs (vec (filter #(= :mkdir (:op %)) combined))
        others (vec (remove #(#{:rm :rmdir :mkdir} (:op %)) combined))
        fused (plan/fuse (plan/canonical-order (into removals (into mkdirs others))))
        all-warnings (vec (concat warnings2 create-warnings attr-warnings))]
    (vary-meta fused assoc ::warnings all-warnings)))

(defn warnings
  "The vector of diagnostic warnings `plan-diff` recorded on the plan it
  returned (`[]` if none) — see that fn's / this namespace's docstring
  for the two `:kind`s (`:lost-rename`, `:unreconciled`) and their
  `:reason`s."
  [plan]
  (or (::warnings (meta plan)) []))
