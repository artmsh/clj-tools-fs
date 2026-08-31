(ns corevector.fs.reconcile
  "`reconcile`: `(src-snap, dst-snap, opts) -> plan` (art/corevector-fs#6,
  charter decision 9, slice 4) — a structural mirror of `src-snap` onto
  `dst-snap`, the charter design doc's \"Unified examples\" example 8. Unlike
  `corevector.fs.differ/plan-diff` (one tree's own before/after), this is a
  *two-tree* diff: `src-snap` and `dst-snap` were taken from two different
  roots, so `opts` carries `:src-root` (`src-snap`'s absolute root path) —
  the one thing this namespace can't derive, since a snapshot's own keys
  are root-relative.

  No rename-detection here (contrast `plan-diff`'s always-on Merkle-guess
  pairing): reconcile's job is \"does dst have what src has\", not \"what
  moved\" — a path that's absent on one side and present on the other is
  always a plain create or a plain removal, never inferred as a rename,
  even when a content hash would technically allow it. Also no
  `chmod`/`utimes`: scope is content + structure only.

  **Cross-tree copy**: a file src wants but dst doesn't have (or has with
  different content) can't go through `plan/copy`'s normal same-root form —
  `fs/apply!` resolves every op's paths against one `root`, so there is no
  way for a plain `:copy` op to pull bytes from a second tree. `plan/copy`'s
  `{:external? true}` form is exactly this: `:from` is `src-root` joined
  onto the source-relative path, `execute-op!` skips `abs`-prefixing it,
  and `:size`/`:hash` (already known from `src-snap`'s own entry) carry
  what the op's own `:pre`/`apply-op-to-snapshot` need instead of a
  same-root stat.

  **Ordering hazard, and how this namespace avoids it**: a modify (`rm p`
  then external `copy … p`) is exactly the pairing `plan/canonical-order`
  can desynchronize when an unrelated deeper removal elsewhere in the plan
  sorts into `rm p`'s original removal slot (see art/corevector-fs#6 issue
  tracking comment) — so `reconcile` assembles its own ops pre-partitioned
  `removals -> mkdirs -> others`, same technique `plan-diff` uses, before
  ever calling `canonical-order`.

  `opts`:

  - `:src-root` (required) — `src-snap`'s absolute root path.
  - `:same` (default `[:size :hash]`) — the projection ladder: a `:file`
    common to both sides is left untouched only when *every* listed
    attribute is present and equal on both sides (missing data never
    counts as \"same\" — a caller asking for `:hash` equality with an
    un-`with-attrs`'d snapshot just always re-copies, safely). Must be a
    subset of `#{:size :hash}`.
  - `:filter` (default `[]`) — ordered rsync-style rules,
    `[[:- glob] [:+ glob] ...]` (`corevector.fs.selector/glob->pred`
    patterns), first match wins; a `src-snap` path matching no rule at all
    is included, rsync's own default. Applies to `src-snap` only — a
    `dst-snap`-only path is never implicitly protected by a `:filter`
    exclusion; use `:protect` for that.
  - `:protect` (default `[]`) — glob patterns; a `dst-snap`-only path
    matching one is never deleted, regardless of `:extraneous`. Protects
    exactly the paths it matches, not their ancestors: an unprotected
    parent dir with only protected children left underneath is still
    handed an `rmdir` (nothing here checks descendants before deciding a
    dir's own fate) — that op cleanly live-aborts on its `:empty-dir`
    precondition rather than silently removing or silently keeping
    anything, same convergence-via-retry story as `:type-change` below.
  - `:extraneous` (default `:keep`) — `:keep` or `:delete`, what to do
    with a `dst-snap`-only path (unprotected). Defaults to the fail-safe
    choice: this is the one function in the codebase that can destroy data
    the caller never named, so a missing `:extraneous` key never deletes
    anything (mirrors rsync's own `--delete` opt-in).

  **Merkle skip**: a directory common to both sides whose `:hash` (from
  `fs/merkle-hash`, already merged onto the entry by the caller — this
  namespace stays pure, no host IO) agrees on both sides is assumed
  identical top to bottom and never descended into — none of its
  descendants are individually visited on either side, `fs/merkle-hash`'s
  whole point. A directory missing `:hash` on either side (caller didn't
  run `fs/merkle-hash`) always gets walked.

  **Type change** (a path present on both sides with different `:type`) is
  warned (`:kind :unreconciled :reason :type-change`), never auto-resolved
  — same scope boundary `plan-diff` already draws for the same case, for
  the same reason: safely replacing e.g. a dir with a file means recursing
  into removing the old subtree first, which only `:extraneous :delete`
  licenses, and doing it unconditionally here would mean a structural
  create/destroy decision at one path silently overriding the caller's own
  `:extraneous :keep`. `dst`'s old subtree there is left exactly as
  ordinary same-side content — governed by `:extraneous`/`:protect` like
  any other `dst`-only path, so with `:extraneous :delete` the old
  children still get cleaned up even though the type-changed path itself
  is left alone and warned.

  Diagnostics ride along as `::warnings` metadata on the returned plan
  (mirrors `plan-diff`'s contract exactly) — read with `warnings`."
  (:require [clojure.string :as str]
            [corevector.fs.plan :as plan]
            [corevector.fs.selector :as selector]))

;; ---------------------------------------------------------------------
;; :filter / :protect

(defn- rule-pred
  "-> `(fn [path] bool)`, first-match-wins over `rules` (`[[sign glob]
  ...]`), default `true` (include) when nothing matches."
  [rules]
  (let [compiled (mapv (fn [[sign pattern]] [sign (selector/glob->pred pattern)]) rules)]
    (fn [path]
      (if-let [[sign _] (first (filter (fn [[_ pred]] (pred path)) compiled))]
        (= sign :+)
        true))))

(defn- any-glob-pred
  "-> `(fn [path] bool)`, true when `path` matches any of `patterns`."
  [patterns]
  (let [preds (mapv selector/glob->pred patterns)]
    (fn [path] (boolean (some #(% path) preds)))))

;; ---------------------------------------------------------------------
;; Merkle-clean subtree skip

(defn- clean-subtree-roots
  "Top-level dirs common to `src`/`dst` with equal non-nil `:hash` —
  `covered` also folds in every path under an already-found root, so a
  matching dir nested under another matching dir is never separately
  recorded (its parent already accounts for it)."
  [src dst]
  (let [common-dirs (->> (keys dst)
                          (filter #(and (= :dir (:type (get dst %))) (= :dir (:type (get src %)))))
                          sort)]
    (:roots (reduce (fn [{:keys [roots covered] :as acc} p]
                       (if (some #(str/starts-with? p (str % "/")) covered)
                         acc
                         (let [h1 (:hash (get src p)), h2 (:hash (get dst p))]
                           (if (and h1 h2 (= h1 h2))
                             {:roots (conj roots p) :covered (conj covered p)}
                             acc))))
                     {:roots [] :covered []}
                     common-dirs))))

(defn- covered? [roots p]
  (some #(str/starts-with? p (str % "/")) roots))

;; ---------------------------------------------------------------------
;; per-path op synthesis

(defn- create-op [src-root p e]
  (case (:type e)
    :dir (plan/mkdir p)
    :symlink (plan/symlink p (:target e))
    :file (plan/copy (str src-root "/" p) p {:external? true :size (:size e) :hash (:hash e)})
    nil))

(defn- remove-op [p e]
  (if (= :dir (:type e)) (plan/rmdir p) (plan/rm p)))

(defn- same-by-ladder?
  [same src-e dst-e]
  (every? (fn [k]
            (let [v1 (get src-e k), v2 (get dst-e k)]
              (and (some? v1) (some? v2) (= v1 v2))))
          same))

(defn- process-path
  [{:keys [ops warnings] :as acc} src-root protect? extraneous same p src-e dst-e]
  (cond
    (and src-e (nil? dst-e))
    (update acc :ops conj (create-op src-root p src-e))

    (and (nil? src-e) dst-e)
    (if (or (not= extraneous :delete) (protect? p))
      acc
      (update acc :ops conj (remove-op p dst-e)))

    (not= (:type src-e) (:type dst-e))
    (update acc :warnings conj {:kind :unreconciled :path p :reason :type-change})

    :else
    (case (:type src-e)
      :dir acc ;; both dirs already: no op at the dir path itself
      :symlink (if (= (:target src-e) (:target dst-e))
                 acc
                 (update acc :ops into [(plan/rm p) (plan/symlink p (:target src-e))]))
      :file (if (same-by-ladder? same src-e dst-e)
              acc
              (update acc :ops into [(plan/rm p) (create-op src-root p src-e)]))
      acc)))

;; ---------------------------------------------------------------------
;; public API

(defn reconcile
  "See namespace docstring for `opts` and the full contract."
  [src-snap dst-snap opts]
  (let [{:keys [same protect extraneous src-root]
         filter-rules :filter
         :or {same [:size :hash] filter-rules [] protect [] extraneous :keep}} opts]
    (when-not src-root
      (throw (ex-info "fs/reconcile: :src-root is required" {:opts opts})))
    (when-not (every? #{:size :hash} same)
      (throw (ex-info "fs/reconcile: :same must be a subset of #{:size :hash}" {:same same})))
    (let [included? (rule-pred filter-rules)
          protect? (any-glob-pred protect)
          src-f (into (sorted-map) (filter (fn [[p _]] (included? p))) src-snap)
          roots (clean-subtree-roots src-f dst-snap)
          ;; `reduce conj`, not `into`: 2-arity `into` goes through a
          ;; transient on clz and hands back an *unsorted* set (art/clz#327),
          ;; which would silently reorder the ops this reduce emits.
          candidate-paths (->> (reduce conj (sorted-set) (concat (keys src-f) (keys dst-snap)))
                                (remove #(covered? roots %)))
          {:keys [ops warnings]}
          (reduce (fn [acc p] (process-path acc src-root protect? extraneous same p (get src-f p) (get dst-snap p)))
                   {:ops [] :warnings []}
                   candidate-paths)
          implied (plan/implied-mkdirs ops dst-snap)
          combined (into ops implied)
          removals (vec (filter #(#{:rm :rmdir} (:op %)) combined))
          mkdirs (vec (filter #(= :mkdir (:op %)) combined))
          others (vec (remove #(#{:rm :rmdir :mkdir} (:op %)) combined))
          fused (plan/fuse (plan/canonical-order (into removals (into mkdirs others))))]
      (vary-meta fused assoc ::warnings warnings))))

(defn warnings
  "The vector of diagnostic warnings `reconcile` recorded on the plan it
  returned (`[]` if none) — see the namespace docstring's `:kind
  :unreconciled` `:reason :type-change` case, currently the only one."
  [plan]
  (or (::warnings (meta plan)) []))
