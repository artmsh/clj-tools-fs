(ns corevector.fs.relational
  "`fs/relation`: a snapshot as a **relation**, so filesystem questions can
  be asked with relational algebra instead of hand-rolled folds
  (art/corevector-fs#7).

  A snapshot is already a value — a sorted-map of `path -> entry` — and
  most questions about it are answered by `select`/`subtree` walks. Some
  are not. \"Which directories contain *all* of `a`, `b` and `c`?\" is
  relational **division**, and writing it by hand is the kind of nested
  reduce that is wrong the first three times. `relation` projects a
  snapshot into a set of flat tuples and hands the question to
  `corevector.relational`, where division is one call.

  **This namespace is the one part of corevector-fs with a dependency.**
  It is optional and one-way: nothing in the core requires it, so a
  consumer who never loads `corevector.fs.relational` never sees
  corevector-relational on the classpath. Loading it needs the sibling
  library (`:relational` alias in `deps.edn`).

  **Live views.** The second half of #7's line for this companion is that
  a materialized view can be maintained incrementally from `fs/live!`
  deltas rather than recomputed per poll, and the reason that works is an
  exact correspondence, not an analogy: a Z-set is `{tuple -> weight}`,
  and `corevector.fs.watch`'s delta is precisely a set of `+1`s
  (`:entered`), `-1`s (`:exited`) and `-1`/`+1` pairs (`:changed`).
  `delta->zset` is that translation and `step` runs it through
  corevector-relational's IVM rules. The cancellation this buys is real:
  a file whose `:size` moved is a `:changed` entry, but a view projected
  on `[:parent :name]` sees `-1` and `+1` on the *same* tuple, which sum
  to zero and vanish — the view is not touched at all.

  Tuples have a **uniform header**, always these keys, `nil` where the
  entry does not carry them:

      {:path :parent :name :depth :type :size :mtime-ms :mode :target :hash}

  Uniformity is not cosmetic. `corevector.relational`'s `divide`, `join`
  and `project` all derive their headers from `(first rel)`, so a relation
  whose tuples disagree about which keys exist silently answers the wrong
  question. Absent-as-`nil` keeps every tuple the same shape."
  (:require [clojure.set :as set]
            [clojure.string :as str]
            [corevector.relational :as r]
            [corevector.relational.ivm :as ivm]))

(def header
  "The tuple header `relation` emits, in the order a reader wants it.
  Every tuple carries every one of these keys."
  [:path :parent :name :depth :type :size :mtime-ms :mode :target :hash])

(defn- parent-of
  "The parent path of a relative snapshot path. Top-level entries have
  `\"\"` — the root itself — as their parent, which is what makes
  `contains-all` able to answer for the root like any other directory."
  [path]
  (if-let [i (str/last-index-of path "/")] (subs path 0 i) ""))

(defn- name-of [path]
  (if-let [i (str/last-index-of path "/")] (subs path (inc i)) path))

(defn- depth-of [path]
  (if (= "" path)
    0
    (inc (count (filter #(= \/ %) path)))))

(defn tuple
  "One `path`/`entry` pair as a header-complete tuple. Public because it
  is also the unit `delta->zset` weighs: two tuples are the same tuple
  exactly when every header key agrees, so what counts as a change here
  is decided by the header, not by the watcher's `:same` ladder."
  [path entry]
  {:path path
   :parent (parent-of path)
   :name (name-of path)
   :depth (depth-of path)
   :type (:type entry)
   :size (:size entry)
   :mtime-ms (:mtime-ms entry)
   :mode (:mode entry)
   :target (:target entry)
   :hash (:hash entry)})

(defn relation
  "`snapshot -> #{tuple}`, one tuple per entry, header as `header`.

  The snapshot's sortedness is not carried over — a relation is a set and
  has no order. Reach for this when the question is relational (division,
  joins, group-by); for ordered or prefix questions the snapshot's own
  `subseq` range algebra is both faster and more direct."
  [snap]
  (reduce (fn [acc [p e]] (conj acc (r/realize (tuple p e)))) #{} snap))

(defn project
  "`set/project` with the argument order this namespace's other functions
  use, and the operation you almost always want before `divide`: a fat
  header makes division answer a different question (see `contains-all`)."
  [rel ks]
  (set/project rel (vec ks)))

;; ---------------------------------------------------------------------
;; Division: \"every directory containing ALL of these names\"

(defn contains-all
  "The set of directory paths whose *direct children* include every one of
  `names`. `#{}` when `names` is empty is **not** what this returns — the
  mathematically correct answer to \"contains all of nothing\" is every
  directory, and that is what you get, because a divisor of nothing is not
  a question `divide` can answer (it throws) and answering it here is
  cheaper than making every caller special-case it.

  This is relational division, and the reason it is a function rather than
  a recipe in the README is the projection: `divide` derives the quotient
  header as *everything not in the divisor*, so dividing a full-header
  relation by `#{{:name \"x\"}}` would ask for (dir, size, mtime, mode, …)
  combinations present for every name — nearly always empty, and wrong in
  a way that looks like a legitimate answer. Projecting to `[:parent
  :name]` first is what makes the quotient a set of directories."
  [rel names]
  (let [dirs (into #{} (map :parent) rel)]
    (if (empty? names)
      dirs
      (let [pairs (project rel [:parent :name])
            divisor (into #{} (map (fn [n] {:name n})) names)]
        (into #{} (map :parent) (r/divide pairs divisor))))))

;; ---------------------------------------------------------------------
;; Live views: fs/live! deltas as Z-sets

(defn delta->zset
  "`corevector.fs.watch` delta -> Z-set `{tuple -> ±1}`.

  The whole correspondence #7 claims, in one function:

  - `:entered` -> `+1` on the new tuple
  - `:exited`  -> `-1` on the old tuple
  - `:changed` -> `-1` on the old, `+1` on the new

  Weights are summed, so a `:changed` entry whose *tuple* did not actually
  change (possible when the watcher's `:same` ladder is coarser than the
  header, or after a view projects the moved attribute away) cancels to
  zero and is dropped. That cancellation is the point: it is what keeps a
  view from being touched by a poll that changed nothing it can see.

  The result satisfies corevector-relational's Z-set invariant — no zero
  weights, tuples realized — and its delta-rule precondition, provided the
  delta came from a `poll!` against the snapshot the relation was built
  from: `+1` only for tuples that were absent, `-1` only for present ones."
  [delta]
  (let [add (fn [z t w]
              (let [nw (+ (get z t 0) w)]
                (if (zero? nw) (dissoc z t) (assoc z t nw))))
        z (reduce (fn [z [p e]] (add z (r/realize (tuple p e)) 1)) {} (:entered delta))
        z (reduce (fn [z [p e]] (add z (r/realize (tuple p e)) -1)) z (:exited delta))]
    (reduce (fn [z [p {:keys [from to]}]]
              (-> z
                  (add (r/realize (tuple p from)) -1)
                  (add (r/realize (tuple p to)) 1)))
            z
            (:changed delta))))

(defn integrate
  "Apply a Z-set to a relation: `+` weights add tuples, `-` weights remove
  them. The non-incremental half of a live view — maintaining the *base*
  relation, which is a set, not a counted bag."
  [rel z]
  (reduce (fn [acc [t w]] (if (pos? w) (conj acc t) (disj acc t))) rel z))

(defn view
  "A materialized view over a snapshot: `{:select pred :project ks}`,
  either key optional. Returns a value holding both the base relation and
  the derived one; `step` advances it from a delta.

  Deliberately small. corevector-relational's IVM has rules for joins and
  summarize too, but select-then-project is the shape a filesystem view
  almost always has (\"every `.log` under here, as (dir, name)\"), and it
  is the shape whose incremental and recomputed answers can be asserted
  identical after every single poll — which is the property that makes a
  live view trustworthy at all."
  [snap spec]
  (let [base (relation snap)]
    {:spec spec :base base :rel (-> base
                                    (cond->> (:select spec) (into #{} (filter (:select spec))))
                                    (cond-> (:project spec) (project (:project spec))))}))

(defn step
  "Advance a `view` by one `fs/live!` delta. -> `[view' view-delta]`,
  where `view-delta` is the Z-set of changes to the *derived* relation —
  empty when the delta touched nothing the view can see.

  The derived relation is maintained by corevector-relational's delta
  rules rather than recomputed, which is the entire reason this exists;
  the base relation is integrated directly because it is the rules' set
  input and must stay in step with them."
  [v delta]
  (let [{:keys [spec base rel]} v
        base-dz (delta->zset delta)
        dz (cond->> base-dz (:select spec) (ivm/delta-select (:select spec)))
        dz (cond-> dz (:project spec) (ivm/delta-project (vec (:project spec))))]
    [(assoc v :base (integrate base base-dz) :rel (integrate rel dz))
     dz]))
