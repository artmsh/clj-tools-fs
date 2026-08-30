(ns corevector.fs
  "Portable filesystem query/modify DSL: snapshot -> plan -> apply. See the
  charter for the full design: art/corevector-fs#1.

  `snapshot` and `apply!` are the only functions here that touch a real
  filesystem, and both do it exclusively through `(:host opts)` — a
  `corevector.fs.host/Host` implementation (`corevector.fs.host.jvm/host`
  is the reference one). Every other function (`entries` `get-entry`
  `subtree`, the op constructors, `check` `resolve-conflicts` `simulate`
  `dry-run`, `select`) is pure data manipulation with zero IO of its own,
  which is what lets this whole namespace load and run unmodified on JVM
  Clojure, Babashka, and clz."
  (:require [corevector.fs.host :as host]
            [corevector.fs.plan :as plan]
            [corevector.fs.selector :as selector]))

;; ---------------------------------------------------------------------
;; snapshot

(defn- join [rel name] (if (= rel "") name (str rel "/" name)))

(defn- walk! [h abs-root rel acc]
  (let [abs (if (= rel "") abs-root (str abs-root "/" rel))
        entry (host/lstat h abs)]
    (if (nil? entry)
      acc
      (let [entry (cond-> entry (= :symlink (:type entry)) (assoc :target (host/read-link h abs)))
            acc (if (= rel "") acc (assoc acc rel entry))]
        (if (= :dir (:type entry))
          (reduce (fn [acc child] (walk! h abs-root (join rel child) acc))
                  acc
                  (sort (host/list-dir h abs)))
          acc)))))

(defn snapshot
  "Walk `path` into an immutable sorted-map snapshot: relative-path string
  -> entry map (`:type :size :mtime-ms :mode :nlink :ino :dev`, plus
  `:target` for symlinks). Verbatim keys — no case/Unicode folding here
  (that only ever happens in `check`'s conflict-boundary comparators).
  `path` itself is realpath'd exactly once (the one place a symlink is
  followed); every descendant is lstat'd, never followed, even into
  directories reached through a symlink. `opts`: `{:host host-impl}`
  (required)."
  [path opts]
  (let [h (or (:host opts) (throw (ex-info "fs/snapshot requires :host in opts" {:opts opts})))
        root (host/realpath h path)]
    (walk! h root "" (sorted-map))))

(defn entries
  "`[path entry]` pairs, path-sorted. `(->> (fs/entries snap) (filter ...))`
  — plain seq pipelines are first-class; see also `fs/select`."
  [snap]
  (seq snap))

(defn get-entry [snap path]
  (get snap path))

(defn subtree
  "The sub-snapshot rooted at `dir-path`: `dir-path`'s own entry (if
  present in `snap`) plus every entry lexically under it. A convenience
  over `subseq` range algebra, not a different representation — the result
  is a plain sorted-map slice."
  [snap dir-path]
  (into (sorted-map)
        (concat (when-let [e (get snap dir-path)] [[dir-path e]])
                (subseq snap >= (str dir-path "/") < (str dir-path "/￿")))))

;; ---------------------------------------------------------------------
;; op constructors, plan interpreters (re-exported from corevector.fs.plan
;; — pure, zero-dep, live here too so `corevector.fs` alone is a complete
;; single-require surface per the charter's `ns corevector.fs`).

(def mkdir plan/mkdir)
(def mv plan/mv)
(def copy plan/copy)
(def write plan/write)
(def rm plan/rm)
(def rmdir plan/rmdir)
(def canonical-order plan/canonical-order)
(def check plan/check)
(def resolve-conflicts plan/resolve-conflicts)
(def simulate plan/simulate)
(def dry-run plan/dry-run)

;; ---------------------------------------------------------------------
;; selectors (re-exported from corevector.fs.selector)

(def compile-selector selector/compile-selector)

(defn select
  "`(fs/select snap ast)` / `(fs/select snap ast opts)` — filter
  `(fs/entries snap)` by selector AST `ast`. See `corevector.fs.selector`
  for the AST grammar and `:case` opts."
  ([snap ast] (selector/select (entries snap) ast))
  ([snap ast opts] (selector/select (entries snap) ast opts)))

;; ---------------------------------------------------------------------
;; apply!

(def ^:private durability-rank {:none 0 :fsync 1 :barrier 2})

(defn- live-clause-holds? [h abs {:keys [path kind]}]
  (let [entry (host/lstat h (abs path))
        ;; only consult list-dir when the entry actually exists and is a
        ;; dir — calling it on an absent/non-dir path throws host-side
        ;; (e.g. NoSuchFileException) instead of failing the clause cleanly.
        no-children? (or (not= kind :empty-dir)
                          (not= :dir (:type entry))
                          (empty? (host/list-dir h (abs path))))]
    (plan/kind-satisfied? kind entry no-children?)))

(defn- execute-op! [h abs op durability]
  (case (:op op)
    :mkdir (host/make-dir! h (abs (:path op)))
    :rm (host/remove-file! h (abs (:path op)))
    :rmdir (host/remove-dir! h (abs (:path op)))
    :write (host/write-file! h (abs (:path op)) (:content op) durability)
    :copy (host/copy-file! h (abs (:from op)) (abs (:to op)) durability)
    :mv (host/rename! h (abs (:from op)) (abs (:to op)))))

(defn apply!
  "Execute `plan` (canonical order) for real, against `root` + `(:host
  opts)`. Preconditioned: every op's `:pre` is re-stat'd live, immediately
  before that op's syscall — not just once up front — so drift since any
  earlier `snapshot`/`check` aborts the plan at exactly the op that hit it,
  leaving everything before it applied and everything from it on
  untouched. No journal yet (wave 2): recovering from an `:aborted` result
  is the caller's job — re-`snapshot`, re-`plan`, re-`apply!` (charter
  decision 4's convergence semantics: a completed plan re-plans to `[]`).

  Single-writer advisory: nothing here takes a lock (wave 2).

  `opts`: `{:host host-impl :durability :none|:fsync|:barrier}`,
  `:durability` defaults to `:fsync`. Throws immediately, before any IO, if
  `:durability` exceeds `(:durability-max (host/capabilities host))`.

  Returns `{:status :ok :completed [...]}` or `{:status :aborted :completed
  [...] :remaining [...] :failure {:op :clause}}`."
  [root plan opts]
  (let [h (or (:host opts) (throw (ex-info "fs/apply! requires :host in opts" {:opts opts})))
        durability (:durability opts :fsync)
        max-durability (:durability-max (host/capabilities h))]
    (when (> (durability-rank durability) (durability-rank max-durability))
      (throw (ex-info "fs/apply!: requested durability exceeds host max"
                       {:requested durability :host-max max-durability})))
    (let [abs (fn [p] (str root "/" p))]
      (loop [remaining (plan/canonical-order plan), completed []]
        (if (empty? remaining)
          {:status :ok :completed completed}
          (let [op (first remaining)
                bad-clause (some #(when-not (live-clause-holds? h abs %) %) (:pre op))]
            (if bad-clause
              {:status :aborted :completed completed :remaining remaining
               :failure {:op op :clause bad-clause}}
              (do
                (execute-op! h abs op durability)
                (recur (rest remaining) (conj completed op))))))))))

(defn host-capabilities [h] (host/capabilities h))
