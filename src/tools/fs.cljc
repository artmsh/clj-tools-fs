(ns tools.fs
  "Portable filesystem query/modify DSL: snapshot -> plan -> apply. See the
  charter for the full design: art/clj-tools-fs#1.

  `snapshot` and `apply!` are the only functions here that touch a real
  filesystem, and both do it exclusively through `(:host opts)` — a
  `tools.fs.host/Host` implementation (`tools.fs.host.jvm/host`
  is the reference one). Every other function (`entries` `get-entry`
  `subtree`, the op constructors, `check` `resolve-conflicts` `simulate`
  `dry-run`, `select`) is pure data manipulation with zero IO of its own,
  which is what lets this whole namespace load and run unmodified on JVM
  Clojure, Babashka, and clz. One opt-in exception: `check` and `select`
  read the filesystem when — and only when — passed `:case-mode :auto`,
  which has to probe the volume to answer at all (art/clj-tools-fs#29).
  They still never write."
  (:require [tools.fs.differ :as differ]
            [tools.fs.editor :as editor]
            [tools.fs.folding :as folding]
            [tools.fs.hash :as hash]
            [tools.fs.host :as host]
            [tools.fs.journal :as journal]
            [tools.fs.plan :as plan]
            [tools.fs.reconcile :as reconcile]
            [tools.fs.selector :as selector]))

;; ---------------------------------------------------------------------
;; snapshot

(defn- join [rel name] (if (= rel "") name (str rel "/" name)))

(defn- entry-at
  "`abs`'s `lstat` entry, `:target` attached on a symlink; nil when absent."
  [h abs]
  (when-let [entry (host/lstat h abs)]
    (cond-> entry (= :symlink (:type entry)) (assoc :target (host/read-link h abs)))))

(defn- children
  "Name-sorted `[name entry]` pairs under directory `abs`: one
  `host/list-dir-stat` call when the host batches (`host/DirStat`), else
  `list-dir` plus `entry-at` per child — a child gone by then is skipped."
  [h abs]
  (sort-by first
           (or (when (satisfies? host/DirStat h) (host/list-dir-stat h abs))
               (keep (fn [name] (when-let [e (entry-at h (str abs "/" name))] [name e]))
                     (host/list-dir h abs)))))

(defn- anchored
  "`h` anchored on `root` when it can be (`host/Anchor`, charter decision
  2), else `h` itself."
  [h root]
  (if (satisfies? host/Anchor h) (host/anchor h root) h))

(defn- walk! [h abs rel acc]
  (reduce (fn [acc [name entry]]
            (let [rel (join rel name)
                  acc (assoc acc rel entry)]
              (if (= :dir (:type entry))
                (walk! h (str abs "/" name) rel acc)
                acc)))
          acc
          (children h abs)))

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
        root (host/realpath h path)
        h (anchored h root)]
    (if (= :dir (:type (host/lstat h root)))
      (walk! h root "" (sorted-map))
      (sorted-map))))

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
        (map identity)
        (concat (when-let [e (get snap dir-path)] [[dir-path e]])
                (subseq snap >= (str dir-path "/") < (str dir-path "/￿")))))

;; ---------------------------------------------------------------------
;; with-attrs: hash enrichment (art/clj-tools-fs#5, part 2/3 of hash
;; attrs; charter decision 7)

(defn- hash-memo-key
  "`[alg dev inode size mtime]` — decision 7's memoization key is `(dev,
  inode, size, mtime)`, the file-identity part; `alg` is prepended so one
  shared `:cache` atom can safely serve both `:blake3` and `:sha-256`
  calls without a `:sha-256` request ever reading back a `:blake3` tag a
  prior call cached under the same file identity. Path is deliberately
  not part of it: a memo keyed on path would survive a rename onto stale
  content; keyed on `(size, mtime)` alone would collide across
  devices/filesystems reusing inode numbers."
  [alg entry]
  [alg (:dev entry) (:ino entry) (:size entry) (:mtime-ms entry)])

(defn with-attrs
  "Returns `snap` with `:hash` merged onto every `:file` entry — the
  alg-tagged digest string `tools.fs.hash/tag` produces (default
  `:alg :blake3`, decision 7; `:sha-256` selectable). Non-file entries
  (`:dir` `:symlink` `:other`) are left untouched; hashing file content
  only is what \"dedupe attribute\" means here.

  Hashing runs in parallel via futures when `(:parallel-hash?
  (host-capabilities host))` is true, sequentially otherwise —
  `with-attrs` never spawns a future a host hasn't declared it has
  (decision 7's \"parallel via futures where host has them\").

  `opts`: `{:host :root :alg :cache}`. `:host` and `:root` (the absolute
  path `snap` was taken from — needed to turn each relative path back
  into a real one for `host/hash-file`) are required. `:alg` defaults to
  `:blake3`; must be in `(:hash-algs (host-capabilities host))`, checked
  up front (throws before any hashing, not partway through). `:cache`
  (optional) is an atom of `{[alg dev ino size mtime-ms] hash-tag}` — pass
  the same atom across repeated `with-attrs` calls (e.g. a live dedupe
  scan re-snapshotting a tree over time) to skip re-hashing files whose
  `hash-memo-key` hasn't changed since the last call, per decision 7's
  memoization requirement; `alg` is part of the key, so one shared atom
  safely serves calls at different `:alg`s too. Defaults to a fresh
  call-scoped atom, which still de-dupes repeats *within* one call (e.g.
  two hardlinked paths sharing a `(dev, inode)`) but remembers nothing
  after `with-attrs` returns.

  A `:hash` is only as fresh as its memo key is honest: a cache hit
  returns whatever was hashed the *last* time that `(alg, dev, inode,
  size, mtime)` was seen, not necessarily the file's current bytes (in-
  place overwrites that don't move `size`/`mtime` are the one way this
  can go stale — real writes normally bump `mtime`). That's fine for
  dedupe *candidate* selection, which is what this attribute is for; a
  hash-justified destructive op must still confirm via `:verify :bytes`
  (issue #5, slice 3/3) before acting, never trust `:hash` alone."
  [snap {:keys [host root alg cache] :or {alg :blake3}}]
  (let [host (or host (throw (ex-info "fs/with-attrs requires :host in opts" {})))
        root (or root (throw (ex-info "fs/with-attrs requires :root in opts" {})))
        supported (:hash-algs (host/capabilities host))]
    (when-not (contains? supported alg)
      (throw (ex-info "fs/with-attrs: alg not supported by this host"
                       {:alg alg :supported supported})))
    (let [cache (or cache (atom {}))
          file-paths (for [[path entry] (entries snap) :when (= :file (:type entry))] path)
          hash-one (fn [path]
                     (let [k (hash-memo-key alg (get snap path))]
                       (if-let [cached (get @cache k)]
                         cached
                         (let [tag (host/hash-file host (str root "/" path) alg)]
                           (swap! cache assoc k tag)
                           tag))))
          ;; futures only pay off past the thread-spawn overhead of a
          ;; single hash — one file runs sequentially even when the host
          ;; supports parallelism.
          parallel? (and (:parallel-hash? (host/capabilities host)) (next file-paths))
          path->hash (if parallel?
                       (into {} (map deref) (mapv #(future [% (hash-one %)]) file-paths))
                       (into {} (map (fn [p] [p (hash-one p)])) file-paths))]
      (reduce-kv (fn [s path h] (update s path assoc :hash h)) snap path->hash))))

;; ---------------------------------------------------------------------
;; merkle-hash: bottom-up subtree content digest (art/clj-tools-fs#6,
;; slice 3) — fs/reconcile (slice 4) uses per-subtree :hash equality
;; between two merkle-hash'd snapshots to skip already-identical subtrees
;; without walking them file-by-file.

(defn- children-by-parent
  "`{parent-path -> [child-path ...]}` (basename-sorted for free — `snap`
  is a sorted-map, and same-parent paths differ only in their shared
  prefix's suffix, so path order is basename order within one parent).
  `\"\"` is a valid key here too: the snapshot root's own direct
  children (`fs/snapshot` never assigns the root itself a key)."
  [snap]
  (reduce (fn [acc [path _]] (update acc (plan/parent-path path) (fnil conj []) path))
          {}
          (entries snap)))

(defn- merkle-child-token
  "The content this child contributes to its parent's blob: a `:file`'s
  own `:hash` (from `with-attrs` — throws if missing, so a stale/partial
  hash never silently produces a wrong aggregate), a `:symlink`'s literal
  `:target` (its whole \"content\", no digest needed), or a `:dir`'s own
  just-computed aggregate `:hash` (processing order guarantees it's
  already there — see `merkle-hash`). `:other` has no defined content to
  digest — out of scope, throws."
  [entry]
  (case (:type entry)
    :file (or (:hash entry)
              (throw (ex-info "fs/merkle-hash: :file entry missing :hash — run fs/with-attrs first"
                               {:entry entry})))
    :symlink (:target entry)
    :dir (or (:hash entry)
             (throw (ex-info "fs/merkle-hash: internal error, directory hashed out of order"
                              {:entry entry})))
    (throw (ex-info "fs/merkle-hash: entry :type has no defined content digest" {:entry entry}))))

(defn- merkle-blob
  "Canonical string for `parent`'s direct children (already-hashed, read
  live off `snap`, not off whatever was captured before descendants got
  their own `:hash` merged in): `basename` and `:type` guard against two
  structurally-different subtrees colliding on the same combined
  children-hash string; \\0/\\1 separators are collision-safe against
  basenames themselves — POSIX basenames can't contain a NUL byte."
  [snap parent children]
  (->> children
       (map (fn [path]
              (let [entry (get snap path)
                    basename (if (= parent "") path (subs path (inc (count parent))))]
                (str basename "\u0000" (name (:type entry)) "\u0000" (merkle-child-token entry)))))
       (interpose "\u0001") (apply str)))

(defn- dir-paths-depth-desc [snap]
  (->> (entries snap)
       (filter (fn [[_ e]] (= :dir (:type e))))
       (map first)
       (sort-by #(- (count (filter (fn [c] (= c \/)) %))))))

(defn merkle-hash
  "Bottom-up content digest of every directory in `snap` (which must
  already be `with-attrs`-enriched — every `:file` entry needs a `:hash`,
  see `merkle-child-token`): returns `{:snap :hash}`, `:snap` with a
  `:hash` merged onto every `:dir` entry too (recursively combining that
  directory's children — see `merkle-blob`/`merkle-child-token`, so two
  subtrees produce the same `:hash` iff their entire recursive content,
  names and structure included, matches), and `:hash` the same aggregate
  for the snapshot root itself (which has no entry of its own to merge
  onto — `fs/snapshot` never assigns the root a key).

  `opts`: `{:host :alg}` — `:alg` defaults `:blake3`, same as
  `with-attrs`. `host` is used only for the combining digest calls
  (`host/hash-string` on each directory's already-known children — never
  rereads a file's bytes a second time), not for any stat/IO of its own."
  [snap {:keys [host alg] :or {alg :blake3}}]
  (let [host (or host (throw (ex-info "fs/merkle-hash requires :host in opts" {})))
        by-parent (children-by-parent snap)
        hash-dir (fn [s dir-path]
                   (let [blob (merkle-blob s dir-path (get by-parent dir-path))]
                     (update s dir-path assoc :hash (host/hash-string host blob alg))))
        snap' (reduce hash-dir snap (dir-paths-depth-desc snap))
        root-blob (merkle-blob snap' "" (get by-parent ""))]
    {:snap snap' :hash (host/hash-string host root-blob alg)}))

;; ---------------------------------------------------------------------
;; value editors (re-exported from tools.fs.editor — art/clj-tools-fs#6,
;; charter decision 9): pure snapshot-value -> snapshot-value edits, no
;; plan/apply cycle. See that namespace's docstring for the intent-log
;; metadata contract `fs/plan-diff` consumes.

(def move editor/move)
(def rewrite-names editor/rewrite-names)
(def write-content editor/write-content)
(def intent-log editor/intent-log)

;; ---------------------------------------------------------------------
;; differ (re-exported from tools.fs.differ — art/clj-tools-fs#6,
;; charter decision 9, slice 2): (old-snap, desired-snap) -> plan.

(def plan-diff differ/plan-diff)
(def plan-diff-warnings differ/warnings)

;; ---------------------------------------------------------------------
;; reconcile (re-exported from tools.fs.reconcile — art/clj-tools-fs#6,
;; charter decision 9, slice 4): (src-snap, dst-snap, opts) -> plan, the
;; two-tree mirror diff. See that namespace's docstring.

(def reconcile reconcile/reconcile)
(def reconcile-warnings reconcile/warnings)

;; ---------------------------------------------------------------------
;; op constructors, plan interpreters (re-exported from tools.fs.plan
;; — pure, zero-dep, live here too so `tools.fs` alone is a complete
;; single-require surface per the charter's `ns tools.fs`).

(def mkdir plan/mkdir)
(def mv plan/mv)
(def copy plan/copy)
(def write plan/write)
(def rm plan/rm)
(def rmdir plan/rmdir)
(def chmod plan/chmod)
(def utimes plan/utimes)
(def symlink plan/symlink)
(def canonical-order plan/canonical-order)

(defn check
  "`plan/check` plus `:case-mode :auto` resolution — the conflict scan
  itself is that function, unchanged; see its docstring for opts, the
  conflict shapes and the zero-IO contract.

  `:auto` (charter decision 12, art/clj-tools-fs#29) is the one opt-in
  exception to that zero-IO contract, and the reason `check` is a `defn`
  here rather than a re-export: resolving it calls
  `tools.fs.folding/probe`, which reads `(:root opts)`'s directory
  listing and `lstat`s a few differently-cased spellings of names already
  in it. Nothing is written. The probe runs **once per call**, not once
  per comparison, and its answer describes that one directory — a volume
  mounted deeper in the tree can fold differently.

  `:auto` requires `:host` and `:root` in opts, and throws when the probe
  cannot tell (an empty or all-uncased root): see `folding/resolve-case-mode`
  for why neither default is safe. When it resolves to `:unicode` and the
  caller passed no `:fold`, `folding/default-fold` is supplied — `:auto`
  did the IO to earn the answer, so it must not then fail on a missing
  fold fn."
  ([snap plan] (plan/check snap plan {}))
  ([snap plan {:keys [case-mode fold host root] :as opts}]
   (if (not= case-mode :auto)
     (plan/check snap plan opts)
     (let [h (or host (throw (ex-info "fs/check: :case-mode :auto requires :host in opts" {:opts opts})))
           root (or root (throw (ex-info "fs/check: :case-mode :auto requires :root in opts" {:opts opts})))
           resolved (folding/resolve-case-mode :auto h root)]
       (plan/check snap plan (cond-> (assoc opts :case-mode resolved)
                                (and (= resolved :unicode) (nil? fold))
                                (assoc :fold folding/default-fold)))))))

(def probe-folding folding/probe)
(def resolve-case-mode folding/resolve-case-mode)
(def resolve-conflicts plan/resolve-conflicts)
(def simulate plan/simulate)
(def dry-run plan/dry-run)
(def fuse plan/fuse)

;; ---------------------------------------------------------------------
;; selectors (re-exported from tools.fs.selector)

(def compile-selector selector/compile-selector)

(defn select
  "`(fs/select snap ast)` / `(fs/select snap ast opts)` — filter
  `(fs/entries snap)` by selector AST `ast`. See `tools.fs.selector`
  for the AST grammar and `:case-mode` opts.

  `:case-mode :auto` is resolved here exactly as in `check` above (probe
  once, via `:host` + `:root` in opts) and never reaches
  `tools.fs.selector`, which stays host-free by design."
  ([snap ast] (selector/select (entries snap) ast))
  ([snap ast {:keys [case-mode host root] :as opts}]
   (let [opts (if (= case-mode :auto)
                (let [h (or host (throw (ex-info "fs/select: :case-mode :auto requires :host in opts" {:opts opts})))
                      root (or root (throw (ex-info "fs/select: :case-mode :auto requires :root in opts" {:opts opts})))]
                  (assoc opts :case-mode (folding/resolve-case-mode :auto h root)))
                opts)]
     (selector/select (entries snap) ast opts))))

;; ---------------------------------------------------------------------
;; apply!

(def ^:private durability-rank {:none 0 :fsync 1 :barrier 2})

(defn- live-clause-holds? [h abs {:keys [path kind hash]}]
  (if (= kind :hash)
    ;; no lstat/list-dir here — a :hash clause is verified purely by
    ;; re-reading path's bytes fresh (host/hash-file), never trusting a
    ;; snapshot's stale :hash. tools.fs.plan/rm's :verify :bytes is
    ;; what constructs this clause; art/clj-tools-fs#5, decision 7.
    (let [{:keys [alg]} (hash/parse-tag hash)]
      (when (nil? alg)
        (throw (ex-info "fs/apply!: malformed :hash provenance clause" {:hash hash})))
      (= hash (host/hash-file h (abs path) alg)))
    (let [entry (host/lstat h (abs path))
          ;; only consult list-dir when the entry actually exists and is a
          ;; dir — calling it on an absent/non-dir path throws host-side
          ;; (e.g. NoSuchFileException) instead of failing the clause cleanly.
          no-children? (or (not= kind :empty-dir)
                            (not= :dir (:type entry))
                            (empty? (host/list-dir h (abs path))))]
      (plan/kind-satisfied? kind entry no-children?))))

(defn- execute-op!
  "`journal-path`/`idx` are only used by `:rm`: when journaling
  (art/clj-tools-fs#5), `rm` stages into the journal's trash dir (a
  rename, same `:crash :atomic` guarantee as a plain unlink — see
  `tools.fs.plan`'s `:crash` docstring) instead of really unlinking,
  so `fs/rollback!` can restore it later without a copy. Without a
  journal, `rm` is a plain unlink, exactly as wave 1."
  [h abs op durability journal-path idx]
  (case (:op op)
    :mkdir (host/make-dir! h (abs (:path op)))
    :rm (if journal-path
          (do (journal/ensure-trash-dir! h journal-path)
              (host/rename! h (abs (:path op)) (journal/trash-file-path journal-path idx)))
          (host/remove-file! h (abs (:path op))))
    :rmdir (host/remove-dir! h (abs (:path op)))
    :write (host/write-file! h (abs (:path op)) (:content op) durability)
    ;; :external? (art/clj-tools-fs#6, fs/reconcile): :from is already an
    ;; absolute path outside root entirely — abs would double-prefix it.
    :copy (host/copy-file! h (if (:external? op) (:from op) (abs (:from op))) (abs (:to op)) durability)
    :mv (host/rename! h (abs (:from op)) (abs (:to op)))
    :chmod (host/chmod! h (abs (:path op)) (:mode op))
    :utimes (host/set-mtime! h (abs (:path op)) (:mtime-ms op))
    :symlink (host/make-symlink! h (abs (:path op)) (:target op))))

(defn- prior-for-journal
  "Live pre-op state to fold into this op's `:done` record (see
  `journal/write-done!`) so `rollback!`'s `undo-op!` can invert it later —
  needed only for ops whose journal `:plan` entry carries the *new* value,
  not the old one: `:chmod`'s `:mode`, `:utimes`'s `:mtime-ms`. nil for
  every other op (no read, no journal bloat) — `undo-op!` recovers those
  from the plan/trash dir directly. An `lstat` here, before the mutating
  syscall in `execute-op!`, doesn't change `:crash :atomic` (see
  `tools.fs.plan`'s docstring): it's a read, not a second mutation."
  [h abs op]
  (case (:op op)
    :chmod {:mode (:mode (host/lstat h (abs (:path op))))}
    :utimes {:mtime-ms (:mtime-ms (host/lstat h (abs (:path op))))}
    nil))

(defn- run-remaining!
  "Shared core loop for `apply!` and `recover!`. `plan` is already
  canonical-ordered; `start-index` is where to resume (0 for a fresh
  `apply!`). When `journal-path` is given, appends a `:done` record right
  after each op succeeds — the fsync'd op-boundary write the journal
  format promises — *before* recurring, so an interruption (crash,
  exception) after op i's syscall but before op i+1's leaves the journal
  showing exactly `i` done, never more.

  Deliberately no try/finally around this: an exception here (a genuinely
  unexpected host error, or a crash-injection test) unwinds straight out
  without releasing the journal lock or writing `:end` — leaving the same
  on-disk signature a real process death would, which is what `recover!`
  is for. `apply!`/`recover!` themselves only release the lock on the
  ordinary `:ok`/`:aborted` return paths, below."
  [h abs plan start-index already-completed durability journal-path]
  (loop [remaining (drop start-index plan), idx start-index, completed already-completed]
    (if (empty? remaining)
      {:status :ok :completed completed}
      (let [op (first remaining)
            bad-clause (some #(when-not (live-clause-holds? h abs %) %) (:pre op))]
        (if bad-clause
          {:status :aborted :completed completed :remaining (vec remaining)
           :failure {:op op :clause bad-clause}}
          (let [prior (when journal-path (prior-for-journal h abs op))]
            (execute-op! h abs op durability journal-path idx)
            (when journal-path (journal/write-done! h journal-path idx durability prior))
            (recur (rest remaining) (inc idx) (conj completed op))))))))

(defn- validate-durability! [h durability]
  (let [max-durability (:durability-max (host/capabilities h))]
    (when (> (durability-rank durability) (durability-rank max-durability))
      (throw (ex-info "fs/apply!: requested durability exceeds host max"
                       {:requested durability :host-max max-durability})))))

(defn apply!
  "Execute `plan` (canonical order) for real, against `root` + `(:host
  opts)`. Preconditioned: every op's `:pre` is re-stat'd live, immediately
  before that op's syscall — not just once up front — so drift since any
  earlier `snapshot`/`check` aborts the plan at exactly the op that hit it,
  leaving everything before it applied and everything from it on
  untouched.

  `opts :journal path` (optional, wave 2, art/clj-tools-fs#5): journal
  `plan` to `path` (which must live outside `root` — see
  `tools.fs.journal`'s docstring) and take its advisory lockfile for
  the duration, refusing (throwing) if another live writer already holds
  it. Without `:journal`, behaves exactly as before: no lock, no journal,
  plain unlinking `rm`, and an interrupted plan's recovery is the caller's
  job (re-`snapshot`, re-`plan`, re-`apply!` — charter decision 4's
  convergence semantics, a completed plan re-plans to `[]`). With it, `rm`
  trash-stages instead of unlinking (see `tools.fs.journal`), an
  interrupted `apply!` is recovered with `fs/recover!` instead of retried
  directly, and a *completed* one can be undone with `fs/rollback!` — up
  until this same journal `path` is reused: reusing `path` for a new
  `apply!` after a prior run there finished (`:end`'d) truncates that
  prior run's journal and trash first (real unlinks, per
  `tools.fs.journal/truncate!`), consuming its rollback history to
  make way for the new one. Reusing `path` while a prior run is still
  mid-flight (crashed, not yet `recover!`'d) is refused — `recover!` it
  first. The lock and `:end` record are only written on this call's own
  `:ok`/`:aborted` return, never on an exception, so a real crash leaves
  both the lock and the journal exactly where `recover!` expects to find
  them. When journaled, `:chmod`/`:utimes` each cost one extra `lstat`
  per op (before the mutating syscall) so their `:done` record can carry
  the pre-op `:mode`/`:mtime-ms` as `:prior` — those ops' plan entries
  only record the new value, so `rollback!` needs the old one captured
  live rather than derivable from the plan.

  `opts`: `{:host host-impl :durability :none|:fsync|:barrier :journal
  path :lock-stale-ms n}`. `:durability` defaults to `:fsync`, applied to
  both data ops and journal writes alike. `:lock-stale-ms` defaults to
  `tools.fs.journal/default-stale-ms`. Throws immediately, before any
  IO, if `:durability` exceeds `(:durability-max (host/capabilities
  host))`.

  Returns `{:status :ok :completed [...]}` or `{:status :aborted :completed
  [...] :remaining [...] :failure {:op :clause}}`."
  [root plan opts]
  (let [h (anchored (or (:host opts) (throw (ex-info "fs/apply! requires :host in opts" {:opts opts}))) root)
        durability (:durability opts :fsync)
        journal-path (:journal opts)
        abs (fn [p] (str root "/" p))
        ordered (plan/canonical-order plan)]
    (validate-durability! h durability)
    (if journal-path
      (do
        (journal/acquire-lock! h journal-path (:lock-stale-ms opts journal/default-stale-ms))
        (let [prior (journal/journal-state h journal-path)]
          (cond
            (nil? prior) nil
            (:done? prior) (journal/truncate! h journal-path)
            :else (do (journal/release-lock! h journal-path)
                      (throw (ex-info "fs/apply!: journal at path has an incomplete prior run; call fs/recover! before starting a new plan"
                                       {:journal journal-path})))))
        (journal/write-begin! h journal-path ordered durability)
        (let [result (run-remaining! h abs ordered 0 [] durability journal-path)]
          (when (= :ok (:status result)) (journal/write-end! h journal-path durability))
          (journal/release-lock! h journal-path)
          result))
      (run-remaining! h abs ordered 0 [] durability nil))))

(defn recover!
  "Idempotent convergence replay after an `apply!` that journaled to
  `(:journal opts)` was interrupted — crashed, killed, or threw — before
  reaching `:ok`/`:aborted`. Reads the journal to learn both the plan that
  was running and exactly which op-boundary `:done` records landed, then
  resumes `run-remaining!` at the first op that has none: already-`:done`
  ops are never re-executed, because the journal — not re-checking
  preconditions and guessing which failures mean \"already did this\" vs.
  \"someone else changed it\" — is the source of truth for what already
  ran (art/clj-tools-fs#5).

  Calling `recover!` when there's nothing to recover is always safe:
  `{:status :nothing-to-recover}` if `path` has no journal (or no
  `:begin` record — also reaps a stale lock left by a crash between lock-
  acquire and that first write, see `tools.fs.journal/reap-stale-lock!`),
  `{:status :already-complete}` if the journal already has an `:end`
  record (the interrupted `apply!` actually finished, or `recover!` itself
  already ran). Otherwise takes over the lock (stealing it only if
  provably stale — a live writer's lock is refused, same as `apply!`) and
  returns the same `{:status :ok|:aborted ...}` shape `apply!` does.

  `opts`: `{:host host-impl :journal path :durability ... :lock-stale-ms
  n}` — `:journal` is required; `:durability` is applied to the remaining
  ops and to the journal's own `:end` record, defaulting to `:fsync`."
  [root opts]
  (let [h (anchored (or (:host opts) (throw (ex-info "fs/recover! requires :host in opts" {:opts opts}))) root)
        journal-path (or (:journal opts) (throw (ex-info "fs/recover! requires :journal in opts" {:opts opts})))
        durability (:durability opts :fsync)
        stale-ms (:lock-stale-ms opts journal/default-stale-ms)
        state (journal/journal-state h journal-path)]
    (validate-durability! h durability)
    (cond
      (nil? state)
      (do (journal/reap-stale-lock! h journal-path stale-ms) {:status :nothing-to-recover})

      (:done? state)
      {:status :already-complete}

      :else
      (let [{:keys [plan completed-count]} state
            abs (fn [p] (str root "/" p))]
        (journal/acquire-lock! h journal-path stale-ms)
        (let [already-completed (vec (take completed-count plan))
              result (run-remaining! h abs plan completed-count already-completed durability journal-path)]
          (when (= :ok (:status result)) (journal/write-end! h journal-path durability))
          (journal/release-lock! h journal-path)
          result)))))

(defn- undo-op!
  "Inverse of `execute-op!`, applied by `rollback!`. `:rm`'s inverse only
  makes sense under trash-staging (`journal-path` non-nil, which
  `rollback!` always has — it requires `:journal`): rename the file back
  from `(journal/trash-file-path journal-path idx)`, restoring its exact
  bytes without a copy. `:chmod`/`:utimes` invert from `prior` (see
  `prior-for-journal`/`journal/write-done!`) — the op itself only carries
  the value it *set*, not what it overwrote. `:symlink`'s inverse is
  creation-only in reverse: just remove it, same shape as `:write`'s.

  Every branch is guarded to be a no-op if its effect is already undone
  (checked live, the same live-vs-journal spirit as `apply!`'s own
  precondition re-checks) — `rollback!` itself has no per-step journal
  record the way `run-remaining!` has `:done`, so this idempotence is
  what makes a `rollback!` that's interrupted (crash, a genuinely failing
  op further down the undo sequence) safely retryable: already-undone
  steps are skipped rather than re-thrown against state that's no longer
  there to touch. `:chmod`/`:utimes` check *their own op's* value against
  live state (not `prior`) for this: if the live value no longer matches
  what the op set, either this step already undid it or something else
  changed it since — either way, stamping `prior` back over it now would
  be the wrong write."
  [h abs journal-path idx op prior]
  (case (:op op)
    :mkdir (when (host/lstat h (abs (:path op))) (host/remove-dir! h (abs (:path op))))
    :rm (when (host/lstat h (journal/trash-file-path journal-path idx))
          (host/rename! h (journal/trash-file-path journal-path idx) (abs (:path op))))
    :rmdir (when-not (host/lstat h (abs (:path op))) (host/make-dir! h (abs (:path op))))
    :write (when (host/lstat h (abs (:path op))) (host/remove-file! h (abs (:path op))))
    :copy (when (host/lstat h (abs (:to op))) (host/remove-file! h (abs (:to op))))
    :mv (when (host/lstat h (abs (:to op))) (host/rename! h (abs (:to op)) (abs (:from op))))
    :chmod (when (and (:mode prior)
                       (= (bit-and (:mode op) 07777)
                          (bit-and (or (:mode (host/lstat h (abs (:path op)))) 0) 07777)))
             (host/chmod! h (abs (:path op)) (:mode prior)))
    :utimes (when (and (:mtime-ms prior)
                        (= (:mtime-ms op) (:mtime-ms (host/lstat h (abs (:path op))))))
              (host/set-mtime! h (abs (:path op)) (:mtime-ms prior)))
    :symlink (when (host/lstat h (abs (:path op))) (host/remove-file! h (abs (:path op))))))

(defn rollback!
  "Undo a journaled `apply!`/`recover!` at `(:journal opts)`, in reverse
  canonical order, restoring `root` to its pre-plan state: `:mkdir`/
  `:rmdir` invert as `remove-dir!`/`make-dir!`, `:write`/`:copy` as
  removing what they created, `:mv` as the reverse rename, and `:rm` —
  the reason trash-staging exists (art/clj-tools-fs#5) — as a rename
  *back* from the journal's trash dir, no copy needed.

  Only ever undoes ops the journal actually marked `:done`: safe to call
  on a fully completed run (`:end`'d) or on one still mid-flight/crashed
  (undoes exactly the prefix that ran, leaving the never-attempted rest
  alone) — either way it takes the lock first, refusing the same as
  `apply!`/`recover!` if a live writer already holds it. On success,
  truncates the journal too — nothing left to roll back to, and any
  trash for those same `:rm`s has just been restored, not merely
  referenced.

  Returns `{:status :ok :undone [...ops, in the order undone...]}`, or
  `{:status :nothing-to-rollback}` if `path` has no journal (or no
  `:begin`) at all.

  `opts`: `{:host host-impl :journal path :lock-stale-ms n}` — `:journal`
  is required."
  [root opts]
  (let [h (anchored (or (:host opts) (throw (ex-info "fs/rollback! requires :host in opts" {:opts opts}))) root)
        journal-path (or (:journal opts) (throw (ex-info "fs/rollback! requires :journal in opts" {:opts opts})))
        stale-ms (:lock-stale-ms opts journal/default-stale-ms)
        state (journal/journal-state h journal-path)]
    (if (nil? state)
      {:status :nothing-to-rollback}
      (let [{:keys [plan completed-count prior-by-index]} state
            abs (fn [p] (str root "/" p))
            done-ops (vec (take completed-count plan))
            undo-order (reverse (map-indexed vector done-ops))]
        (journal/acquire-lock! h journal-path stale-ms)
        (doseq [[idx op] undo-order] (undo-op! h abs journal-path idx op (get prior-by-index idx)))
        (journal/truncate! h journal-path)
        (journal/release-lock! h journal-path)
        {:status :ok :undone (mapv second undo-order)}))))

(defn host-capabilities
  "`h`'s capability map: `:durability-max` (`:none`/`:fsync`/`:barrier`),
  `:folding-tier`, `:watch-tier`, `:hash-algs`, `:parallel-hash?`, and
  `:resolution` — `:dirfd` when `snapshot`/`apply!`/`recover!`/`rollback!`
  resolve paths under their root by never-follow descent from it
  (`tools.fs.host/Anchor`, charter decision 2), `:path` when every path
  is resolved from the filesystem root on each call."
  [h]
  (host/capabilities h))
