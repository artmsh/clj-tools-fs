(ns corevector.fs.plan
  "Pure plan algebra: op constructors, canonical ordering, `fuse` (plan
  simplification), `check` (zero-IO conflict scan), `resolve-conflicts`,
  and `simulate` (the oracle). No host IO anywhere in this namespace —
  everything here operates on snapshot values (sorted maps) and plan
  values (vectors of op maps), which makes it runnable, unmodified, on
  JVM Clojure, Babashka, and clz alike.

  Op map shape (frozen, art/corevector-fs#3): `{:op :pre :crash :recover
  & op-specific-keys}`.

  - `:pre` — vector of precondition clauses `{:path :kind :provenance}`,
    plus `:hash` on a `:kind :hash` clause. `:kind` in `#{:absent :present
    :file :dir :symlink :non-dir :empty-dir :hash}`. `:provenance` is
    `:stat` for every wave-1 clause; `:hash`-provenance clauses (charter
    decision 7, `:verify :bytes` — see `rm`) carry `:provenance :hash` and
    an alg-tagged `:hash` string (`corevector.fs.hash/tag`) to compare
    against.
  - `:crash` — always `:atomic`: every op here is either a single atomic
    syscall (mkdir/rename/unlink/rmdir/chmod/utimes/symlink) or a
    tmp-write + fsync + atomic-rename (write/copy) — see
    `corevector.fs.host`. Wave 2's trash-staged `rm` (art/corevector-fs#5,
    when `apply!`/`recover!` are given `:journal`) stays `:atomic` too: it
    swaps the single `unlink` syscall for a single `rename` into the
    journal's trash dir, not a multi-step sequence. `:chmod`/`:utimes`
    stay `:atomic` under `:journal` too, for the same reason: capturing
    the prior mode/mtime for `rollback!` (`corevector.fs`'s `undo-op!`) is
    an `lstat` — a read, not a second mutating syscall — before the one
    `chmod`/`utimes` call.
  - `:recover` — always `:reconverge` in wave 1 (recovery = re-plan against
    the same desired state, charter decision 4); there's no journal yet
    (wave 2) to recover *from*, so this is a documented placeholder."
  (:require [clojure.string :as str]))

;; ---------------------------------------------------------------------
;; portable helpers

(defn parent-path
  "`path`'s parent, or `\"\"` at the snapshot root. Public: also used by
  `corevector.fs.editor`'s `rewrite-names` (art/corevector-fs#6)."
  [path]
  (let [i (str/last-index-of path \/)]
    (if i (subs path 0 i) "")))

(defn- path-depth [path] (count (filter #(= % \/) path)))

(defn utf8-byte-length
  "UTF-8 encoded byte length of `s`, computed without any host/Java
  interop so it stays clz-safe. Iterates UTF-16 code units, so it slightly
  overcounts astral (surrogate-pair) codepoints — acceptable here: this
  feeds `simulate`'s synthetic `:size`, and the oracle only exercises
  ASCII content (see `corevector.fs.oracle-runner`), where this is exact."
  [^String s]
  (reduce (fn [acc cp]
            (+ acc (cond (< cp 0x80) 1 (< cp 0x800) 2 :else 3)))
          0
          (map int s)))

;; ---------------------------------------------------------------------
;; op constructors (pure; no !)

(defn- parent-dir-clause [path]
  (let [parent (parent-path path)]
    (when (not= parent "")
      [{:path parent :kind :dir :provenance :stat}])))

(defn mkdir
  "Op: create directory `path`. Parent (if not the snapshot root) must
  already be a directory; `path` itself must be absent."
  [path]
  {:op :mkdir
   :path path
   :pre (into [{:path path :kind :absent :provenance :stat}] (parent-dir-clause path))
   :crash :atomic
   :recover :reconverge})

(defn mv
  "Op: rename `from` to `to` (files or whole directory subtrees — a
  directory move is a single atomic host rename, and a prefix rewrite of
  every descendant key in `simulate`/`check`'s snapshot algebra). No
  replace: `to` must be absent."
  [from to]
  {:op :mv
   :from from
   :to to
   :pre (into [{:path from :kind :present :provenance :stat}
               {:path to :kind :absent :provenance :stat}]
              (parent-dir-clause to))
   :crash :atomic
   :recover :reconverge})

(defn copy
  "Op: copy `from` to `to`. Wave 1 scope: `from` must be a file or symlink
  (not a directory) — recursive directory copy is future work; no replace:
  `to` must be absent.

  `opts` (optional, art/corevector-fs#6 slice 4): `{:external? true :size n
  :hash h}`. `from` is normally root-relative, like every other path in a
  plan — `fs/apply!`'s `abs` prefixes it with the same `root` as `to`. Set
  `:external? true` when `from` is instead an *absolute* path outside that
  root entirely (`fs/reconcile`'s only use: pulling a file's bytes from a
  second tree's own root, which `fs/apply!`'s single-root model has no
  other way to reach). `execute-op!` skips `abs` on `:from` when
  `:external?`; `:pre` correspondingly drops the `from` `:non-dir` clause
  (checking a live-`abs`'d `from` against the wrong tree would either miss
  entirely or hit an unrelated path) — `:size` (required, from the source
  side's own snapshot entry) stands in for what that clause would have
  verified, and is also what `apply-op-to-snapshot` uses to synthesize
  `to`'s simulated entry, since it has no snapshot to `get :from` out of.
  `:hash`, if given, rides along for provenance/debugging only — nothing
  here checks it live (contrast `rm`'s `:verify :bytes`, a real live
  precondition)."
  ([from to] (copy from to nil))
  ([from to {:keys [external? size hash]}]
   (when (and external? (nil? size))
     (throw (ex-info "plan/copy: :external? true requires :size" {})))
   (cond-> {:op :copy
            :from from
            :to to
            :pre (into (if external?
                         [{:path to :kind :absent :provenance :stat}]
                         [{:path from :kind :non-dir :provenance :stat}
                          {:path to :kind :absent :provenance :stat}])
                       (parent-dir-clause to))
            :crash :atomic
            :recover :reconverge}
     external? (assoc :external? true :size size)
     (and external? hash) (assoc :hash hash))))

(defn write
  "Op: create `path` with string `content` (UTF-8). `path` must be absent."
  [path content]
  {:op :write
   :path path
   :content content
   :size (utf8-byte-length content)
   :pre (into [{:path path :kind :absent :provenance :stat}] (parent-dir-clause path))
   :crash :atomic
   :recover :reconverge})

(defn rm
  "Op: remove file or symlink `path` (never a directory — see `rmdir`).

  `opts` (optional): `{:verify :bytes :hash \"blake3:<hex>\"}` —
  art/corevector-fs#5, charter decision 7. Adds a `:kind :hash
  :provenance :hash` clause to `:pre` requiring `path`'s content to still
  hash to `hash` *at execution time* (freshly read, live — see
  `corevector.fs/apply!`'s `live-clause-holds?`), not just at whatever
  earlier moment (typically a `corevector.fs/with-attrs` dedupe scan)
  decided `path` was a candidate for removal. This is what closes the
  TOCTOU window a hash-justified rm would otherwise have: content can
  change between \"I found a duplicate\" and \"I deleted it\". Without
  `:verify`, `rm` only checks `path` still exists and isn't a dir, exactly
  as wave 1.

  `check` (zero-IO) can only judge a `:hash` clause against a snapshot
  that was itself put through `with-attrs` — an un-enriched entry has no
  `:hash` to compare, so the clause conservatively fails rather than
  passing on missing data."
  ([path] (rm path nil))
  ([path {:keys [verify hash]}]
   (when (and verify (not= verify :bytes))
     (throw (ex-info "plan/rm: unsupported :verify" {:verify verify})))
   (when (and verify (nil? hash))
     (throw (ex-info "plan/rm: :verify :bytes requires :hash" {})))
   {:op :rm
    :path path
    ;; :non-dir MUST stay first: fs/apply!'s run-remaining! walks :pre with
    ;; `some`, left to right, short-circuiting at the first failing clause.
    ;; A :hash clause is checked live by re-reading path's bytes
    ;; (host/hash-file) with no lstat/dir check of its own — if the hash
    ;; clause ever ran before :non-dir, an rm targeting a directory would
    ;; hit a raw IOException ("Is a directory") instead of a clean
    ;; :aborted. Keeping :non-dir first means a directory target always
    ;; fails there and the hash clause is never reached.
    :pre (cond-> [{:path path :kind :non-dir :provenance :stat}]
           verify (conj {:path path :kind :hash :provenance :hash :hash hash}))
    :crash :atomic
    :recover :reconverge}))

(defn rmdir
  "Op: remove empty directory `path`."
  [path]
  {:op :rmdir
   :path path
   :pre [{:path path :kind :empty-dir :provenance :stat}]
   :crash :atomic
   :recover :reconverge})

(defn chmod
  "Op: set `path`'s POSIX permission bits to `mode` (an int; see
  `corevector.fs.host/chmod!`). `path` must already exist — any type, but
  note `chmod!` follows a symlink at `path` to its target (no portable
  `lchmod`; see that docstring) — unlike `utimes` below."
  [path mode]
  {:op :chmod
   :path path
   :mode mode
   :pre [{:path path :kind :present :provenance :stat}]
   :crash :atomic
   :recover :reconverge})

(defn utimes
  "Op: set `path`'s mtime to `mtime-ms` (epoch milliseconds). `path` must
  already exist; never dereferences a symlink at `path`."
  [path mtime-ms]
  {:op :utimes
   :path path
   :mtime-ms mtime-ms
   :pre [{:path path :kind :present :provenance :stat}]
   :crash :atomic
   :recover :reconverge})

(defn symlink
  "Op: create a symlink at `path` whose content is the verbatim string
  `target` (creation only — charter decision 2 scopes wave 2's metadata
  ops to creating symlinks, not retargeting one that already exists;
  that's an `rm` + `symlink`). `target` is never validated or resolved —
  a dangling symlink is legal — so unlike `copy`/`mv`, this has no `:pre`
  clause on `target` at all; `path` itself must be absent."
  [path target]
  {:op :symlink
   :path path
   :target target
   :pre (into [{:path path :kind :absent :provenance :stat}] (parent-dir-clause path))
   :crash :atomic
   :recover :reconverge})

;; ---------------------------------------------------------------------
;; canonical ordering

(defn- primary-depth-path [op]
  (case (:op op)
    :mkdir (:path op)
    (:rm :rmdir) (:path op)
    nil))

(defn- reassign [indexed-group sorted-group]
  ;; indexed-group and sorted-group are both seqs of [orig-idx op]; returns
  ;; {orig-idx -> op} placing sorted-group's ops back into indexed-group's
  ;; original index slots, in sorted-group's order.
  (into {} (map (fn [[orig-idx _] [_ new-op]] [orig-idx new-op]) indexed-group sorted-group)))

(defn canonical-order
  "Reorder `plan`: `:mkdir` ops among themselves depth-ascending (parents
  before children), `:rm`/`:rmdir` ops among themselves depth-descending
  (children before parents), everything else keeps its original relative
  position. Both reorderings are stable (equal-depth ops keep their
  original relative order) and every op stays in the slot it started in —
  only the *order among a group's own ops* changes, so a non-mkdir/rm/rmdir
  op never moves."
  [plan]
  (let [indexed (vec (map-indexed vector plan))
        mkdirs (filter #(= :mkdir (:op (second %))) indexed)
        removals (filter #(#{:rm :rmdir} (:op (second %))) indexed)
        depth-of (comp path-depth primary-depth-path second)
        sorted-mkdirs (sort-by depth-of mkdirs)
        sorted-removals (sort-by depth-of (fn [a b] (compare b a)) removals)
        slot->op (merge (reassign mkdirs sorted-mkdirs)
                         (reassign removals sorted-removals))]
    (mapv (fn [[idx op]] (get slot->op idx op)) indexed)))

;; ---------------------------------------------------------------------
;; implied parent mkdirs — shared by `corevector.fs.differ/plan-diff` and
;; `corevector.fs.reconcile/reconcile` (art/corevector-fs#6): both diff
;; algorithms can emit a create-ish op targeting a path whose parent isn't
;; independently known to exist yet (charter design example 6:
;; bulk-restructure moves/creates into a not-yet-existing parent), so both
;; need the same "walk every create op's ancestor chain, mkdir whatever
;; isn't already a directory or already mkdir'd in this same plan" pass.

(defn ancestor-chain
  "`path`'s ancestors, nearest first, stopping before the snapshot root
  (`\"\"`)."
  [path]
  (->> path (iterate parent-path) rest (take-while #(not= % ""))))

(defn op-target
  "The single path `op` would newly create, or nil for an op that doesn't
  (`:rm`/`:rmdir`/`:chmod`/`:utimes` create nothing; `:copy`'s target is
  `:to`, same as `:write`/`:symlink`)."
  [op]
  (case (:op op)
    (:mv :copy) (:to op)
    (:write :symlink :mkdir) (:path op)
    nil))

(defn implied-mkdirs
  "Every ancestor of every create-ish op's target in `ops` that isn't
  already a directory in `old` (a snapshot) and isn't already `mkdir`'d by
  `ops` itself — as a vector of `mkdir` ops, unordered (callers run this
  through `canonical-order` regardless)."
  [ops old]
  (let [targets (into (sorted-set) (keep op-target) ops)
        ;; eager 2-arg mapcat, not the 1-arg transducer form: clz's
        ;; mapcat builtin only supports (mapcat f coll), not (mapcat f).
        needed (into (sorted-set) (mapcat ancestor-chain targets))
        already-dir? (fn [p] (= :dir (:type (get old p))))
        already-mkdir (into #{} (comp (filter #(= :mkdir (:op %))) (map :path)) ops)]
    (mapv mkdir (remove #(or (already-dir? %) (contains? already-mkdir %)) needed))))

;; ---------------------------------------------------------------------
;; pure snapshot algebra (shared by `check` and `simulate`)

(defn- default-dir-entry []
  {:type :dir :size 0 :mtime-ms 0 :mode 0755 :nlink 1 :ino -1 :dev -1})

(defn default-file-entry
  "Placeholder `:file` entry shape for a `size`-byte file with no real
  stat data (`:mtime-ms 0`, inert `:ino`/`:dev`) — what `simulate`
  produces for a `write` op. Public so `corevector.fs.editor/write-content`
  (art/corevector-fs#6) builds structurally identical entries: a desired
  snapshot authored purely from value editors stays convergent with
  `simulate ∘ plan-diff` with no special-casing needed."
  [size]
  {:type :file :size size :mtime-ms 0 :mode 0644 :nlink 1 :ino -1 :dev -1})

(defn- default-symlink-entry
  "`:size` mirrors what a real `lstat` reports for a symlink: the byte
  length of its own target string, not anything about what it points at
  (never resolved — charter decision 2)."
  [target]
  {:type :symlink :size (utf8-byte-length target) :mtime-ms 0 :mode 0777
   :nlink 1 :ino -1 :dev -1 :target target})

(defn subtree-range
  "All `[path entry]` pairs in `snap` equal to `prefix`, or lexically under
  it (`prefix/...`). Public: shared with `corevector.fs.editor/move`
  (art/corevector-fs#6), which needs the same subtree-carrying rewrite
  this namespace's own `:mv` case (below) uses."
  [snap prefix]
  (concat (when-let [e (get snap prefix)] [[prefix e]])
          (subseq snap >= (str prefix "/") < (str prefix "/￿"))))

(defn rewrite-prefix
  "`path`, with its `old-prefix` lexical prefix replaced by `new-prefix`.
  Public: see `subtree-range` above."
  [path old-prefix new-prefix]
  (if (= path old-prefix)
    new-prefix
    (str new-prefix (subs path (count old-prefix)))))

(defn apply-op-to-snapshot
  "Pure transform: `snap` as it would look after `op` succeeds. Total —
  never throws — but only *correct* when `op`'s `:pre` already holds
  against `snap`; callers that haven't checked that (i.e. everything but
  `check` itself, which uses this to thread virtual state through an
  unchecked plan) must run `check` first. Produced entries for new paths
  carry real `:type`/`:size` (what the oracle actually compares) and inert
  placeholder `:mtime-ms 0 :mode ... :nlink 1 :ino -1 :dev -1` — those
  fields are host/timing-dependent and deliberately not simulated."
  [snap op]
  (case (:op op)
    :mkdir (assoc snap (:path op) (default-dir-entry))
    :rm (dissoc snap (:path op))
    :rmdir (dissoc snap (:path op))
    :write (assoc snap (:path op) (default-file-entry (:size op)))
    :copy (if (:external? op)
            ;; from names a path outside snap's own tree entirely (see
            ;; plan/copy) — nothing to `get`; :size on the op is what
            ;; stands in for the source entry's own.
            (assoc snap (:to op) (default-file-entry (:size op)))
            (if-let [src (get snap (:from op))]
              (assoc snap (:to op) src)
              snap))
    :mv (let [{:keys [from to]} op
              moved (seq (subtree-range snap from))]
          (if moved
            (as-> snap s
              (reduce (fn [s [p _]] (dissoc s p)) s moved)
              (reduce (fn [s [p e]] (assoc s (rewrite-prefix p from to) e)) s moved))
            snap))
    :chmod (update snap (:path op) assoc :mode (:mode op))
    :utimes (update snap (:path op) assoc :mtime-ms (:mtime-ms op))
    :symlink (assoc snap (:path op) (default-symlink-entry (:target op)))))

;; ---------------------------------------------------------------------
;; check: zero-IO, complete conflict scan

(defn kind-satisfied?
  "Core precondition semantics: does `entry` (nil if absent) — plus, for
  `:empty-dir` only, `no-children?`, and for `:hash` only, `expected-hash`
  — satisfy `kind`? Shared by `check` (snapshot-based, below) and
  `corevector.fs/apply!` (live-lstat-based): the one place the actual
  precondition *meaning* is defined, so the two can't drift apart.

  `:hash` compares `entry`'s own `:hash` field against `expected-hash` (an
  alg-tagged string, `corevector.fs.hash/tag`) — absent entry, absent
  `:hash` on the entry, or a mismatch all fail the clause. `entry` only
  carries `:hash` when it came from a `corevector.fs/with-attrs`-enriched
  snapshot (`check`) or was freshly computed live (`corevector.fs/apply!`
  — see `live-clause-holds?`); this is what backs `:verify :bytes`
  (`rm`, charter decision 7)."
  ([kind entry no-children?] (kind-satisfied? kind entry no-children? nil))
  ([kind entry no-children? expected-hash]
   (case kind
     :absent (nil? entry)
     :present (some? entry)
     :file (= :file (:type entry))
     :dir (= :dir (:type entry))
     :symlink (= :symlink (:type entry))
     :non-dir (and (some? entry) (not= :dir (:type entry)))
     :empty-dir (and (= :dir (:type entry)) no-children?)
     :hash (and (some? expected-hash) (= expected-hash (:hash entry))))))

(defn- clause-holds? [snap {:keys [path kind hash]}]
  (let [entry (get snap path)
        no-children? (or (not= kind :empty-dir)
                          (empty? (subseq snap >= (str path "/") < (str path "/￿"))))]
    (kind-satisfied? kind entry no-children? hash)))

(defn- fold-key [case-mode fold-fn path]
  (case case-mode
    :sensitive path
    (fold-fn path)))

(defn- op-new-paths
  "Paths this op would introduce as new sorted-map keys — the ones a
  case-folded destination collision could hide (existing snapshot paths are
  checked too, via `snap`'s own keys, in `check`)."
  [op]
  (case (:op op)
    :mkdir [(:path op)]
    :write [(:path op)]
    :copy [(:to op)]
    :mv [(:to op)]
    :symlink [(:path op)]
    []))

(defn check
  "Zero-IO, complete conflict scan of `plan` against `snap`. Threads a
  virtual snapshot through the plan (canonical order) so every op sees the
  effect of the ones before it, and — unlike a scan that stops at the first
  problem — keeps going after a failed precondition (advancing virtual
  state optimistically, as if it had succeeded) so a single call surfaces
  every conflict in the plan, Stow-style.

  `opts`: `{:case :sensitive|:ascii|:unicode :fold fold-fn}` — see
  `corevector.fs.selector`'s `:case` docs; `:fold` is required for
  `:unicode` (selector.cljc/plan.cljc stay host-free, so no fold fn is
  built in).

  Returns `{:ok? bool :conflicts [...]}`. Conflict shapes:
  `{:conflict :precondition :op-index i :op op :clause c}` and
  `{:conflict :case-collision :fold-key k :paths #{...}}`."
  ([snap plan] (check snap plan {}))
  ([snap plan {:keys [case-mode fold] :or {case-mode :sensitive} :as opts}]
   (let [plan (canonical-order plan)
         fold-fn (case case-mode
                   :sensitive identity
                   :ascii str/lower-case
                   :unicode (or fold (throw (ex-info "check: :case :unicode requires :fold" {:opts opts}))))
         [virtual-snap conflicts]
         (reduce
          (fn [[snap conflicts] [i op]]
            (let [bad (remove #(clause-holds? snap %) (:pre op))
                  conflicts (into conflicts
                                  (map (fn [clause] {:conflict :precondition :op-index i :op op :clause clause}))
                                  bad)]
              [(apply-op-to-snapshot snap op) conflicts]))
          [snap []]
          (map-indexed vector plan))
         new-paths (mapcat op-new-paths plan)
         all-paths (concat (keys snap) new-paths)
         collisions (->> all-paths
                         (group-by #(fold-key case-mode fold-fn %))
                         (filter (fn [[_ paths]] (< 1 (count (distinct paths)))))
                         (map (fn [[k paths]] {:conflict :case-collision :fold-key k :paths (set paths)})))
         collisions (if (= case-mode :sensitive) [] collisions)
         conflicts (into conflicts collisions)]
     {:ok? (empty? conflicts) :conflicts conflicts})))

(defn resolve-conflicts
  "Apply policy fns to `plan` given a `check` result, producing a revised
  plan. Each policy fn is `(fn [plan conflict] plan')`, applied in order
  over `conflicts`; unhandled conflicts (no policy touches them) leave
  `plan` unchanged for that conflict. Wave 1 ships no built-in policies —
  callers supply their own (e.g. drop the offending op, rename the
  destination) — this is just the fold."
  [plan conflicts policies]
  (reduce (fn [plan conflict]
            (reduce (fn [plan policy] (policy plan conflict)) plan policies))
          plan
          conflicts))

;; ---------------------------------------------------------------------
;; simulate: THE oracle

(defn simulate
  "`(snapshot, plan) -> snapshot'`. Pure, total on checked plans (see
  `apply-op-to-snapshot`) — does not itself call `check`; callers are
  expected to have (this mirrors `apply!`, which likewise trusts a prior
  `check` and only re-validates preconditions live, per-op, at IO time)."
  [snap plan]
  (reduce apply-op-to-snapshot snap (canonical-order plan)))

;; ---------------------------------------------------------------------
;; fuse: pure plan-simplification pass (art/corevector-fs#5, part 4/4)
;;
;; Two independent rewrites, each applied to a fixed point (plan length
;; strictly decreases on every successful rewrite — either two ops become
;; one, or one op is dropped outright — so this always terminates):
;;
;; - mv-chain fusion (charter #1 decision 6): `mv a b` followed, anywhere
;;   later, by `mv b c`, with nothing in between referencing `b`'s or
;;   `c`'s subtree, collapses to a single `mv a c` — dropping `b`'s
;;   precondition entirely, per the charter, rather than keeping it as an
;;   intermediate clause. Safe because nothing between the two ops
;;   references either subtree, so the second can be freely commuted
;;   leftward past everything in between (disjoint-subtree ops commute
;;   under `apply-op-to-snapshot`) to sit immediately after the first;
;;   once adjacent, two `mv`'s prefix-rewrites (a->b then b->c) compose to
;;   exactly one (a->c). The degenerate case `c = a` (a round trip) fuses
;;   to *no* op at all rather than a self-contradictory `mv a a` (whose
;;   own `:pre` would demand `a` both present and absent) — dropping both
;;   is what `simulate` already computes for a round trip anyway.
;; - redundant-mkdir elimination: a `mkdir X` that's a plain duplicate of
;;   an earlier, still-standing `mkdir X` (nothing between removed or
;;   moved `X` away) is dropped outright — `apply-op-to-snapshot`'s
;;   `:mkdir` case is `assoc`, idempotent, so removing the duplicate
;;   changes nothing about the resulting snapshot at any point in the
;;   plan.
;;
;; Deliberately does NOT touch `:write`/`:copy`: two ops that create the
;; same path with (potentially) different content are a real conflict,
;; not a redundancy — `check`'s ordinary precondition semantics already
;; catch it (the second op's `:absent` clause fails against the first
;; op's effect) — and fusion must never paper over that by silently
;; keeping only the last one ("last-wins"), per charter decision 6.
;; `fuse` doesn't call `check` itself (same contract as `simulate`) — a
;; caller runs `check` on the fused plan same as any hand-written one.

(defn- op-paths [op]
  (case (:op op)
    (:mv :copy) [(:from op) (:to op)]
    (:mkdir :write :rm :rmdir :chmod :utimes :symlink) [(:path op)]))

(defn- subtree-overlap?
  "`p` and `q` name the same path, or one is a path-prefix ancestor of the
  other — the condition under which two ops referencing them can't be
  assumed independent (one could create, remove, or move what the other
  depends on)."
  [p q]
  (or (= p q)
      (str/starts-with? p (str q "/"))
      (str/starts-with? q (str p "/"))))

(defn- op-touches? [op path]
  (some #(subtree-overlap? % path) (op-paths op)))

(defn- find-fuse-partner
  "Scanning `plan` forward from index `j0` (< `n`), the index of the first
  `:mv` whose `:from` is `b` — provided nothing from `j0` up to it touches
  `b`'s subtree first (which would sever the chain: `b` as `op-i` left it
  is gone or changed before any later `mv` could pick it back up). nil if
  no such index exists."
  [plan j0 n b]
  (loop [j j0]
    (cond
      (= j n) nil
      (and (= :mv (:op (nth plan j))) (= b (:from (nth plan j)))) j
      (op-touches? (nth plan j) b) nil
      :else (recur (inc j)))))

(defn- try-fuse-mv-chain
  "One rewrite: find the first fusable `mv a b` / `mv b c` pair in `plan`
  and return the plan with them collapsed (to `mv a c`, or dropped
  outright if `c = a`), or nil if there is none. Two separate scans,
  necessarily: `find-fuse-partner` only knows to check for ops touching
  `b`'s subtree while it's still searching for `j` (since `c` isn't known
  until `j` — the fusion partner — is found); the ops strictly between `i`
  and `j` are then checked for touching `c`'s subtree too, only now
  computable."
  [plan]
  (let [n (count plan)]
    (loop [i 0]
      (if (= i n)
        nil
        (let [op-i (nth plan i)]
          (if (not= :mv (:op op-i))
            (recur (inc i))
            (let [a (:from op-i), b (:to op-i)
                  j (find-fuse-partner plan (inc i) n b)]
              (if (nil? j)
                (recur (inc i))
                (let [c (:to (nth plan j))
                      between (subvec plan (inc i) j)]
                  (if (some #(op-touches? % c) between)
                    (recur (inc i))
                    (vec (concat (subvec plan 0 i)
                                  (when (not= c a) [(mv a c)])
                                  between
                                  (subvec plan (inc j) n)))))))))))))

(defn- fuse-mv-chains [plan]
  (loop [plan plan]
    (if-let [plan' (try-fuse-mv-chain plan)]
      (recur plan')
      plan)))

(defn- clears-mkdir-tracking?
  "Does `op` remove or move `path` away, invalidating an earlier `mkdir
  path` as still-standing?"
  [op path]
  (case (:op op)
    (:rm :rmdir) (subtree-overlap? path (:path op))
    :mv (or (subtree-overlap? path (:from op)) (subtree-overlap? path (:to op)))
    false))

(defn- eliminate-redundant-mkdirs [plan]
  (loop [seen #{}, out [], remaining (seq plan)]
    (if (empty? remaining)
      out
      (let [op (first remaining)
            seen (into #{} (remove #(clears-mkdir-tracking? op %)) seen)]
        (if (and (= :mkdir (:op op)) (contains? seen (:path op)))
          (recur seen out (rest remaining))
          (recur (cond-> seen (= :mkdir (:op op)) (conj (:path op)))
                 (conj out op)
                 (rest remaining)))))))

(defn fuse
  "Pure plan-simplification pass — see this section's namespace comment,
  just above, for the two rewrites and why each is safe. Returns a plan,
  possibly shorter than the input — a round-trip mv chain fuses down to no
  op at all, so `(fuse plan)` can come back `[]` for a non-empty `plan`;
  that's correct, not an error, `apply!` on `[]` is a well-defined no-op.
  Run `check` on the result yourself, same as any hand-written plan."
  [plan]
  (loop [plan (vec plan)]
    (let [plan' (eliminate-redundant-mkdirs (fuse-mv-chains plan))]
      (if (= (count plan') (count plan))
        plan'
        (recur plan')))))

;; ---------------------------------------------------------------------
;; dry-run: structured itemization (rsync `-ni`-style: one line, one verb,
;; per op)

(defn- itemize-op [op]
  (case (:op op)
    :mkdir {:op :mkdir :verb :create :path (:path op)}
    :write {:op :write :verb :create :path (:path op)}
    :copy {:op :copy :verb :create :from (:from op) :to (:to op)}
    :mv {:op :mv :verb :rename :from (:from op) :to (:to op)}
    :rm {:op :rm :verb :delete :path (:path op)}
    :rmdir {:op :rmdir :verb :delete :path (:path op)}
    :chmod {:op :chmod :verb :modify :path (:path op)}
    :utimes {:op :utimes :verb :modify :path (:path op)}
    :symlink {:op :symlink :verb :create :path (:path op)}))

(defn- itemize-line [{:keys [op verb path from to]}]
  (let [flag (case verb :create "+" :delete "-" :rename "~" :modify "!")
        kind (case op (:mkdir :rmdir) "d" "f")]
    (case verb
      :rename (str "~" kind " " from " -> " to)
      (str flag kind " " (or path to)))))

(defn dry-run
  "rsync `-ni`-style preview: `check` `plan` against `snap`, then itemize
  in canonical order. Returns `{:ok? bool :conflicts [...] :items [...]}`
  where each item is `(itemize-op op)` plus `:line` (a human-readable
  string) and, when that op has a conflict, `:conflicts [...]`."
  ([snap plan] (dry-run snap plan {}))
  ([snap plan opts]
   (let [ordered (canonical-order plan)
         {:keys [ok? conflicts]} (check snap ordered opts)
         conflicts-by-index (group-by :op-index (filter #(= :precondition (:conflict %)) conflicts))]
     {:ok? ok?
      :conflicts conflicts
      :items (into []
                    (map-indexed
                     (fn [i op]
                       (let [item (itemize-op op)]
                         (cond-> (assoc item :line (itemize-line item))
                           (seq (conflicts-by-index i)) (assoc :conflicts (conflicts-by-index i))))))
                    ordered)})))
