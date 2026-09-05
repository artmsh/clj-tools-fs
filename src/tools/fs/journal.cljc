(ns tools.fs.journal
  "Append-only crash journal + its advisory per-journal lockfile (art/
  clj-tools-fs#5, charter decision 4). Pure record format (EDN, one map
  per line); all IO goes through `Host`, the same seam `tools.fs`
  itself uses, so this loads and runs on every host — including clz,
  which has had a real adapter since art/clj-tools-fs#28
  (`tools.fs.host.clz`) and exercises the journal, its lockfile and
  trash-staged `rm` for real in `tools.fs.host.clz-test`.

  Journal path is always explicit (`apply!`/`recover!`'s `:journal` opt)
  and must live *outside* the tree it's journaling: `fs/snapshot` and
  `recover!`'s own re-stats would otherwise see the journal file, its
  lockfile, and its trash dir (below) as ordinary entries under `root`.

  Trash-staged `rm` (charter decision 4): a journaled `apply!`/`recover!`
  turns each `:rm` into a rename into `(trash-dir path)` rather than an
  unlink — see `trash-file-path`. The real unlink is deferred until
  `truncate!`, which `apply!` calls automatically on a *completed*
  (`:end`'d) prior journal at the same path before starting a new plan
  there — so `fs/rollback!` (`tools.fs`) can always undo the most
  recently completed journaled `apply!`, restoring `:rm`'d bytes with a
  rename instead of a copy, right up until either `rollback!` itself or
  the next `apply!` at that path consumes that history.

  Record shapes, one per line, written in this order and never rewritten:
  `{:type :begin :plan [...canonical-ordered ops...]}` once, before any
  op runs; `{:type :done :index i}` (optionally `:prior {...}` — see
  `write-done!`, needed to invert `:chmod`/`:utimes` since their `:plan`
  entry only carries the new value) once per op, immediately after it
  succeeds — the fsync'd op-boundary record the format promises; `{:type
  :end}` once, only if every op in `:plan` completed. A journal with a
  `:begin` but no `:end` is exactly the signature of an interrupted
  `apply!` — `recover!` (`tools.fs`) resumes it from the first index
  with no matching `:done`, never re-executing what already ran."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [tools.fs.host :as host]))

(def default-stale-ms
  "Default lock age (ms), at or past which `acquire-lock!`/
  `reap-stale-lock!` consider a lockfile stale even if its `:pid` looks
  alive — see `lock-stale?`. `0` means no grace period: stale as soon as
  it's checked, regardless of `:pid`."
  30000)

(defn lock-path [journal-path] (str journal-path ".lock"))

(defn trash-dir
  "Journal-adjacent staging dir for trash-staged `rm` (art/clj-tools-fs#5,
  charter decision 4). `fs/apply!`/`fs/recover!` rename an `:rm` op's file
  here instead of unlinking it — see `trash-file-path` and `truncate!`."
  [journal-path]
  (str journal-path ".trash"))

(defn trash-file-path
  "Where op `index`'s `:rm` lands inside `(trash-dir journal-path)`. Named
  by plan index alone — unique within one journal's lifetime (indices are
  never reused until `truncate!` resets it), and deterministically
  recomputable by `recover!`/`rollback!` from the journal's own `:plan`,
  with no extra journal record needed to remember it."
  [journal-path index]
  (str (trash-dir journal-path) "/" index))

(defn ensure-trash-dir!
  "Create `(trash-dir journal-path)` if it doesn't exist yet. Safe to call
  before every trash-staged `rm`; no-op once the dir exists. Callers must
  already hold the journal's lock — see `acquire-lock!` — so this never
  races another writer."
  [h journal-path]
  (let [dir (trash-dir journal-path)]
    (when-not (host/lstat h dir)
      (host/make-dir! h dir)))
  nil)

(defn truncate!
  "Reclaim journal `path`: really unlinks everything trash-staged `rm`
  deferred (charter: \"real unlink deferred to journal truncation\") and
  deletes the journal file itself, resetting `path` to a clean slate a
  fresh `apply!` can reuse. Does *not* touch the lockfile — call this only
  while already holding it (`apply!`/`rollback!` do, around their own
  `write-begin!`/`release-lock!`). No-op on any piece that doesn't exist,
  so it's safe to call speculatively."
  [h path]
  (let [dir (trash-dir path)]
    (when (host/lstat h dir)
      (doseq [f (host/list-dir h dir)]
        (host/remove-file! h (str dir "/" f)))
      (host/remove-dir! h dir)))
  (when (host/read-file h path)
    (host/remove-file! h path))
  nil)

;; ---------------------------------------------------------------------
;; records

(defn- write-record! [h path record durability]
  (host/append-file! h path (str (pr-str record) "\n") durability))

(defn write-begin! [h path plan durability]
  (write-record! h path {:type :begin :plan plan} durability))

(defn write-done!
  "`prior` (optional): the pre-op live state `tools.fs/undo-op!` needs
  to invert ops whose journal `:plan` entry only carries the *new* value —
  `:chmod`/`:utimes` (art/clj-tools-fs#5's metadata ops) — e.g. `{:mode
  0644}`. Folded into the `:done` record as `:prior` when given; every
  other op passes no `prior`, so its `:done` record is unchanged from
  wave 1/the trash-rm slice. See `journal-state`'s `:prior-by-index`."
  ([h path index durability] (write-done! h path index durability nil))
  ([h path index durability prior]
   (write-record! h path (cond-> {:type :done :index index} prior (assoc :prior prior)) durability)))

(defn write-end! [h path durability]
  (write-record! h path {:type :end} durability))

(defn read-records
  "-> vector of parsed records, or `[]` if `path` doesn't exist yet."
  [h path]
  (if-let [content (host/read-file h path)]
    (into [] (comp (remove str/blank?) (map edn/read-string)) (str/split-lines content))
    []))

(defn journal-state
  "-> nil if `path` has no journal yet (or no `:begin` record — a crash
  between lock-acquire and the first append, see `reap-stale-lock!`), else
  `{:plan [...] :completed-count n :done? bool :prior-by-index {i ->
  prior}}`. `completed-count` is derived from the highest `:done :index`
  seen, not merely counted — `write-done!` is only ever called
  sequentially by `apply!`/`recover!`'s own loop, so a well-formed
  journal's `:done` indices are always the contiguous prefix `0..n-1`; a
  journal that violates that (hand-edited, written by something else,
  corrupted) throws `ex-info` rather than handing `recover!` a wrong
  resume index to silently act on. `:prior-by-index` collects every
  `:done` record's `:prior` (see `write-done!`), keyed by `:index` — `{}`
  when no `:done` record carried one; `tools.fs/rollback!` reads it
  to invert `:chmod`/`:utimes`."
  [h path]
  (let [records (read-records h path)
        begin (first (filter #(= :begin (:type %)) records))]
    (when begin
      (let [done-records (filter #(= :done (:type %)) records)
            done-indices (vec (sort (into #{} (map :index) done-records)))
            n (count done-indices)]
        (when (not= done-indices (vec (range n)))
          (throw (ex-info "fs/recover!: journal :done indices aren't a contiguous 0..n-1 prefix"
                           {:journal path :done-indices done-indices})))
        {:plan (:plan begin)
         :completed-count n
         :done? (boolean (some #(= :end (:type %)) records))
         :prior-by-index (into {} (comp (filter :prior) (map (juxt :index :prior))) done-records)}))))

;; ---------------------------------------------------------------------
;; advisory lock

(defn- lock-content [h] {:pid (host/process-id h) :ts (host/now-ms h)})

(defn- lock-stale? [h {:keys [pid ts]} stale-ms]
  (or (nil? ts)
      (>= (- (host/now-ms h) ts) stale-ms)
      (not (host/process-alive? h pid))))

(defn- read-lock [h journal-path]
  (some-> (host/read-file h (lock-path journal-path)) edn/read-string))

(defn acquire-lock!
  "Create `journal-path`'s lockfile. A stale lock (dead `:pid`, or older
  than `stale-ms`) is stolen — removed and recreated; a live one is
  refused: throws `ex-info` rather than clobbering a concurrent writer
  (charter decision: concurrent overlapping `apply!` is refused, never
  undefined). -> nil."
  ([h journal-path] (acquire-lock! h journal-path default-stale-ms))
  ([h journal-path stale-ms]
   (let [path (lock-path journal-path)
         create! #(host/create-file! h path (pr-str (lock-content h)))]
     (try
       (create!)
       (catch Exception e
         (let [existing (read-lock h journal-path)]
           (if (and existing (lock-stale? h existing stale-ms))
             (do (host/remove-file! h path) (create!))
             (throw (ex-info "fs/apply!: journal lock held by a live writer, refusing"
                              {:journal journal-path :lock existing} e)))))))
   nil))

(defn release-lock! [h journal-path]
  (let [path (lock-path journal-path)]
    (when (host/read-file h path) (host/remove-file! h path)))
  nil)

(defn reap-stale-lock!
  "No-op unless `journal-path`'s lockfile exists and is provably stale, in
  which case it's removed. Covers the narrow crash window between
  `acquire-lock!` and the first `write-begin!` — `journal-state` sees no
  journal at all there, so `recover!`'s ordinary resume path never runs,
  but the lock still needs reclaiming."
  ([h journal-path] (reap-stale-lock! h journal-path default-stale-ms))
  ([h journal-path stale-ms]
   (when-let [existing (read-lock h journal-path)]
     (when (lock-stale? h existing stale-ms)
       (host/remove-file! h (lock-path journal-path))))
   nil))
