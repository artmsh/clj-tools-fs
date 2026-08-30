(ns corevector.fs.journal
  "Append-only crash journal + its advisory per-journal lockfile (art/
  corevector-fs#5, charter decision 4). Pure record format (EDN, one map
  per line); all IO goes through `Host`, the same seam `corevector.fs`
  itself uses, so this loads on clz too even though nothing here is ever
  exercised there in practice — `Host` is JVM-only (no clz adapter yet,
  see `corevector.fs.host`'s docstring).

  Journal path is always explicit (`apply!`/`recover!`'s `:journal` opt)
  and must live *outside* the tree it's journaling: `fs/snapshot` and
  `recover!`'s own re-stats would otherwise see the journal file and its
  lockfile as ordinary entries under `root`.

  Record shapes, one per line, written in this order and never rewritten:
  `{:type :begin :plan [...canonical-ordered ops...]}` once, before any
  op runs; `{:type :done :index i}` once per op, immediately after it
  succeeds — the fsync'd op-boundary record the format promises; `{:type
  :end}` once, only if every op in `:plan` completed. A journal with a
  `:begin` but no `:end` is exactly the signature of an interrupted
  `apply!` — `recover!` (`corevector.fs`) resumes it from the first index
  with no matching `:done`, never re-executing what already ran."
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [corevector.fs.host :as host]))

(def default-stale-ms
  "Default lock age (ms), at or past which `acquire-lock!`/
  `reap-stale-lock!` consider a lockfile stale even if its `:pid` looks
  alive — see `lock-stale?`. `0` means no grace period: stale as soon as
  it's checked, regardless of `:pid`."
  30000)

(defn lock-path [journal-path] (str journal-path ".lock"))

;; ---------------------------------------------------------------------
;; records

(defn- write-record! [h path record durability]
  (host/append-file! h path (str (pr-str record) "\n") durability))

(defn write-begin! [h path plan durability]
  (write-record! h path {:type :begin :plan plan} durability))

(defn write-done! [h path index durability]
  (write-record! h path {:type :done :index index} durability))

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
  `{:plan [...] :completed-count n :done? bool}`. `completed-count` is
  derived from the highest `:done :index` seen, not merely counted —
  `write-done!` is only ever called sequentially by `apply!`/`recover!`'s
  own loop, so a well-formed journal's `:done` indices are always the
  contiguous prefix `0..n-1`; a journal that violates that (hand-edited,
  written by something else, corrupted) throws `ex-info` rather than
  handing `recover!` a wrong resume index to silently act on."
  [h path]
  (let [records (read-records h path)
        begin (first (filter #(= :begin (:type %)) records))]
    (when begin
      (let [done-indices (vec (sort (into #{} (comp (filter #(= :done (:type %))) (map :index)) records)))
            n (count done-indices)]
        (when (not= done-indices (vec (range n)))
          (throw (ex-info "fs/recover!: journal :done indices aren't a contiguous 0..n-1 prefix"
                           {:journal path :done-indices done-indices})))
        {:plan (:plan begin)
         :completed-count n
         :done? (boolean (some #(= :end (:type %)) records))}))))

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
