(ns corevector.fs.watch
  "`fs/live!`'s portable core: standing queries over a subtree as a stream
  of **snapshot deltas** (art/corevector-fs#7, charter decision 10).

  Charter decision 10 in one line: *the universal polling tier is the
  implementation; a native watcher is a latency upgrade only, and never
  changes what a consumer sees.* Both halves of that are structural here,
  not aspirational:

  - **Consumers never see events.** The only thing this namespace hands
    back is a `delta` — `{:entered :exited :changed}` sorted-maps computed
    by comparing two snapshots (`diff`). Whether the rescan that produced
    the second snapshot was triggered by a timer or by an FSEvents
    callback is invisible in the result. That is what lets the native tier
    ship later without an API change.
  - **Events are only ever hints.** `hint` records that *something*
    happened under a directory; it never carries what happened, and
    nothing derives a delta from it. Its entire effect is to narrow the
    next `poll!`'s rescan to the directories named (after `:debounce-ms`
    of quiet), and `{:kind :overflow}` — the case every native watcher
    eventually reports when its kernel queue drops events — simply
    discards that narrowing and forces a full rescan. A dropped or
    duplicated hint therefore costs latency or CPU, never correctness:
    the snapshot comparison is the source of truth in every path.

  **Pull, not push.** The watcher is a plain value and `poll!` is an
  ordinary function returning `[state' delta]`. No thread, no timer, no
  callback lives here, which is what keeps this file portable across all
  three targets (JVM Clojure, Babashka, clz) and what makes the delta
  logic testable without a clock. The loop that calls `poll!` on an
  interval is `corevector.fs.watch.driver/live!` — plain `.clj`,
  JVM/bb-only, same fencing `corevector.fs.host.digest` uses for the same
  reason (clz has no threads).

  **Two rescan modes** (`:mode`):

  - `:poll` (default) — every `poll!` re-snapshots the whole root. This is
    the tier every host has today (`:watch-tier :poll` in
    `fs/host-capabilities`); `hint` is accepted but cannot narrow
    anything, since with no event source there is nothing to trust that a
    *un*-hinted directory is unchanged.
  - `:hinted` — `poll!` rescans only the directories `hint` named and
    whose last hint is at least `:debounce-ms` old (a directory still
    being written to stays dirty and is picked up by a later `poll!`
    instead of being rescanned mid-churn). A `poll!` with nothing ready is
    free: it does no IO and returns an empty delta. Only drive a watcher
    in this mode from a real event source — a `:poll`-tier host in
    `:hinted` mode would simply never notice anything.

  `watcher` opts:

  - `:host` (required) — a `corevector.fs.host/Host`.
  - `:root` (required) — absolute path of the watched subtree.
  - `:snap` (optional) — the baseline to diff the first `poll!` against.
    Defaults to a scan of `root` taken right now, so the first `poll!`
    reports only what changed since the watcher was built; pass
    `(sorted-map)` instead to have the first `poll!` report the entire
    existing tree as `:entered`.
  - `:mode` — `:poll` (default) or `:hinted`, above.
  - `:debounce-ms` (default 0) — `:hinted` mode only.
  - `:same` (default `default-same`) — which entry keys make two entries
    at one path \"the same\"; see `diff`.
  - `:attrs?` / `:alg` / `:cache` — when `:attrs?` is true every scan runs
    `fs/with-attrs`, so entries carry `:hash` and `:same` may include it.
    Pass a shared `:cache` atom (as `fs/with-attrs` documents) so
    re-snapshotting the same unchanged tree every interval doesn't re-read
    every file's bytes every time — with polling this is the difference
    between a cheap watcher and one that hashes the whole subtree once a
    second."
  (:require [clojure.string :as str]
            [corevector.fs :as fs]
            [corevector.fs.host :as host]))

;; ---------------------------------------------------------------------
;; deltas (pure)

(def default-same
  "The entry keys `diff` compares by default: a path present on both sides
  is `:changed` when any of these differs. Deliberately *not* `:ino`,
  `:dev` or `:nlink` — an atomic in-place rewrite (tmp file + rename, what
  `fs/apply!` itself does for every `:write`) always lands a new inode at
  the same path, so including `:ino` would report a change for every write
  twice over, and hardlink-count churn at an untouched path is not a
  change to that path's content. `:target` covers symlink retargeting;
  `:hash` is available but off by default, since it is only present at all
  on `fs/with-attrs`'d snapshots (`:attrs? true`)."
  [:type :size :mtime-ms :mode :target])

(def empty-delta
  {:entered (sorted-map) :exited (sorted-map) :changed (sorted-map)})

(defn- projection [same e]
  (reduce (fn [m k] (assoc m k (get e k))) {} same))

(defn diff
  "`(old-snap, new-snap) -> {:entered {path entry} :exited {path entry}
  :changed {path {:from old-entry :to new-entry}}}`, all three sorted-maps
  — the delta contract every consumer of this namespace sees, and the only
  thing `poll!` computes. (`poll!` adds a fourth key, `:full?`, saying
  which rescan produced the delta; `diff` itself never does.)

  A path is `:changed` when it exists on both sides and the two entries
  differ on any key in `:same` (default `default-same`); missing keys
  compare equal to missing keys, so diffing two snapshots that were both
  taken without `fs/with-attrs` never reports a `:hash` change even with
  `:hash` in `:same`. A path whose `:type` changed (file replaced by a
  directory) is one `:changed` entry, not an `:exited` plus an
  `:entered` — the path is continuous even though nothing about its
  content is.

  Pure: no host, no IO, no watcher state. `(diff a b)` is a perfectly
  good standalone \"what happened between these two snapshots\"."
  ([old new] (diff old new nil))
  ([old new {:keys [same] :or {same default-same}}]
   (reduce (fn [acc p]
             (let [o (get old p), n (get new p)]
               (cond
                 (nil? o) (assoc-in acc [:entered p] n)
                 (nil? n) (assoc-in acc [:exited p] o)
                 (not= (projection same o) (projection same n))
                 (assoc-in acc [:changed p] {:from o :to n})
                 :else acc)))
           empty-delta
           ;; `reduce conj`, not `into`: 2-arity `into` goes through a
           ;; transient on clz and hands back an *unsorted* set (art/clz#327).
           (reduce conj (sorted-set) (concat (keys old) (keys new))))))

(defn delta-empty?
  "True when `delta` reports nothing at all — the common case for a poll
  over a quiet tree, and the check a loop driver uses to decide whether
  to call its consumer."
  [delta]
  (and (empty? (:entered delta)) (empty? (:exited delta)) (empty? (:changed delta))))

;; ---------------------------------------------------------------------
;; scanning

(defn- attrs-opts [{:keys [host alg cache]} root]
  (cond-> {:host host :root root}
    alg (assoc :alg alg)
    cache (assoc :cache cache)))

(defn- scan
  "Full snapshot of the watched root, hash-enriched when `:attrs?`."
  [{:keys [host root attrs?] :as opts}]
  (cond-> (fs/snapshot root {:host host})
    attrs? (fs/with-attrs (attrs-opts opts root))))

(defn- assoc-all
  "`(reduce assoc m kvs)` over `[k v]` pairs. Not `(into m kvs)`: on clz,
  `into` without a transducer drops a sorted-map's sortedness (verified
  2026-08-31 — `(keys (into (sorted-map) (seq some-sorted-map)))` comes
  back in insertion order there, while the transducer arity is fine), and
  every snapshot this namespace hands back has to stay a real sorted-map
  — charter decision 5 makes that the API, and `fs/subtree`'s `subseq`
  range algebra reads it back."
  [m kvs]
  (reduce (fn [acc [k v]] (assoc acc k v)) m kvs))

(defn- under? [dir p]
  (or (= p dir) (str/starts-with? p (str dir "/"))))

(defn- rekey
  "Re-root a sub-snapshot's keys (relative to `dir`) onto the watcher
  root's own key space."
  [sub dir]
  (into (sorted-map) (map (fn [[p e]] [(str dir "/" p) e])) sub))

(defn- scan-subtree
  "The watched root's key space, restricted to `dir` and everything under
  it, freshly scanned. `dir` is a root-relative path; `\"\"` means the
  whole root.

  A `dir` that no longer exists yields an empty map — which, spliced in,
  is exactly \"the whole subtree exited\", the correct delta. The same
  answer covers the race where `dir` is removed *between* this function's
  `lstat` and its walk (hence the `catch`): a watcher polling a tree
  someone else is actively editing must never throw, only report what it
  found."
  [{:keys [host attrs? root] :as opts} dir]
  (if (= dir "")
    (scan opts)
    (let [abs (str root "/" dir)
          e (host/lstat host abs)]
      (cond
        (nil? e) (sorted-map)

        (not= :dir (:type e))
        (sorted-map dir (cond-> e
                          (= :symlink (:type e)) (assoc :target (host/read-link host abs))))

        :else
        (try
          (let [sub (cond-> (fs/snapshot abs {:host host})
                      attrs? (fs/with-attrs (attrs-opts opts abs)))]
            (assoc (rekey sub dir) dir e))
          (catch Exception _ (sorted-map)))))))

(defn- splice
  "`snap` with `dir`'s whole subtree replaced by `sub`."
  [snap dir sub]
  (if (= dir "")
    sub
    (assoc-all (into (sorted-map) (remove (fn [[p _]] (under? dir p))) snap) sub)))

;; ---------------------------------------------------------------------
;; watcher state

(defn watcher
  "Build a watcher value over `(:root opts)`. See the namespace docstring
  for every option. Does one scan up front unless `:snap` is supplied
  (the only IO this function performs); everything after that happens in
  `poll!`."
  [opts]
  (let [{:keys [host root snap mode debounce-ms same]
         :or {mode :poll debounce-ms 0 same default-same}} opts]
    (when-not host (throw (ex-info "fs/watch: :host is required" {:opts opts})))
    (when-not root (throw (ex-info "fs/watch: :root is required" {:opts opts})))
    (when-not (#{:poll :hinted} mode)
      (throw (ex-info "fs/watch: :mode must be :poll or :hinted" {:mode mode})))
    {:opts (assoc opts :mode mode :debounce-ms debounce-ms :same same)
     :snap (if (some? snap) (assoc-all (sorted-map) snap) (scan opts))
     :dirty (if (= mode :hinted) #{} :all)
     :hinted {}
     :generation 0}))

(defn snap
  "The watcher's current view of the tree — the snapshot the next `poll!`
  will diff against."
  [state]
  (:snap state))

(defn hint
  "Record a native-tier event as a hint, returning the new watcher state.
  Never produces a delta and never touches the filesystem; see the
  namespace docstring on why events are only ever hints.

  `event`:

  - `{:kind :touched :path dir :at ms?}` — something happened under
    root-relative directory `dir` (`\"\"` = the root itself). Native tiers
    that report a *file* path should pass its parent directory: the
    rescan unit is a directory, matching every native API's own
    granularity. `:at` defaults to `(host/now-ms host)` and is what
    `:debounce-ms` measures against.
  - `{:kind :overflow}` — the event source dropped events. Discards every
    pending hint and forces the next `poll!` to do a full rescan, the
    charter's `:overflow ⇒ full rescan` rule.

  Hinting a watcher in `:poll` mode is accepted and harmless: that mode
  already rescans everything on every `poll!`."
  [state event]
  (case (:kind event)
    :overflow (assoc state :dirty :all :hinted {})
    :touched (let [{:keys [host]} (:opts state)
                   at (or (:at event) (host/now-ms host))
                   dir (:path event)]
               (cond-> (assoc-in state [:hinted dir] at)
                 (not= :all (:dirty state)) (update :dirty conj dir)))
    (throw (ex-info "fs/watch: unknown hint kind" {:event event}))))

(defn- ready-dirs
  "Hinted dirs quiet for at least `debounce-ms`. Nested hints are kept as
  they came: rescanning a parent and then its child is redundant but
  never wrong, and dropping the child would be wrong the moment the
  parent's own hint is still debouncing."
  [state now debounce-ms]
  (into (sorted-set)
        (filter #(>= (- now (get (:hinted state) % 0)) debounce-ms))
        (:dirty state)))

(defn poll!
  "`state -> [state' delta]`. The one function here that touches the
  filesystem: re-scan (fully, or just the ready hinted directories — see
  the namespace docstring's two modes), `diff` the result against the
  watcher's previous snapshot, and hand back both the advanced state and
  the delta.

  The returned delta additionally carries `:full?` — whether this poll
  re-scanned the whole root (always true in `:poll` mode, and in
  `:hinted` mode after an `:overflow`). Consumers that maintain their own
  derived state need it to tell \"nothing changed under the dirs I was
  told about\" from \"nothing changed anywhere\".

  In `:hinted` mode with nothing ready, this does no IO at all and
  returns `state` unchanged."
  [state]
  (let [{:keys [mode debounce-ms same host] :as opts} (:opts state)
        full? (or (= mode :poll) (= :all (:dirty state)))]
    (if full?
      (let [new-snap (scan opts)]
        [(assoc state
                :snap new-snap
                :dirty (if (= mode :poll) :all #{})
                :hinted {}
                :generation (inc (:generation state)))
         (assoc (diff (:snap state) new-snap {:same same}) :full? true)])
      (let [ready (ready-dirs state (host/now-ms host) debounce-ms)]
        (if (empty? ready)
          [state (assoc empty-delta :full? false)]
          (let [new-snap (reduce (fn [s d] (splice s d (scan-subtree opts d)))
                                 (:snap state)
                                 ready)]
            [(assoc state
                    :snap new-snap
                    :dirty (into #{} (remove ready) (:dirty state))
                    :hinted (apply dissoc (:hinted state) ready)
                    :generation (inc (:generation state)))
             (assoc (diff (:snap state) new-snap {:same same}) :full? false)]))))))
