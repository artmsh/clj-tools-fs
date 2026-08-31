(ns corevector.fs.watch.driver
  "`fs/live!`: the interval loop that drives `corevector.fs.watch`'s pull
  API (art/corevector-fs#7, charter decision 10).

  Plain `.clj`, not `.cljc`, and that is the whole reason this namespace
  exists separately: a loop needs a thread and a sleep, and clz has
  neither. `corevector.fs.host.digest` is fenced off from the portable
  core for exactly this shape of reason. Everything that decides *what a
  change is* lives in `corevector.fs.watch` and stays portable; this file
  only decides *when to look*, so a clz host loses the background loop
  (call `watch/poll!` from whatever scheduler it has) and loses nothing
  about the semantics.

  One daemon thread per `live!`, and the consumer function runs *on* that
  thread — so a slow consumer slows polling rather than queueing deltas
  behind it, which for a watcher is the right pressure: the next poll's
  diff simply spans a longer interval and coalesces. A consumer that must
  not block the loop should hand off to its own queue.

  Never mutate the watched tree from the consumer function synchronously
  unless you mean to see your own writes come back as the next delta —
  they will, and that is a feature (`fs/apply!` + re-snapshot convergence
  is exactly what the oracle property tests), not a loop."
  (:require [corevector.fs.watch :as watch]))

(defn live!
  "Start polling `(:root opts)` and call `(f delta)` for every non-empty
  delta. `opts` is `corevector.fs.watch/watcher`'s opts plus:

  - `:interval-ms` (default 1000) — sleep between polls. The floor on
    detection latency, and the only knob the polling tier has; a native
    tier would replace the sleep, not this API.
  - `:on-error` (optional) — `(fn [ex] ...)` called when a poll or the
    consumer throws. The loop keeps running afterwards. Without it the
    loop *stops* on the first throw and stashes the exception, readable
    via `error`: a watcher silently spinning on a tree it can no longer
    read is worse than one that visibly stopped.

  Returns an opaque handle for `stop!` / `snap` / `hint!` / `error`.
  The initial scan happens on the calling thread (so a bad `:root` throws
  here, not inside the loop); `f` never sees that scan — the first delta
  it receives is the first change *after* `live!` returned."
  [opts f]
  (let [{:keys [interval-ms on-error] :or {interval-ms 1000}} opts
        state (atom (watch/watcher opts))
        running (atom true)
        error (atom nil)
        ;; Hints arrive on other threads while the loop thread is inside a
        ;; poll, so they are queued here rather than `swap!`ed straight into
        ;; `state` — the loop's own post-poll `reset!` would clobber any hint
        ;; that landed mid-poll. Draining before each poll instead makes the
        ;; only cost of that race one extra interval of latency.
        pending (atom [])
        step! (fn []
                (let [events (first (swap-vals! pending (constantly [])))
                      hinted (reduce watch/hint @state events)
                      [state' delta] (watch/poll! hinted)]
                  (reset! state state')
                  (when-not (watch/delta-empty? delta) (f delta))))
        thread (Thread.
                ^Runnable
                (fn []
                  (while @running
                    (try
                      (step!)
                      (catch Throwable t
                        (if on-error
                          (on-error t)
                          (do (reset! error t) (reset! running false)))))
                    (when @running (Thread/sleep (long interval-ms))))))]
    (doto thread
      (.setDaemon true)
      (.setName (str "corevector.fs/live!-" (:root opts)))
      (.start))
    {::state state ::running running ::error error ::thread thread ::pending pending}))

(defn stop!
  "Stop the loop and join its thread (it finishes at most the poll already
  in flight). Idempotent. -> nil."
  [handle]
  (reset! (::running handle) false)
  (.join ^Thread (::thread handle))
  nil)

(defn running?
  "False once `stop!` has been called, or once an `:on-error`-less loop
  has stopped itself on a throw (see `error`)."
  [handle]
  @(::running handle))

(defn error
  "The exception that stopped this loop, or nil. Always nil when `live!`
  was given an `:on-error`, which keeps the loop running instead."
  [handle]
  @(::error handle))

(defn snap
  "The loop's current view of the tree — the snapshot the next poll will
  diff against. Reading it mid-flight is safe (the state is an immutable
  value in an atom) but is a *sample*: it may already be one poll stale
  by the time the caller looks at it."
  [handle]
  (watch/snap @(::state handle)))

(defn hint!
  "Feed a native-tier hint into the running loop (see
  `corevector.fs.watch/hint`). -> nil. Safe from any thread — the event is
  queued and applied by the loop thread just before its next poll, so a
  hint sent while a poll is in flight lands on the poll after it rather
  than being lost to that poll's state update."
  [handle event]
  (swap! (::pending handle) conj event)
  nil)
