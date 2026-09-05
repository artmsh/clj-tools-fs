(ns tools.fs.host.jvm-test
  "Real-disk integration tests for the JVM `Host` adapter. Plain `.clj`,
  loaded by both `clojure -M:test` and `bb test` (both are JVMs with
  `java.nio.file`) — but never by clz, which has its own adapter and its
  own `tools.fs.host.clz-test`. That fencing is why this lives outside the
  portable `.cljc` core and its test files."
  (:require [clojure.edn]
            [clojure.test :refer [deftest is testing]]
            [tools.fs :as fs]
            [tools.fs.hash :as hash]
            [tools.fs.host :as host]
            [tools.fs.host.digest :as digest]
            [tools.fs.host.jvm :as jvm]
            [tools.fs.journal :as journal]
            [tools.fs.oracle-gen :as og]
            [tools.fs.oracle-replay :as replay]
            [tools.fs.plan :as plan]))

(defn- tmp-dir! []
  (str (java.nio.file.Files/createTempDirectory
        "clj-tools-fs-test" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f) (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(defmacro with-tmp-tree [[sym] & body]
  `(let [~sym (tmp-dir!)]
     (try ~@body (finally (delete-tree! (java.io.File. ~sym))))))

(deftest snapshot-lstat-never-follows
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (java.nio.file.Files/createSymbolicLink
     (java.nio.file.Paths/get (str root "/link") (make-array String 0))
     (java.nio.file.Paths/get "a.txt" (make-array String 0))
     (make-array java.nio.file.attribute.FileAttribute 0))
    (let [snap (fs/snapshot root {:host (jvm/host)})]
      (is (= :file (:type (fs/get-entry snap "a.txt"))))
      (is (= :symlink (:type (fs/get-entry snap "link"))))
      (is (= "a.txt" (:target (fs/get-entry snap "link"))))
      (is (= 5 (:size (fs/get-entry snap "a.txt")))))))

(deftest snapshot-does-not-recurse-through-symlinked-dirs
  (with-tmp-tree [root]
    (.mkdir (java.io.File. root "real"))
    (spit (str root "/real/f.txt") "x")
    (java.nio.file.Files/createSymbolicLink
     (java.nio.file.Paths/get (str root "/alias") (make-array String 0))
     (java.nio.file.Paths/get "real" (make-array String 0))
     (make-array java.nio.file.attribute.FileAttribute 0))
    (let [snap (fs/snapshot root {:host (jvm/host)})]
      (is (contains? snap "real/f.txt"))
      (is (= :symlink (:type (fs/get-entry snap "alias"))))
      (is (not (contains? snap "alias/f.txt"))))))

(deftest apply-and-resnapshot-round-trip
  (with-tmp-tree [root]
    (let [h (jvm/host)
          opts {:host h}
          plan [(fs/mkdir "sub") (fs/write "sub/a.txt" "hello world")
                (fs/copy "sub/a.txt" "sub/b.txt") (fs/mv "sub" "sub2")]
          result (fs/apply! root plan opts)]
      (is (= :ok (:status result)))
      (let [snap (fs/snapshot root opts)]
        (is (= :dir (:type (fs/get-entry snap "sub2"))))
        (is (= 11 (:size (fs/get-entry snap "sub2/a.txt"))))
        (is (= 11 (:size (fs/get-entry snap "sub2/b.txt"))))))))

(deftest apply-external-copy-pulls-bytes-from-a-second-root
  ;; fs/reconcile (art/clj-tools-fs#6 slice 4) is the only producer of
  ;; :external? true :copy ops, but it's pure — nothing else in the suite
  ;; drives that branch of execute-op! through a real Host. Cover the two
  ;; live-only risks directly: the :from path must NOT be abs-prefixed
  ;; against dst's root (it's already absolute, pointing at src's root),
  ;; and live-clause-holds? must not stat :from at all (plan/copy's
  ;; :external? form omits the :non-dir precondition on purpose, since
  ;; checking it against dst's tree would be meaningless).
  (with-tmp-tree [src]
    (with-tmp-tree [dst]
      (let [h (jvm/host)
            opts {:host h}]
        (spit (str src "/a.txt") "hello world")
        (let [result (fs/apply! dst [(fs/copy (str src "/a.txt") "a.txt" {:external? true :size 11})] opts)]
          (is (= :ok (:status result)))
          (is (= "hello world" (slurp (str dst "/a.txt")))))))))

(deftest apply-external-copy-modify-pairing-rm-then-external-copy
  ;; the ordering-hazard fix's actual live dependency: copy-file! throws
  ;; if `to` already exists, so an rm-then-external-copy modify pairing at
  ;; the same path only converges if the rm truly executes first.
  (with-tmp-tree [src]
    (with-tmp-tree [dst]
      (let [h (jvm/host)
            opts {:host h}]
        (spit (str src "/a.txt") "new content")
        (spit (str dst "/a.txt") "old")
        (let [result (fs/apply! dst [(fs/rm "a.txt")
                                      (fs/copy (str src "/a.txt") "a.txt" {:external? true :size 11})]
                                 opts)]
          (is (= :ok (:status result)))
          (is (= "new content" (slurp (str dst "/a.txt")))))))))

(deftest apply-drift-aborts-at-the-offending-op
  (with-tmp-tree [root]
    (let [h (jvm/host)
          opts {:host h}]
      (spit (str root "/conflict.txt") "already here")
      (let [result (fs/apply! root [(fs/mkdir "sub") (fs/write "conflict.txt" "new")] opts)]
        (is (= :aborted (:status result)))
        (is (= 1 (count (:completed result))))
        (is (= :write (get-in result [:failure :op :op])))
        ;; the op before the drift did complete for real
        (is (some? (fs/get-entry (fs/snapshot root opts) "sub")))))))

(deftest apply-drift-aborts-cleanly-on-rmdir-of-vanished-dir
  ;; regression: live-clause-holds? used to call host/list-dir for every
  ;; :empty-dir clause unconditionally, including when the entry didn't
  ;; exist at all — list-dir on a missing path throws host-side instead
  ;; of failing the clause cleanly.
  (with-tmp-tree [root]
    (let [h (jvm/host)
          opts {:host h}]
      (let [result (fs/apply! root [(fs/rmdir "missing")] opts)]
        (is (= :aborted (:status result)))
        (is (= 0 (count (:completed result))))
        (is (= :rmdir (get-in result [:failure :op :op])))))))

(deftest apply-throws-before-any-io-when-durability-exceeds-host-max
  (with-tmp-tree [root]
    (let [h (reify tools.fs.host/Host
              (lstat [_ p] (tools.fs.host/lstat (jvm/host) p))
              (list-dir [_ p] (tools.fs.host/list-dir (jvm/host) p))
              (realpath [_ p] (tools.fs.host/realpath (jvm/host) p))
              (read-link [_ p] (tools.fs.host/read-link (jvm/host) p))
              (make-dir! [_ p] (tools.fs.host/make-dir! (jvm/host) p))
              (remove-dir! [_ p] (tools.fs.host/remove-dir! (jvm/host) p))
              (remove-file! [_ p] (tools.fs.host/remove-file! (jvm/host) p))
              (rename! [_ f t] (tools.fs.host/rename! (jvm/host) f t))
              (write-file! [_ p c d] (tools.fs.host/write-file! (jvm/host) p c d))
              (copy-file! [_ f t d] (tools.fs.host/copy-file! (jvm/host) f t d))
              (read-file [_ p] (tools.fs.host/read-file (jvm/host) p))
              (append-file! [_ p l d] (tools.fs.host/append-file! (jvm/host) p l d))
              (create-file! [_ p c] (tools.fs.host/create-file! (jvm/host) p c))
              (process-id [_] (tools.fs.host/process-id (jvm/host)))
              (now-ms [_] (tools.fs.host/now-ms (jvm/host)))
              (process-alive? [_ pid] (tools.fs.host/process-alive? (jvm/host) pid))
              (capabilities [_] {:durability-max :none :folding-tier :probe :watch-tier :poll :hash-algs #{}}))]
      (is (thrown? clojure.lang.ExceptionInfo
                   (fs/apply! root [(fs/write "a.txt" "x")] {:host h :durability :barrier})))
      (is (empty? (fs/entries (fs/snapshot root {:host h})))))))

(deftest apply-honors-barrier-durability
  ;; art/clj-tools-fs#4: this file is shared verbatim by `clojure -M:test`
  ;; and `bb test` — bb is a JVM and exposes the same java.nio.file /
  ;; FileChannel classes this adapter is built on, so there is no separate
  ;; bb host adapter to write. This test is the concrete verification that
  ;; :barrier (fsync-file! + fsync-dir!, tools.fs.host.jvm's
  ;; apply-durability!) actually runs clean under whichever runtime loads
  ;; this file, not just :fsync (already exercised implicitly — it's
  ;; apply!'s default — by every other test in this file).
  (with-tmp-tree [root]
    (let [h (jvm/host)
          opts {:host h :durability :barrier}]
      (is (= :barrier (:durability-max (fs/host-capabilities h))))
      (let [result (fs/apply! root [(fs/mkdir "sub") (fs/write "sub/a.txt" "durable")] opts)]
        (is (= :ok (:status result)))
        (is (= "durable" (slurp (str root "/sub/a.txt"))))))))

(deftest select-over-a-real-tree
  (with-tmp-tree [root]
    (.mkdir (java.io.File. root "photos"))
    (spit (str root "/photos/a.jpg") "12345")
    (spit (str root "/photos/b.txt") "x")
    (let [snap (fs/snapshot root {:host (jvm/host)})]
      (is (= ["photos/a.jpg"] (map first (fs/select snap [:glob "**/*.jpg"])))))))

;; ---------------------------------------------------------------------
;; wave 2 (art/clj-tools-fs#5): journal, recover!, lock

(defn- journal-path-for [root] (str root ".journal"))

(defn- delete-journal-files! [journal-path]
  (delete-tree! (java.io.File. ^String (journal/trash-dir journal-path)))
  (doseq [f [journal-path (journal/lock-path journal-path)]]
    (.delete (java.io.File. ^String f))))

(defmacro with-tmp-tree+journal [[root-sym journal-sym] & body]
  `(with-tmp-tree [~root-sym]
     (let [~journal-sym (journal-path-for ~root-sym)]
       (try ~@body (finally (delete-journal-files! ~journal-sym))))))

(deftest apply-with-journal-writes-full-record-set-and-releases-lock
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)
          result (fs/apply! root [(fs/mkdir "sub") (fs/write "sub/a.txt" "hi")]
                             {:host h :journal journal-path})]
      (is (= :ok (:status result)))
      (let [state (journal/journal-state h journal-path)]
        (is (true? (:done? state)))
        (is (= 2 (:completed-count state))))
      ;; the lock is released on a clean return — a subsequent apply! (or
      ;; recover!) against the same journal must not be refused
      (is (nil? (host/read-file h (journal/lock-path journal-path)))))))

(deftest apply-with-journal-refuses-concurrent-live-lock
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)]
      (journal/acquire-lock! h journal-path) ; simulate another writer already in flight
      (is (thrown-with-msg? Exception #"live writer"
                             (fs/apply! root [(fs/mkdir "sub")] {:host h :journal journal-path})))
      ;; refused before any IO: nothing got created
      (is (nil? (fs/get-entry (fs/snapshot root {:host h}) "sub"))))))

(deftest recover-nothing-to-recover-without-journal
  (with-tmp-tree+journal [root journal-path]
    (is (= {:status :nothing-to-recover} (fs/recover! root {:host (jvm/host) :journal journal-path})))))

(deftest recover-nothing-to-recover-reaps-a-stale-orphaned-lock
  ;; the narrow crash window between acquire-lock! and the first
  ;; write-begin! (see journal.cljc's reap-stale-lock! docstring): no
  ;; journal exists, but a lock does — recover! must still clean it up.
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)]
      (journal/acquire-lock! h journal-path 0) ; stale-ms 0: instantly stale
      (fs/recover! root {:host h :journal journal-path :lock-stale-ms 0})
      (is (nil? (host/read-file h (journal/lock-path journal-path)))))))

(deftest recover-already-complete-is-idempotent
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)]
      (fs/apply! root [(fs/mkdir "sub")] {:host h :journal journal-path})
      (is (= {:status :already-complete} (fs/recover! root {:host h :journal journal-path}))))))

;; --- trash-staged rm + rollback! (art/clj-tools-fs#5) ---

(deftest apply-with-journal-trash-stages-rm-instead-of-unlinking
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)
          result (fs/apply! root [(fs/write "a.txt" "hello") (fs/rm "a.txt")]
                             {:host h :journal journal-path})]
      (is (= :ok (:status result)))
      (is (nil? (fs/get-entry (fs/snapshot root {:host h}) "a.txt")))
      ;; op index 1 (the :rm, canonical order preserves its slot here) —
      ;; renamed, not unlinked, and byte-for-byte intact
      (is (= "hello" (host/read-file h (journal/trash-file-path journal-path 1)))))))

(deftest apply-without-journal-rm-is-a-plain-unlink
  (with-tmp-tree [root]
    (let [h (jvm/host)]
      (fs/apply! root [(fs/write "a.txt" "hello") (fs/rm "a.txt")] {:host h})
      (is (nil? (fs/get-entry (fs/snapshot root {:host h}) "a.txt"))))))

(deftest rollback-restores-rmd-file-bytes-via-rename
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)]
      ;; a.txt pre-exists *before* this journaled plan — unlike the
      ;; previous test's write-then-rm, rolling this plan back all the way
      ;; must actually restore it, not net out to "never existed"
      (host/write-file! h (str root "/a.txt") "hello" :fsync)
      (fs/apply! root [(fs/rm "a.txt")] {:host h :journal journal-path})
      (is (nil? (fs/get-entry (fs/snapshot root {:host h}) "a.txt")))
      (let [result (fs/rollback! root {:host h :journal journal-path})]
        (is (= :ok (:status result)))
        (is (= "hello" (host/read-file h (str root "/a.txt"))))
        ;; a successful rollback! reclaims the journal too — nothing left
        ;; to roll back to
        (is (nil? (journal/journal-state h journal-path)))
        (is (nil? (host/lstat h (journal/trash-dir journal-path))))))))

(deftest rollback-undoes-full-plan-in-reverse-canonical-order
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)]
      (fs/apply! root [(fs/mkdir "d")
                        (fs/write "d/a.txt" "hi")
                        (fs/copy "d/a.txt" "d/b.txt")
                        (fs/mv "d/b.txt" "d/c.txt")
                        (fs/rm "d/a.txt")]
                       {:host h :journal journal-path})
      (is (= #{"d" "d/c.txt"} (set (keys (fs/snapshot root {:host h})))))
      (let [result (fs/rollback! root {:host h :journal journal-path})]
        (is (= :ok (:status result)))
        (is (= {} (fs/snapshot root {:host h})))))))

(deftest rollback-restores-rmd-file-alongside-other-undone-ops
  ;; unlike rollback-undoes-full-plan-in-reverse-canonical-order above,
  ;; where the :rm'd file's own :write is also in-plan and rolled back
  ;; (so the trash-restore is invisible to a snapshot-equality check —
  ;; it'd pass even if the :rm undo branch were a no-op), this plan
  ;; :rm's a file that predates the plan entirely: only an actual
  ;; rename-from-trash can bring it back, alongside other undone ops.
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)]
      (host/write-file! h (str root "/keep.txt") "precious" :fsync)
      (fs/apply! root [(fs/mkdir "d") (fs/rm "keep.txt") (fs/write "d/x.txt" "hi")]
                 {:host h :journal journal-path})
      (is (= #{"d" "d/x.txt"} (set (keys (fs/snapshot root {:host h})))))
      (let [result (fs/rollback! root {:host h :journal journal-path})]
        (is (= :ok (:status result)))
        (is (= #{"keep.txt"} (set (keys (fs/snapshot root {:host h})))))
        (is (= "precious" (host/read-file h (str root "/keep.txt"))))))))

(deftest rollback-nothing-to-rollback-without-journal
  (with-tmp-tree+journal [root journal-path]
    (is (= {:status :nothing-to-rollback} (fs/rollback! root {:host (jvm/host) :journal journal-path})))))

(deftest apply-reusing-completed-journal-path-truncates-prior-trash-and-history
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)
          old-trash (journal/trash-file-path journal-path 1)]
      (fs/apply! root [(fs/write "a.txt" "hello") (fs/rm "a.txt")] {:host h :journal journal-path})
      (is (= "hello" (host/read-file h old-trash)))
      ;; reusing the same journal path for a fresh plan truncates the
      ;; prior (completed) run first: its trash is really unlinked,
      ;; consuming rollback! history for it
      (fs/apply! root [(fs/mkdir "d")] {:host h :journal journal-path})
      (is (nil? (host/read-file h old-trash)))
      (is (some? (fs/get-entry (fs/snapshot root {:host h}) "d"))))))

(defn- materialize! [h root snap file-content]
  (doseq [[path entry] snap]
    (case (:type entry)
      :dir (host/make-dir! h (str root "/" path))
      :file (host/write-file! h (str root "/" path) (get file-content path) :fsync))))

(defn- crashing-host
  "Wraps real host `h`: the `(inc crash-at)`-th call to any of the nine
  mutating primitives `apply!`'s `execute-op!` (and, for trash-staged
  `rm`, `journal/ensure-trash-dir!`) dispatches to throws instead of
  forwarding — simulating the process dying *before* that syscall runs.
  `crash-at nil` never crashes — used to probe the real call count first
  (trash-staged `rm` may cost 1 or 2 real syscalls depending on whether
  its journal's trash dir already exists, so the number of these calls a
  plan makes isn't always `(count ordered)`; see the total-calls probe
  below). Journal/lock bookkeeping (append-file!/create-file!/etc.) is
  never intercepted: only the mutating-syscall boundary is where a real
  kill -9 would land. -> `[host calls-atom]`."
  [h crash-at]
  (let [calls (atom 0)
        maybe-crash! (fn []
                        (when (= (swap! calls inc) (some-> crash-at inc))
                          (throw (ex-info "simulated crash" {:crash-at crash-at}))))]
    [(reify host/Host
       (lstat [_ p] (host/lstat h p))
       (list-dir [_ p] (host/list-dir h p))
       (realpath [_ p] (host/realpath h p))
       (read-link [_ p] (host/read-link h p))
       (make-dir! [_ p] (maybe-crash!) (host/make-dir! h p))
       (remove-dir! [_ p] (maybe-crash!) (host/remove-dir! h p))
       (remove-file! [_ p] (maybe-crash!) (host/remove-file! h p))
       (rename! [_ f t] (maybe-crash!) (host/rename! h f t))
       (write-file! [_ p c d] (maybe-crash!) (host/write-file! h p c d))
       (copy-file! [_ f t d] (maybe-crash!) (host/copy-file! h f t d))
       (chmod! [_ p m] (maybe-crash!) (host/chmod! h p m))
       (set-mtime! [_ p t] (maybe-crash!) (host/set-mtime! h p t))
       (make-symlink! [_ p t] (maybe-crash!) (host/make-symlink! h p t))
       (read-file [_ p] (host/read-file h p))
       (append-file! [_ p l d] (host/append-file! h p l d))
       (create-file! [_ p c] (host/create-file! h p c))
       (process-id [_] (host/process-id h))
       (now-ms [_] (host/now-ms h))
       (process-alive? [_ p] (host/process-alive? h p))
       (capabilities [_] (host/capabilities h)))
     calls]))

(deftest recover-converges-after-crash-at-every-op-boundary
  ;; art/clj-tools-fs#5 exit criterion: crash-injection, every op
  ;; boundary, generative. Generated (not hand-written) plans via the same
  ;; portable PRNG oracle-gen the JVM oracle-runner and clz/bb replay-test
  ;; both trust; for each seed, kill mid-plan at every real mutating
  ;; syscall boundary — not just once per logical op, since a plan's own
  ;; first trash-staged `:rm` costs an extra `ensure-trash-dir!` call the
  ;; very first time (probed for real below, never assumed as `(count
  ;; ordered)`) — and check `recover!` converges to exactly what an
  ;; uninterrupted `apply!` + re-snapshot would (`simulate`'s equivalence,
  ;; projected the same way the oracle does). No test.check here — plain
  ;; seed iteration — so this runs under `bb test` too, per the issue's
  ;; exit criterion.
  (doseq [seed (range 300 320)]
    (let [{:keys [snapshot plan file-content]} (og/gen-case seed)
          ;; Probe the real mutating-syscall count for *this* plan, rather
          ;; than assuming `(count ordered)`: trash-staged `rm` costs an
          ;; extra `ensure-trash-dir!` call the first time a plan's trash
          ;; dir doesn't exist yet. `(dec ...)` drops the one call this
          ;; total always includes beyond the op loop itself — the
          ;; successful run's own `release-lock!` — so the range below
          ;; stays scoped to "mid-plan" boundaries, never the post-`:end`
          ;; cleanup step (crashing there is real but already covered by
          ;; `recover-nothing-to-recover-reaps-a-stale-orphaned-lock`, not
          ;; this test's concern).
          total-calls (with-tmp-tree+journal [probe-root probe-journal]
                        (let [real (jvm/host)
                              [ch calls] (crashing-host real nil)]
                          (materialize! real probe-root snapshot file-content)
                          (let [probe (fs/apply! probe-root plan {:host ch :journal probe-journal})]
                            (is (= :ok (:status probe)) (str "seed " seed " probe run")))
                          @calls))]
      (doseq [crash-at (range (dec total-calls))]
        (with-tmp-tree+journal [root journal-path]
          (let [real (jvm/host)
                [ch _] (crashing-host real crash-at)]
            (materialize! real root snapshot file-content)
            (is (thrown? Exception
                         (fs/apply! root plan {:host ch :journal journal-path}))
                (str "seed " seed " crash-at " crash-at))
            ;; recovery runs as a fresh process would: a plain, non-crashing
            ;; host. :lock-stale-ms 0 stands in for process-alive?'s pid
            ;; check, which an in-process crash simulation can't exercise
            ;; honestly (the "crashed" and "recovering" calls share this
            ;; JVM's real pid) — a real crash+restart gets a different pid
            ;; for free; lock staleness by pid is covered directly in
            ;; tools.fs.journal-test instead.
            (let [result (fs/recover! root {:host real :journal journal-path :lock-stale-ms 0})]
              (is (= :ok (:status result)) (str "seed " seed " crash-at " crash-at " -> " result))
              (is (= (og/project (plan/simulate snapshot plan))
                     (og/project (fs/snapshot root {:host real})))
                  (str "seed " seed " crash-at " crash-at)))))))))

(deftest recover-steals-lock-of-genuinely-dead-pid-via-default-stale-ms
  ;; The crash-injection suite above always uses :lock-stale-ms 0, so it
  ;; never exercises the default stale-ms path, where process-alive? is
  ;; the *only* thing standing between a dead writer's lock and recovery
  ;; proceeding. journal-test covers that logic against a fake host;
  ;; this covers JvmHost's real ProcessHandle-based process-alive? against
  ;; an actually-exited process, with a fresh lock timestamp (so the age
  ;; clause of lock-stale? can't be what lets this pass).
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)
          dead-proc (.start (ProcessBuilder. ^"[Ljava.lang.String;" (into-array String ["/bin/sh" "-c" "exit 0"])))
          dead-pid (str (.pid dead-proc))]
      (.waitFor dead-proc)
      (is (false? (host/process-alive? h dead-pid)))
      (host/create-file! h (journal/lock-path journal-path)
                          (pr-str {:pid dead-pid :ts (host/now-ms h)}))
      (let [result (fs/recover! root {:host h :journal journal-path})] ; default stale-ms
        (is (= {:status :nothing-to-recover} result))
        (is (nil? (host/read-file h (journal/lock-path journal-path))))))))

(deftest rollback-undoes-only-completed-prefix-when-mid-flight
  (with-tmp-tree+journal [root journal-path]
    (let [real (jvm/host)
          [ch _] (crashing-host real 1)] ; op0 (mkdir) durably runs, op1 (write) never starts
      (is (thrown? Exception
                   (fs/apply! root [(fs/mkdir "d") (fs/write "d/a.txt" "hi")]
                              {:host ch :journal journal-path})))
      ;; same-pid limitation as the crash-injection suite above: the
      ;; "crashed" apply! still holds the lock under this JVM's own real
      ;; pid, so rollback! (a fresh process in reality) needs the age
      ;; shortcut to take it over.
      (let [result (fs/rollback! root {:host real :journal journal-path :lock-stale-ms 0})]
        (is (= :ok (:status result)))
        (is (= [(fs/mkdir "d")] (:undone result)))
        (is (= {} (fs/snapshot root {:host real})))))))

(deftest rollback-resumes-after-a-crash-mid-rollback
  ;; undo-op! has no per-step journal record the way run-remaining! has
  ;; :done, so it must be idempotent instead: a rollback! interrupted
  ;; partway through its undo loop needs a retry to converge rather than
  ;; re-throwing forever against state the first attempt already cleared.
  (with-tmp-tree+journal [root journal-path]
    (let [real (jvm/host)]
      (fs/apply! root [(fs/mkdir "d") (fs/write "d/a.txt" "hi")] {:host real :journal journal-path})
      (let [[ch _] (crashing-host real 1)] ; undo of :write (op1) succeeds, undo of :mkdir (op0) crashes
        (is (thrown? Exception (fs/rollback! root {:host ch :journal journal-path}))))
      ;; d/a.txt is already gone from the interrupted attempt; d itself
      ;; is still there. Same-pid limitation as elsewhere in this file.
      (let [result (fs/rollback! root {:host real :journal journal-path :lock-stale-ms 0})]
        (is (= :ok (:status result)))
        (is (= {} (fs/snapshot root {:host real})))))))

(deftest apply-reusing-incomplete-journal-path-refuses
  (with-tmp-tree+journal [root journal-path]
    (let [real (jvm/host)
          [ch _] (crashing-host real 0)] ; op0 never starts: :begin written, no :done, no :end
      (is (thrown? Exception (fs/apply! root [(fs/mkdir "d")] {:host ch :journal journal-path})))
      (is (thrown-with-msg? Exception #"incomplete prior run"
                             (fs/apply! root [(fs/mkdir "e")] {:host real :journal journal-path :lock-stale-ms 0})))
      ;; refused before touching the journal or the tree: the original
      ;; incomplete run is untouched and still recover!-able
      (is (nil? (fs/get-entry (fs/snapshot root {:host real}) "e")))
      (let [result (fs/recover! root {:host real :journal journal-path})]
        (is (= :ok (:status result)))
        (is (some? (fs/get-entry (fs/snapshot root {:host real}) "d")))))))

;; --- metadata ops: chmod, utimes, symlink (art/clj-tools-fs#5) ---
;;
;; Not oracle-covered: og/project (tools.fs.oracle-gen) deliberately
;; drops :mode/:mtime-ms from its comparison view (real directory/file
;; metadata is host/timing-dependent, per plan.cljc's apply-op-to-snapshot
;; docstring), and the generator itself doesn't emit these ops yet — a
;; separate change, not this slice. So these ops get direct lstat-level
;; assertions here instead of riding recover-converges-after-crash-at-
;; every-op-boundary's generative suite.

(deftest apply-chmod-and-utimes-change-live-attrs
  (with-tmp-tree [root]
    (let [h (jvm/host)]
      (fs/apply! root [(fs/write "a.txt" "hi")] {:host h})
      (fs/apply! root [(fs/chmod "a.txt" 0600) (fs/utimes "a.txt" 12345000)] {:host h})
      (let [entry (fs/get-entry (fs/snapshot root {:host h}) "a.txt")]
        (is (= 0600 (bit-and (:mode entry) 07777)))
        (is (= 12345000 (:mtime-ms entry)))))))

(deftest apply-symlink-creates-with-verbatim-target-dangling-ok
  (with-tmp-tree [root]
    (let [h (jvm/host)
          result (fs/apply! root [(fs/symlink "link" "nowhere/target")] {:host h})]
      (is (= :ok (:status result)))
      (let [entry (fs/get-entry (fs/snapshot root {:host h}) "link")]
        (is (= :symlink (:type entry)))
        (is (= "nowhere/target" (:target entry)))))))

(deftest apply-utimes-never-follows-a-symlink
  (with-tmp-tree [root]
    (let [h (jvm/host)]
      (fs/apply! root [(fs/write "real.txt" "hi") (fs/symlink "link" "real.txt")] {:host h})
      (let [real-mtime-before (:mtime-ms (fs/get-entry (fs/snapshot root {:host h}) "real.txt"))]
        (fs/apply! root [(fs/utimes "link" 999000)] {:host h})
        (is (= 999000 (:mtime-ms (fs/get-entry (fs/snapshot root {:host h}) "link"))))
        (is (= real-mtime-before (:mtime-ms (fs/get-entry (fs/snapshot root {:host h}) "real.txt"))))))))

(deftest apply-chmod-follows-a-symlink-to-its-target
  ;; documented platform ceiling, not a bug: see host.cljc's chmod! docstring
  (with-tmp-tree [root]
    (let [h (jvm/host)]
      (fs/apply! root [(fs/write "real.txt" "hi") (fs/symlink "link" "real.txt")] {:host h})
      (fs/apply! root [(fs/chmod "link" 0640)] {:host h})
      (is (= 0640 (bit-and (:mode (fs/get-entry (fs/snapshot root {:host h}) "real.txt")) 07777))))))

(deftest rollback-undoes-chmod-and-utimes-restoring-prior-values
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)]
      (fs/apply! root [(fs/write "a.txt" "hi")] {:host h})
      (host/chmod! h (str root "/a.txt") 0644)
      (let [prior-mtime (:mtime-ms (host/lstat h (str root "/a.txt")))]
        (fs/apply! root [(fs/chmod "a.txt" 0600) (fs/utimes "a.txt" (+ prior-mtime 60000))]
                   {:host h :journal journal-path})
        (let [result (fs/rollback! root {:host h :journal journal-path})]
          (is (= :ok (:status result)))
          (let [entry (fs/get-entry (fs/snapshot root {:host h}) "a.txt")]
            (is (= 0644 (bit-and (:mode entry) 07777)))
            (is (= prior-mtime (:mtime-ms entry)))))))))

(deftest rollback-undoes-symlink-by-removing-it
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)]
      (fs/apply! root [(fs/symlink "link" "target")] {:host h :journal journal-path})
      (is (some? (fs/get-entry (fs/snapshot root {:host h}) "link")))
      (let [result (fs/rollback! root {:host h :journal journal-path})]
        (is (= :ok (:status result)))
        (is (nil? (fs/get-entry (fs/snapshot root {:host h}) "link")))))))

(deftest recover-converges-after-crash-at-every-metadata-op-boundary
  (doseq [crash-at (range 3)]
    (with-tmp-tree+journal [root journal-path]
      (let [real (jvm/host)]
        (fs/apply! root [(fs/write "a.txt" "hi")] {:host real})
        (host/chmod! real (str root "/a.txt") 0644)
        (let [prior-mode (bit-and (:mode (host/lstat real (str root "/a.txt"))) 07777)
              prior-mtime (:mtime-ms (host/lstat real (str root "/a.txt")))
              [ch _] (crashing-host real crash-at)
              plan [(fs/chmod "a.txt" 0600) (fs/utimes "a.txt" 5000) (fs/symlink "link" "a.txt")]]
          (is (thrown? Exception (fs/apply! root plan {:host ch :journal journal-path}))
              (str "crash-at " crash-at))
          (let [result (fs/recover! root {:host real :journal journal-path :lock-stale-ms 0})]
            (is (= :ok (:status result)) (str "crash-at " crash-at " -> " result))
            (let [entry (fs/get-entry (fs/snapshot root {:host real}) "a.txt")
                  link (fs/get-entry (fs/snapshot root {:host real}) "link")]
              (is (= 0600 (bit-and (:mode entry) 07777)) (str "crash-at " crash-at))
              (is (= 5000 (:mtime-ms entry)) (str "crash-at " crash-at))
              (is (= :symlink (:type link)) (str "crash-at " crash-at))
              ;; rollback! after a recover!'d run must invert the ops
              ;; wherever they actually completed (some pre-crash under
              ;; `ch`, the rest post-crash under `recover!`) back to their
              ;; true pre-plan state — proves `:prior` survives both paths.
              (let [rb (fs/rollback! root {:host real :journal journal-path})]
                (is (= :ok (:status rb)) (str "crash-at " crash-at " rollback -> " rb))
                (let [entry' (fs/get-entry (fs/snapshot root {:host real}) "a.txt")
                      link' (fs/get-entry (fs/snapshot root {:host real}) "link")]
                  (is (= prior-mode (bit-and (:mode entry') 07777)) (str "crash-at " crash-at))
                  (is (= prior-mtime (:mtime-ms entry')) (str "crash-at " crash-at))
                  (is (nil? link') (str "crash-at " crash-at)))))))))))

(deftest rollback-undoes-chmod-when-a-later-op-rmd-the-file-first
  ;; undo runs in reverse: the :rm undo (restore from trash) must run
  ;; before the :chmod undo touches the path, or the chmod undo would
  ;; see an absent file and skip, leaving the restored file with the
  ;; wrong (post-plan) mode instead of its true prior mode.
  (with-tmp-tree+journal [root journal-path]
    (let [h (jvm/host)]
      (fs/apply! root [(fs/write "a.txt" "hi")] {:host h})
      (host/chmod! h (str root "/a.txt") 0644)
      (fs/apply! root [(fs/chmod "a.txt" 0600) (fs/rm "a.txt")] {:host h :journal journal-path})
      (is (nil? (fs/get-entry (fs/snapshot root {:host h}) "a.txt")))
      (let [result (fs/rollback! root {:host h :journal journal-path})]
        (is (= :ok (:status result)))
        (let [entry (fs/get-entry (fs/snapshot root {:host h}) "a.txt")]
          (is (some? entry))
          (is (= 0644 (bit-and (:mode entry) 07777))))))))

;; ---------------------------------------------------------------------
;; with-attrs (art/clj-tools-fs#5, part 2/3 of hash attrs)

(deftest with-attrs-hashes-files-only-matching-independently-computed-digests
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (.mkdir (java.io.File. root "d"))
    (let [h (jvm/host)
          snap (fs/snapshot root {:host h})
          enriched (fs/with-attrs snap {:host h :root root})]
      (is (= (hash/tag :blake3 (digest/blake3-hex (.getBytes "hello" "UTF-8")))
             (:hash (fs/get-entry enriched "a.txt"))))
      (is (not (contains? (fs/get-entry enriched "d") :hash))
          "dirs are never hashed"))))

(deftest with-attrs-sha-256-selectable
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [h (jvm/host)
          snap (fs/snapshot root {:host h})
          enriched (fs/with-attrs snap {:host h :root root :alg :sha-256})]
      (is (= (hash/tag :sha-256 (digest/sha256-hex (.getBytes "hello" "UTF-8")))
             (:hash (fs/get-entry enriched "a.txt")))))))

(deftest with-attrs-hashes-every-file-across-many
  ;; exercises the parallel-futures path (>1 file) end to end, not just
  ;; that it doesn't throw — every file's hash must still be correct.
  (with-tmp-tree [root]
    (doseq [i (range 12)] (spit (str root "/f" i ".txt") (str "content-" i)))
    (let [h (jvm/host)
          snap (fs/snapshot root {:host h})
          enriched (fs/with-attrs snap {:host h :root root})]
      (doseq [i (range 12)]
        (is (= (hash/tag :blake3 (digest/blake3-hex (.getBytes (str "content-" i) "UTF-8")))
               (:hash (fs/get-entry enriched (str "f" i ".txt"))))
            (str "file " i))))))

(deftest with-attrs-cache-hits-skip-rehashing-even-after-content-changes-under-a-stale-mtime
  ;; the memoization contract (decision 7) is keyed on (dev inode size
  ;; mtime), not content — this proves the cache is actually consulted
  ;; (not just harmlessly present) by forcing a real staleness: overwrite
  ;; the file's bytes in place (same size, same dev/inode) then stamp the
  ;; mtime back to its original value (any real write bumps mtime on its
  ;; own — filesystem timestamp granularity can't be relied on to leave
  ;; it alone, so pin it explicitly rather than hope), then confirm the
  ;; second with-attrs call, sharing the same cache atom, returns the
  ;; *first* call's (now-stale) hash rather than rehashing.
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "AAAAA")
    (let [h (jvm/host)
          cache (atom {})
          snap1 (fs/snapshot root {:host h})
          enriched1 (fs/with-attrs snap1 {:host h :root root :cache cache})
          original-hash (:hash (fs/get-entry enriched1 "a.txt"))
          original-mtime (:mtime-ms (fs/get-entry snap1 "a.txt"))]
      (is (= 1 (count @cache)))
      (with-open [raf (java.io.RandomAccessFile. (str root "/a.txt") "rw")]
        (.write raf (.getBytes "BBBBB" "UTF-8")))
      (host/set-mtime! h (str root "/a.txt") original-mtime)
      (let [snap2 (fs/snapshot root {:host h})]
        (is (= original-mtime (:mtime-ms (fs/get-entry snap2 "a.txt")))
            "test precondition: mtime must be pinned back, or this isn't testing the cache")
        (let [enriched2 (fs/with-attrs snap2 {:host h :root root :cache cache})]
          (is (= original-hash (:hash (fs/get-entry enriched2 "a.txt")))
              "cache hit returned the stale hash rather than rehashing BBBBB")
          (is (= 1 (count @cache)) "no new cache entry for the same memo key"))))))

(deftest with-attrs-shared-cache-keeps-algs-separate
  ;; a cache atom shared across two with-attrs calls that differ only in
  ;; :alg must never let a :sha-256 request read back a cached :blake3
  ;; tag (or vice versa) for the same (dev,inode,size,mtime) — alg has to
  ;; be part of the memo key, not just the file identity.
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [h (jvm/host)
          cache (atom {})
          snap (fs/snapshot root {:host h})
          blake3 (fs/with-attrs snap {:host h :root root :cache cache})
          sha256 (fs/with-attrs snap {:host h :root root :cache cache :alg :sha-256})]
      (is (= :blake3 (:alg (hash/parse-tag (:hash (fs/get-entry blake3 "a.txt"))))))
      (is (= :sha-256 (:alg (hash/parse-tag (:hash (fs/get-entry sha256 "a.txt"))))))
      (is (= 2 (count @cache)) "one cache entry per alg, not one shared/clobbered entry"))))

(deftest with-attrs-rejects-unsupported-alg
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [h (jvm/host)
          snap (fs/snapshot root {:host h})]
      (is (thrown? clojure.lang.ExceptionInfo
                   (fs/with-attrs snap {:host h :root root :alg :md5}))))))

;; ---------------------------------------------------------------------
;; merkle-hash (art/clj-tools-fs#6, slice 3)

(defn- enriched-snap+hash [root h]
  (fs/merkle-hash (fs/with-attrs (fs/snapshot root {:host h}) {:host h :root root}) {:host h}))

(deftest merkle-hash-merges-hash-onto-every-dir-only
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (.mkdir (java.io.File. root "d"))
    (spit (str root "/d/b.txt") "world")
    (let [h (jvm/host)
          {:keys [snap hash]} (enriched-snap+hash root h)]
      (is (some? hash))
      (is (some? (:hash (fs/get-entry snap "d"))))
      ;; file entries keep with-attrs's own :hash untouched, not overwritten
      (is (= (hash/tag :blake3 (digest/blake3-hex (.getBytes "hello" "UTF-8")))
             (:hash (fs/get-entry snap "a.txt")))))))

(deftest merkle-hash-is-deterministic-across-independent-snapshots
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (.mkdir (java.io.File. root "d"))
    (spit (str root "/d/b.txt") "world")
    (let [h (jvm/host)]
      (is (= (:hash (enriched-snap+hash root h)) (:hash (enriched-snap+hash root h)))))))

(deftest merkle-hash-changes-at-every-ancestor-when-a-leaf-changes
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (.mkdir (java.io.File. root "d"))
    (spit (str root "/d/b.txt") "world")
    (let [h (jvm/host)
          before (enriched-snap+hash root h)]
      (spit (str root "/d/b.txt") "world!")
      (let [after (enriched-snap+hash root h)]
        (is (not= (:hash before) (:hash after)) "root hash")
        (is (not= (:hash (fs/get-entry (:snap before) "d")) (:hash (fs/get-entry (:snap after) "d")))
            "d's own hash")))))

(deftest merkle-hash-unaffected-sibling-subtree-stays-the-same
  (with-tmp-tree [root]
    (.mkdir (java.io.File. root "d1"))
    (spit (str root "/d1/x.txt") "x")
    (.mkdir (java.io.File. root "d2"))
    (spit (str root "/d2/y.txt") "y")
    (let [h (jvm/host)
          before (enriched-snap+hash root h)]
      (spit (str root "/d1/x.txt") "x!")
      (let [after (enriched-snap+hash root h)]
        (is (not= (:hash (fs/get-entry (:snap before) "d1")) (:hash (fs/get-entry (:snap after) "d1"))))
        (is (= (:hash (fs/get-entry (:snap before) "d2")) (:hash (fs/get-entry (:snap after) "d2")))
            "d2's subtree never changed — its hash must not move just because a sibling did")))))

(deftest merkle-hash-rename-alone-changes-the-hash-not-just-content
  ;; same bytes, different name at the same position — a rename is a
  ;; structural change the aggregate must catch, not just a content diff.
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [h (jvm/host)
          before (enriched-snap+hash root h)]
      (host/rename! h (str root "/a.txt") (str root "/b.txt"))
      (let [after (enriched-snap+hash root h)]
        (is (not= (:hash before) (:hash after)))))))

(deftest merkle-hash-symlink-uses-target-as-content-no-digest-needed
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [h (jvm/host)]
      (host/make-symlink! h (str root "/link") "a.txt")
      (let [with-link (enriched-snap+hash root h)]
        (host/remove-file! h (str root "/link"))
        (host/make-symlink! h (str root "/link") "elsewhere")
        (let [retargeted (enriched-snap+hash root h)]
          (is (not= (:hash with-link) (:hash retargeted))
              "retargeting a symlink (no bytes involved at all) must still move the aggregate"))))))

(deftest merkle-hash-empty-dir-is-stable
  (with-tmp-tree [root]
    (.mkdir (java.io.File. root "empty"))
    (let [h (jvm/host)]
      (is (= (:hash (fs/get-entry (:snap (enriched-snap+hash root h)) "empty"))
             (:hash (fs/get-entry (:snap (enriched-snap+hash root h)) "empty")))))))

(deftest merkle-hash-throws-when-a-file-lacks-hash-attrs
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [h (jvm/host)
          snap (fs/snapshot root {:host h})] ; no with-attrs — no :hash on a.txt
      (is (thrown? clojure.lang.ExceptionInfo (fs/merkle-hash snap {:host h}))))))

;; ---------------------------------------------------------------------
;; rm :verify :bytes (art/clj-tools-fs#5, slice 3/3 of hash attrs)

(deftest apply-rm-verify-bytes-succeeds-when-content-still-matches
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [h (jvm/host)
          snap (fs/snapshot root {:host h})
          enriched (fs/with-attrs snap {:host h :root root})
          expected-hash (:hash (fs/get-entry enriched "a.txt"))
          result (fs/apply! root [(plan/rm "a.txt" {:verify :bytes :hash expected-hash})] {:host h})]
      (is (= :ok (:status result)))
      (is (nil? (fs/get-entry (fs/snapshot root {:host h}) "a.txt"))))))

(deftest apply-rm-verify-bytes-aborts-when-content-changed-since-the-hash-was-taken
  ;; the actual TOCTOU scenario :verify :bytes exists for: a dedupe scan
  ;; decided a.txt was safe to remove based on its hash, but the file's
  ;; real bytes changed underneath that decision before the rm ran. Same
  ;; length ("hello" -> "world") deliberately, same discipline as
  ;; with-attrs's own cache-staleness test: proves the abort is driven by
  ;; the hash clause actually being checked, not by some incidental
  ;; size-sensitive path.
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [h (jvm/host)
          snap (fs/snapshot root {:host h})
          enriched (fs/with-attrs snap {:host h :root root})
          stale-hash (:hash (fs/get-entry enriched "a.txt"))]
      (spit (str root "/a.txt") "world") ; same size, different content — drift after the hash was taken
      (let [result (fs/apply! root [(plan/rm "a.txt" {:verify :bytes :hash stale-hash})] {:host h})]
        (is (= :aborted (:status result)))
        (is (= :hash (get-in result [:failure :clause :kind])))
        ;; never deleted — the whole point
        (is (some? (fs/get-entry (fs/snapshot root {:host h}) "a.txt")))))))

(deftest apply-rm-verify-bytes-rejects-malformed-hash-tag
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [h (jvm/host)]
      (is (thrown? clojure.lang.ExceptionInfo
                   (fs/apply! root [(plan/rm "a.txt" {:verify :bytes :hash "not-a-tagged-hash"})]
                              {:host h}))))))

(deftest apply-rm-without-verify-does-not-hash-at-all
  ;; plain rm (no :verify) never reads file content — only the existing
  ;; :non-dir stat clause applies, exactly as wave 1.
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [h (jvm/host)
          result (fs/apply! root [(plan/rm "a.txt")] {:host h})]
      (is (= :ok (:status result))))))

;; ---------------------------------------------------------------------
;; :case :auto — the real-volume side of the probe (art/clj-tools-fs#29).
;; The tier itself is a property of whatever volume the temp dir lands on
;; (an APFS root is typically folding, a case-sensitive APFS volume or any
;; Linux ext4/tmpfs is not), so these assert the invariants that hold on
;; every volume rather than a tier this test cannot know. The tier decision
;; table is pinned against a fake Host in `tools.fs.folding-test`.

(deftest probe-answers-a-real-volume-without-touching-it
  (with-tmp-tree [root]
    (spit (str root "/Readme.md") "hello")
    (spit (str root "/notes.txt") "x")
    (let [h (jvm/host)
          before (fs/snapshot root {:host h})
          {:keys [tier evidence dir]} (fs/probe-folding h root)]
      (is (contains? #{:sensitive :ascii :unicode} tier)
          "a directory with cased names is always answerable")
      (is (= root dir))
      (is (contains? #{:folds :distinct} (:ascii evidence)))
      (is (= before (fs/snapshot root {:host h}))
          "non-mutating: not one entry added, removed or restatted differently"))))

(deftest probe-of-an-empty-directory-is-unknown-on-a-real-volume-too
  (with-tmp-tree [root]
    (is (= :unknown (:tier (fs/probe-folding (jvm/host) root))))
    (is (thrown? clojure.lang.ExceptionInfo
                 (fs/resolve-case-mode :auto (jvm/host) root)))))

(deftest probe-agrees-with-what-the-volume-actually-does
  (testing "the probe's verdict, checked against the ground truth it is
  predicting: whether a differently-cased spelling of an existing file
  opens that same file"
    (with-tmp-tree [root]
      (spit (str root "/Readme.md") "hello")
      (let [h (jvm/host)
            tier (:tier (fs/probe-folding h root))
            folds-in-fact? (some? (host/lstat h (str root "/README.MD")))]
        (is (= folds-in-fact? (not= :sensitive tier)))))))

(deftest fs-check-auto-resolves-against-a-real-root
  (with-tmp-tree [root]
    (spit (str root "/Readme.md") "hello")
    (let [h (jvm/host)
          snap (fs/snapshot root {:host h})
          folds? (some? (host/lstat h (str root "/README.MD")))
          {:keys [ok? conflicts]} (fs/check snap [(fs/write "README.md" "other")]
                                            {:case-mode :auto :host h :root root})]
      (if folds?
        (do (is (not ok?))
            (is (= [:case-collision] (mapv :conflict conflicts))))
        (is ok? "on a case-sensitive volume the two names are simply two files")))))

;; ---------------------------------------------------------------------
;; contracts this adapter did not actually honour until art/clj-tools-fs#28
;; (found while writing the clz adapter against the same protocol)

(deftest read-file-answers-nil-for-a-missing-path-and-for-a-dangling-symlink
  ;; `read-file` follows, so a dangling symlink resolves to a missing path
  ;; and answers nil, not a throw — `journal/journal-state` asks "is there
  ;; a journal at all?" this way. Pinned on both hosts (clz's `slurp`
  ;; raises FileNotFound there, which its adapter swallows the same way).
  (with-tmp-tree [root]
    (let [h (jvm/host)]
      (is (nil? (host/read-file h (str root "/nope"))))
      (host/make-symlink! h (str root "/dangling") "nowhere")
      (is (nil? (host/read-file h (str root "/dangling"))))
      (spit (str root "/a.txt") "hello")
      (is (= "hello" (host/read-file h (str root "/a.txt")))))))

(deftest rename-is-no-replace
  ;; `Files/move` with ATOMIC_MOVE and no REPLACE_EXISTING is plain POSIX
  ;; `rename(2)`, which clobbers silently — so this adapter contradicted
  ;; the protocol's documented "throws if `to` already exists" until #28.
  ;; The clz adapter has the identical guard; agreeing here is what makes
  ;; the cross-host corpus replay below a real comparison.
  (with-tmp-tree [root]
    (let [h (jvm/host)]
      (spit (str root "/a.txt") "A")
      (spit (str root "/b.txt") "B")
      (is (thrown? java.nio.file.FileAlreadyExistsException
                   (host/rename! h (str root "/a.txt") (str root "/b.txt"))))
      (is (= "A" (slurp (str root "/a.txt"))) "source untouched")
      (is (= "B" (slurp (str root "/b.txt"))) "destination not clobbered")
      (host/rename! h (str root "/a.txt") (str root "/c.txt"))
      (is (= "A" (slurp (str root "/c.txt")))))))

(deftest rename-refuses-a-destination-that-is-a-dangling-symlink
  ;; the guard is an lstat, i.e. never-follow: a link pointing at nothing
  ;; still occupies the name.
  (with-tmp-tree [root]
    (let [h (jvm/host)]
      (spit (str root "/a.txt") "A")
      (host/make-symlink! h (str root "/dangling") "nowhere")
      (is (thrown? java.nio.file.FileAlreadyExistsException
                   (host/rename! h (str root "/a.txt") (str root "/dangling"))))
      (is (= :symlink (:type (host/lstat h (str root "/dangling"))))))))

(deftest barrier-fsyncs-the-parent-directory-after-the-publish-not-before
  ;; `write-bytes-durably!` used to apply :barrier to the *tmp* path
  ;; before renaming it into place, so the directory fsync persisted
  ;; nothing about a rename that had not happened yet. The order is now
  ;; content-fsync -> publish -> dir-fsync, matching what clz's
  ;; `fs/write-atomic!` does. The reordering itself is only observable by
  ;; cutting power mid-write, so this is a regression guard on the parts
  ;; that *are* reachable: :barrier still completes, still writes the real
  ;; bytes, and still leaves no tmp sibling behind — the ways a careless
  ;; reordering would break in userspace.
  (with-tmp-tree [root]
    (let [h (jvm/host)
          opts {:host h :durability :barrier}]
      (is (= :barrier (:durability-max (fs/host-capabilities h))))
      (is (= :ok (:status (fs/apply! root [(fs/mkdir "sub") (fs/write "sub/a.txt" "durable")] opts))))
      (is (= "durable" (slurp (str root "/sub/a.txt"))))
      ;; and no tmp sibling survived either write
      (is (= ["a.txt"] (host/list-dir h (str root "/sub")))))))

;; ---------------------------------------------------------------------
;; the oracle over the committed corpus, against a real filesystem
;; (art/clj-tools-fs#28, charter decision 15). Shares
;; `tools.fs.oracle-replay` verbatim with the clz leg — same seeds, same
;; comparison, three hosts.

(def ^:private corpus-path "test/tools/fs/oracle_corpus.edn")

(deftest oracle-corpus-replays-against-a-real-jvm-filesystem
  (testing "apply! + re-snapshot ≡ simulate ≡ the corpus' recorded projection"
    (doseq [{:keys [seed expected]} (clojure.edn/read-string (slurp corpus-path))]
      (with-tmp-tree [root]
        (let [{:keys [applied match? real]} (replay/run-seed (jvm/host) root seed)]
          (is (= :ok (:status applied)) (str "seed " seed " applied"))
          (is match? (str "seed " seed ": real tree diverged from simulate"))
          (is (= expected real)
              (str "seed " seed ": real tree diverged from the recorded projection")))))))
