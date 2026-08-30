(ns corevector.fs.host.jvm-test
  "Real-disk integration tests for the JVM `Host` adapter. Plain `.clj`,
  loaded by both `clojure -M:test` and `bb test` (both are JVMs with
  `java.nio.file`) — but never by clz (no adapter yet), which is why this
  lives outside the portable `.cljc` core and its own test files."
  (:require [clojure.test :refer [deftest is testing]]
            [corevector.fs :as fs]
            [corevector.fs.host :as host]
            [corevector.fs.host.jvm :as jvm]
            [corevector.fs.journal :as journal]
            [corevector.fs.oracle-gen :as og]
            [corevector.fs.plan :as plan]))

(defn- tmp-dir! []
  (str (java.nio.file.Files/createTempDirectory
        "corevector-fs-test" (make-array java.nio.file.attribute.FileAttribute 0))))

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
    (let [h (reify corevector.fs.host/Host
              (lstat [_ p] (corevector.fs.host/lstat (jvm/host) p))
              (list-dir [_ p] (corevector.fs.host/list-dir (jvm/host) p))
              (realpath [_ p] (corevector.fs.host/realpath (jvm/host) p))
              (read-link [_ p] (corevector.fs.host/read-link (jvm/host) p))
              (make-dir! [_ p] (corevector.fs.host/make-dir! (jvm/host) p))
              (remove-dir! [_ p] (corevector.fs.host/remove-dir! (jvm/host) p))
              (remove-file! [_ p] (corevector.fs.host/remove-file! (jvm/host) p))
              (rename! [_ f t] (corevector.fs.host/rename! (jvm/host) f t))
              (write-file! [_ p c d] (corevector.fs.host/write-file! (jvm/host) p c d))
              (copy-file! [_ f t d] (corevector.fs.host/copy-file! (jvm/host) f t d))
              (read-file [_ p] (corevector.fs.host/read-file (jvm/host) p))
              (append-file! [_ p l d] (corevector.fs.host/append-file! (jvm/host) p l d))
              (create-file! [_ p c] (corevector.fs.host/create-file! (jvm/host) p c))
              (process-id [_] (corevector.fs.host/process-id (jvm/host)))
              (now-ms [_] (corevector.fs.host/now-ms (jvm/host)))
              (process-alive? [_ pid] (corevector.fs.host/process-alive? (jvm/host) pid))
              (capabilities [_] {:durability-max :none :folding-tier :probe :watch-tier :poll :hash-algs #{}}))]
      (is (thrown? clojure.lang.ExceptionInfo
                   (fs/apply! root [(fs/write "a.txt" "x")] {:host h :durability :barrier})))
      (is (empty? (fs/entries (fs/snapshot root {:host h})))))))

(deftest apply-honors-barrier-durability
  ;; art/corevector-fs#4: this file is shared verbatim by `clojure -M:test`
  ;; and `bb test` — bb is a JVM and exposes the same java.nio.file /
  ;; FileChannel classes this adapter is built on, so there is no separate
  ;; bb host adapter to write. This test is the concrete verification that
  ;; :barrier (fsync-file! + fsync-dir!, corevector.fs.host.jvm's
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
;; wave 2 (art/corevector-fs#5): journal, recover!, lock

(defn- journal-path-for [root] (str root ".journal"))

(defn- delete-journal-files! [journal-path]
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

(defn- materialize! [h root snap file-content]
  (doseq [[path entry] snap]
    (case (:type entry)
      :dir (host/make-dir! h (str root "/" path))
      :file (host/write-file! h (str root "/" path) (get file-content path) :fsync))))

(defn- crashing-host
  "Wraps real host `h`: the `(inc crash-at)`-th call to any of the six
  mutating primitives `apply!`'s `execute-op!` dispatches to throws
  instead of forwarding — simulating the process dying *before* that op's
  syscall runs, so ops `0..crash-at-1` are durably done (real effect +
  journaled `:done`) and op `crash-at` never started. Journal/lock
  bookkeeping (append-file!/create-file!/etc.) is never intercepted: only
  the op-boundary itself is where a real kill -9 would land."
  [h crash-at]
  (let [calls (atom 0)
        maybe-crash! (fn []
                        (when (= (swap! calls inc) (inc crash-at))
                          (throw (ex-info "simulated crash" {:crash-at crash-at}))))]
    (reify host/Host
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
      (read-file [_ p] (host/read-file h p))
      (append-file! [_ p l d] (host/append-file! h p l d))
      (create-file! [_ p c] (host/create-file! h p c))
      (process-id [_] (host/process-id h))
      (now-ms [_] (host/now-ms h))
      (process-alive? [_ p] (host/process-alive? h p))
      (capabilities [_] (host/capabilities h)))))

(deftest recover-converges-after-crash-at-every-op-boundary
  ;; art/corevector-fs#5 exit criterion: crash-injection, every op
  ;; boundary, generative. Generated (not hand-written) plans via the same
  ;; portable PRNG oracle-gen the JVM oracle-runner and clz/bb replay-test
  ;; both trust; for each seed, kill mid-plan at every boundary and check
  ;; `recover!` converges to exactly what an uninterrupted `apply!` +
  ;; re-snapshot would (`simulate`'s equivalence, projected the same way
  ;; the oracle does). No test.check here — plain seed iteration — so this
  ;; runs under `bb test` too, per the issue's exit criterion.
  (doseq [seed (range 300 320)]
    (let [{:keys [snapshot plan file-content]} (og/gen-case seed)
          ordered (plan/canonical-order plan)
          n (count ordered)]
      (doseq [crash-at (range n)]
        (with-tmp-tree+journal [root journal-path]
          (let [real (jvm/host)]
            (materialize! real root snapshot file-content)
            (is (thrown? Exception
                         (fs/apply! root plan {:host (crashing-host real crash-at) :journal journal-path}))
                (str "seed " seed " crash-at " crash-at))
            ;; recovery runs as a fresh process would: a plain, non-crashing
            ;; host. :lock-stale-ms 0 stands in for process-alive?'s pid
            ;; check, which an in-process crash simulation can't exercise
            ;; honestly (the "crashed" and "recovering" calls share this
            ;; JVM's real pid) — a real crash+restart gets a different pid
            ;; for free; lock staleness by pid is covered directly in
            ;; corevector.fs.journal-test instead.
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
