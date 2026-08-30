(ns corevector.fs.journal-test
  "Pure tests of `corevector.fs.journal` against an in-memory fake `Host`
  (just enough of the protocol for the record/lock primitives this
  namespace actually uses) — no real filesystem, so this runs on JVM
  Clojure, Babashka, and clz alike, same as `corevector.fs.plan-test`."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [corevector.fs.host :as host]
            [corevector.fs.journal :as journal]))

(defn- unused [_] (throw (ex-info "fake-host: method not exercised by these tests" {})))

(defn- fake-host
  "`opts`: `{:pid string :clock atom-of-long :alive? (fn [pid] bool)}`,
  all optional. `files` backs a minimal in-memory filesystem — plain
  string value for a regular file's content, `:dir` sentinel for a
  directory — just enough for `journal.cljc`'s trash-dir functions
  (`ensure-trash-dir!`/`truncate!`) as well as its record/lock primitives;
  everything else stays an `unused` stub."
  ([] (fake-host {}))
  ([{:keys [pid clock alive?] :or {pid "1" clock (atom 0) alive? (constantly true)}}]
   (let [files (atom {})]
     (reify host/Host
       (lstat [_ p] (when (contains? @files p) {:type (if (= :dir (get @files p)) :dir :file)}))
       (list-dir [_ p]
         (let [prefix (str p "/")]
           (into [] (comp (filter #(str/starts-with? % prefix))
                           (map #(subs % (count prefix)))
                           (remove #(str/includes? % "/")))
                 (keys @files))))
       (realpath [_ p] (unused p))
       (read-link [_ p] (unused p))
       (make-dir! [_ p]
         (when (contains? @files p) (throw (ex-info "exists" {:path p})))
         (swap! files assoc p :dir)
         nil)
       (remove-dir! [_ p] (swap! files dissoc p) nil)
       (remove-file! [_ path] (swap! files dissoc path) nil)
       (rename! [_ f t]
         (when (contains? @files t) (throw (ex-info "exists" {:path t})))
         (swap! files #(-> % (assoc t (get % f)) (dissoc f)))
         nil)
       (write-file! [_ p c d] (unused [p c d]))
       (copy-file! [_ f t d] (unused [f t d]))
       (read-file [_ path] (get @files path))
       (append-file! [_ path line _durability]
         (swap! files update path (fnil str "") line)
         nil)
       (create-file! [_ path content]
         (when (contains? @files path) (throw (ex-info "exists" {:path path})))
         (swap! files assoc path content)
         nil)
       (process-id [_] pid)
       (now-ms [_] @clock)
       (process-alive? [_ p] (alive? p))
       (capabilities [_] (unused nil))))))

;; ---------------------------------------------------------------------
;; records

(deftest journal-state-nil-when-no-journal
  (is (nil? (journal/journal-state (fake-host) "/j"))))

(deftest journal-state-nil-without-begin
  ;; a :done with no prior :begin can't happen via the real write path,
  ;; but journal-state should still treat "no :begin" as "no journal" —
  ;; not synthesize a bogus resume plan.
  (let [h (fake-host)]
    (journal/write-done! h "/j" 0 :fsync)
    (is (nil? (journal/journal-state h "/j")))))

(deftest journal-state-tracks-plan-and-progress
  (let [h (fake-host)
        plan [{:op :mkdir :path "a"} {:op :mkdir :path "a/b"} {:op :rm :path "c"}]]
    (journal/write-begin! h "/j" plan :fsync)
    (is (= {:plan plan :completed-count 0 :done? false :prior-by-index {}} (journal/journal-state h "/j")))
    (journal/write-done! h "/j" 0 :fsync)
    (is (= 1 (:completed-count (journal/journal-state h "/j"))))
    (journal/write-done! h "/j" 1 :fsync)
    (journal/write-done! h "/j" 2 :fsync)
    (is (= 3 (:completed-count (journal/journal-state h "/j"))))
    (is (false? (:done? (journal/journal-state h "/j"))))
    (journal/write-end! h "/j" :fsync)
    (is (true? (:done? (journal/journal-state h "/j"))))))

(deftest journal-state-collects-prior-by-index-for-ops-that-carry-it
  (let [h (fake-host)
        plan [{:op :chmod :path "a" :mode 0644} {:op :mkdir :path "b"} {:op :utimes :path "a" :mtime-ms 123}]]
    (journal/write-begin! h "/j" plan :fsync)
    (journal/write-done! h "/j" 0 :fsync {:mode 0600})
    (journal/write-done! h "/j" 1 :fsync) ; no prior: :mkdir doesn't carry one
    (journal/write-done! h "/j" 2 :fsync {:mtime-ms 0})
    (is (= {0 {:mode 0600} 2 {:mtime-ms 0}} (:prior-by-index (journal/journal-state h "/j"))))))

;; ---------------------------------------------------------------------
;; lock

(deftest lock-acquire-release-roundtrip
  (let [h (fake-host)]
    (journal/acquire-lock! h "/j")
    (is (thrown? Exception (journal/acquire-lock! h "/j")))
    (journal/release-lock! h "/j")
    ;; released: acquiring again must succeed, not throw
    (journal/acquire-lock! h "/j")
    (journal/release-lock! h "/j")))

(deftest lock-refuses-live-fresh-holder
  (let [h (fake-host {:pid "1" :clock (atom 0) :alive? (constantly true)})]
    (journal/acquire-lock! h "/j")
    (is (thrown-with-msg? Exception #"live writer" (journal/acquire-lock! h "/j" 30000)))))

(deftest lock-steals-when-past-stale-ms
  (let [clock (atom 0)
        h (fake-host {:pid "1" :clock clock :alive? (constantly true)})]
    (journal/acquire-lock! h "/j" 1000)
    (reset! clock 5000)
    ;; same host instance (a second writer would use its own, but the
    ;; staleness check only ever looks at :ts, not identity) — steal
    ;; succeeds without throwing.
    (journal/acquire-lock! h "/j" 1000)))

(deftest lock-steals-when-pid-dead
  (let [alive (atom true)
        h (fake-host {:pid "1" :clock (atom 0) :alive? (fn [_] @alive)})]
    (journal/acquire-lock! h "/j" 30000)
    (reset! alive false)
    (journal/acquire-lock! h "/j" 30000)))

(deftest reap-stale-lock-no-op-without-a-lock
  (journal/reap-stale-lock! (fake-host) "/j"))

;; ---------------------------------------------------------------------
;; trash dir (art/corevector-fs#5: trash-staged rm + rollback!)

(deftest trash-file-path-is-journal-adjacent-and-index-keyed
  (is (= "/j.trash" (journal/trash-dir "/j")))
  (is (= "/j.trash/3" (journal/trash-file-path "/j" 3))))

(deftest ensure-trash-dir-is-idempotent
  (let [h (fake-host)]
    (journal/ensure-trash-dir! h "/j")
    (is (= {:type :dir} (host/lstat h (journal/trash-dir "/j"))))
    (journal/ensure-trash-dir! h "/j") ; second call: no "exists" throw
    (is (= {:type :dir} (host/lstat h (journal/trash-dir "/j"))))))

(deftest truncate-removes-trash-contents-dir-and-journal-file
  (let [h (fake-host)]
    (host/create-file! h "a" "hello")
    (journal/write-begin! h "/j" [{:op :rm :path "a"}] :fsync)
    (journal/ensure-trash-dir! h "/j")
    (host/rename! h "a" (journal/trash-file-path "/j" 0))
    (journal/write-done! h "/j" 0 :fsync)
    (journal/write-end! h "/j" :fsync)
    (journal/truncate! h "/j")
    (is (nil? (host/lstat h (journal/trash-dir "/j"))))
    (is (nil? (host/lstat h (journal/trash-file-path "/j" 0))))
    (is (nil? (journal/journal-state h "/j")))))

(deftest truncate-is-a-no-op-when-nothing-exists-yet
  (journal/truncate! (fake-host) "/j"))

(deftest reap-stale-lock-removes-only-when-stale
  (let [clock (atom 0)
        h (fake-host {:pid "1" :clock clock :alive? (constantly true)})]
    (journal/acquire-lock! h "/j" 1000)
    (journal/reap-stale-lock! h "/j" 1000)
    ;; still fresh+alive: reap left it in place, so acquiring again refuses
    (is (thrown? Exception (journal/acquire-lock! h "/j" 1000)))
    (reset! clock 5000)
    (journal/reap-stale-lock! h "/j" 1000)
    ;; now stale: reap removed it, so acquiring again succeeds
    (journal/acquire-lock! h "/j" 1000)))
