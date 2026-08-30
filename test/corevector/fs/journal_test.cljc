(ns corevector.fs.journal-test
  "Pure tests of `corevector.fs.journal` against an in-memory fake `Host`
  (just enough of the protocol for the record/lock primitives this
  namespace actually uses) — no real filesystem, so this runs on JVM
  Clojure, Babashka, and clz alike, same as `corevector.fs.plan-test`."
  (:require [clojure.test :refer [deftest is testing]]
            [corevector.fs.host :as host]
            [corevector.fs.journal :as journal]))

(defn- unused [_] (throw (ex-info "fake-host: method not exercised by these tests" {})))

(defn- fake-host
  "`opts`: `{:pid string :clock atom-of-long :alive? (fn [pid] bool)}`,
  all optional."
  ([] (fake-host {}))
  ([{:keys [pid clock alive?] :or {pid "1" clock (atom 0) alive? (constantly true)}}]
   (let [files (atom {})]
     (reify host/Host
       (lstat [_ p] (unused p))
       (list-dir [_ p] (unused p))
       (realpath [_ p] (unused p))
       (read-link [_ p] (unused p))
       (make-dir! [_ p] (unused p))
       (remove-dir! [_ p] (unused p))
       (remove-file! [_ path] (swap! files dissoc path) nil)
       (rename! [_ f t] (unused [f t]))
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
    (is (= {:plan plan :completed-count 0 :done? false} (journal/journal-state h "/j")))
    (journal/write-done! h "/j" 0 :fsync)
    (is (= 1 (:completed-count (journal/journal-state h "/j"))))
    (journal/write-done! h "/j" 1 :fsync)
    (journal/write-done! h "/j" 2 :fsync)
    (is (= 3 (:completed-count (journal/journal-state h "/j"))))
    (is (false? (:done? (journal/journal-state h "/j"))))
    (journal/write-end! h "/j" :fsync)
    (is (true? (:done? (journal/journal-state h "/j"))))))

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
