(ns corevector.fs.watch.driver-test
  "Real-disk, real-thread tests of the `fs/live!` loop. Plain `.clj` for
  the same reason the namespace under test is: threads and sleeps, so JVM
  Clojure and Babashka only, never clz. Everything about *what* a delta
  says is tested without a clock in `corevector.fs.watch-test`; what's
  left here is only that the loop actually runs, delivers, and stops."
  (:require [clojure.test :refer [deftest is testing]]
            [corevector.fs.host :as host]
            [corevector.fs.host.jvm :as jvm]
            [corevector.fs.watch.driver :as driver]))

(defn- tmp-dir! []
  (str (java.nio.file.Files/createTempDirectory
        "corevector-fs-watch" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f) (doseq [c (.listFiles f)] (delete-tree! c)))
  (.delete f))

(defmacro with-tmp-tree [[sym] & body]
  `(let [~sym (tmp-dir!)]
     (try ~@body (finally (delete-tree! (java.io.File. ~sym))))))

(defn- wait-for
  "Poll `pred` up to ~5s. Returns its truthy value, or nil on timeout —
  a generous ceiling so a loaded CI box never flakes, while a passing run
  still finishes in one `:interval-ms`."
  [pred]
  (loop [remaining 500]
    (or (pred)
        (when (pos? remaining)
          (Thread/sleep 10)
          (recur (dec remaining))))))

(deftest live-delivers-deltas-and-stops
  (with-tmp-tree [root]
    (spit (str root "/a.txt") "hello")
    (let [seen (atom [])
          h (driver/live! {:host (jvm/host) :root root :interval-ms 10}
                          #(swap! seen conj %))]
      (try
        (spit (str root "/b.txt") "new file")
        (is (wait-for #(some (fn [d] (contains? (:entered d) "b.txt")) @seen))
            "a created file arrives as :entered")

        (reset! seen [])
        (spit (str root "/a.txt") "hello, longer now")
        (is (wait-for #(some (fn [d] (contains? (:changed d) "a.txt")) @seen))
            "a rewritten file arrives as :changed")

        (reset! seen [])
        (.delete (java.io.File. (str root "/b.txt")))
        (is (wait-for #(some (fn [d] (contains? (:exited d) "b.txt")) @seen))
            "a deleted file arrives as :exited")

        (testing "the handle's snapshot tracks the tree"
          (is (wait-for #(contains? (driver/snap h) "a.txt"))))

        (testing "a quiet tree delivers nothing at all"
          (reset! seen [])
          (Thread/sleep 100)
          (is (= [] @seen)))

        (finally (driver/stop! h)))
      (is (not (driver/running? h)))
      (is (nil? (driver/error h)))
      (testing "no delta arrives after stop!"
        (reset! seen [])
        (spit (str root "/c.txt") "after stop")
        (Thread/sleep 100)
        (is (= [] @seen))))))

(deftest a-throwing-consumer-stops-the-loop-and-keeps-the-exception
  (with-tmp-tree [root]
    (let [h (driver/live! {:host (jvm/host) :root root :interval-ms 10}
                          (fn [_] (throw (ex-info "consumer boom" {}))))]
      (try
        (spit (str root "/a.txt") "x")
        (is (wait-for #(some? (driver/error h))))
        (is (= "consumer boom" (ex-message (driver/error h))))
        (is (not (driver/running? h)))
        (finally (driver/stop! h))))))

(deftest on-error-keeps-the-loop-running
  (with-tmp-tree [root]
    (let [errors (atom [])
          calls (atom 0)
          h (driver/live! {:host (jvm/host) :root root :interval-ms 10
                           :on-error #(swap! errors conj %)}
                          (fn [_]
                            (when (= 1 (swap! calls inc))
                              (throw (ex-info "first delta boom" {})))))]
      (try
        (spit (str root "/a.txt") "x")
        (is (wait-for #(seq @errors)))
        (spit (str root "/b.txt") "y")
        (is (wait-for #(>= @calls 2)) "the loop kept polling after the throw")
        (is (driver/running? h))
        (is (nil? (driver/error h)))
        (finally (driver/stop! h))))))

(deftest hints-reach-a-hinted-mode-loop
  (with-tmp-tree [root]
    (.mkdir (java.io.File. (str root "/d")))
    (let [seen (atom [])
          h (driver/live! {:host (jvm/host) :root root :interval-ms 10 :mode :hinted}
                          #(swap! seen conj %))]
      (try
        (spit (str root "/d/a.txt") "x")
        (Thread/sleep 100)
        (is (= [] @seen) "un-hinted, a :hinted-mode loop sees nothing")
        (driver/hint! h {:kind :touched :path "d"})
        (is (wait-for #(some (fn [d] (contains? (:entered d) "d/a.txt")) @seen)))
        (finally (driver/stop! h))))))

(deftest live-never-replays-the-baseline-scan
  (with-tmp-tree [root]
    (spit (str root "/pre-existing.txt") "already here")
    (let [seen (atom [])
          h (driver/live! {:host (jvm/host) :root root :interval-ms 10}
                          #(swap! seen conj %))]
      (try
        (Thread/sleep 100)
        (is (= [] @seen))
        (is (contains? (driver/snap h) "pre-existing.txt"))
        (finally (driver/stop! h))))))

(deftest watch-tier-capability-says-poll
  (testing "the only tier that exists today; a native adapter would raise
  this capability without changing anything a consumer sees"
    (is (= :poll (:watch-tier (host/capabilities (jvm/host)))))))
