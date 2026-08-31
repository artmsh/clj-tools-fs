(ns corevector.fs.watch-test
  "Pure tests of `corevector.fs.watch` against an in-memory fake `Host`
  (the read side of the protocol is all a watcher ever uses) and a fake
  clock — no real filesystem and no threads, so this runs on JVM Clojure,
  Babashka and clz alike, same as `corevector.fs.journal-test`. The
  interval loop that has to have a real thread is tested separately in
  `corevector.fs.watch.driver-test` (JVM/bb only)."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [corevector.fs.host :as host]
            [corevector.fs.watch :as watch]))

(defn- unused [_] (throw (ex-info "fake-host: method not exercised by these tests" {})))

(def ^:private root "/r")

(defn- entry
  ([type] (entry type {}))
  ([type over]
   (merge {:type type :size (if (= :dir type) 0 1) :mtime-ms 0
           :mode (if (= :dir type) 0755 0644) :nlink 1 :ino 1 :dev 1}
          over)))

(defn- fake-host
  "`tree` is an atom of `{relative-path entry}` (root-relative, exactly
  the key space `fs/snapshot` produces) and `clock` an atom of epoch ms.
  Directories are implied by their entries being present; `list-dir`
  derives children from the key set the same way a real readdir would."
  [tree clock]
  (reify host/Host
    (lstat [_ abs]
      (let [rel (if (= abs root) "" (subs abs (inc (count root))))]
        (if (= rel "") (entry :dir) (get @tree rel))))
    (list-dir [_ abs]
      (let [rel (if (= abs root) "" (subs abs (inc (count root))))
            prefix (if (= rel "") "" (str rel "/"))]
        (into [] (comp (filter #(str/starts-with? % prefix))
                       (map #(subs % (count prefix)))
                       (remove str/blank?)
                       (remove #(str/includes? % "/")))
              (keys @tree))))
    (realpath [_ abs] abs)
    (read-link [_ abs] (:target (get @tree (subs abs (inc (count root))))))
    (now-ms [_] @clock)
    (make-dir! [_ p] (unused p))
    (remove-dir! [_ p] (unused p))
    (remove-file! [_ p] (unused p))
    (rename! [_ f t] (unused [f t]))
    (chmod! [_ p m] (unused [p m]))
    (set-mtime! [_ p t] (unused [p t]))
    (make-symlink! [_ p t] (unused [p t]))
    (write-file! [_ p c d] (unused [p c d]))
    (copy-file! [_ f t d] (unused [f t d]))
    (read-file [_ p] (unused p))
    (append-file! [_ p l d] (unused [p l d]))
    (create-file! [_ p c] (unused [p c]))
    (process-id [_] "1")
    (process-alive? [_ p] (unused p))
    (capabilities [_] {:watch-tier :poll})))

(defn- fixture
  "-> `{:tree :clock :host}` over `paths` (a map of rel path -> entry)."
  ([] (fixture {}))
  ([paths]
   (let [tree (atom (into (sorted-map) paths))
         clock (atom 0)]
     {:tree tree :clock clock :host (fake-host tree clock)})))

(def ^:private tree0
  {"d" (entry :dir)
   "d/a.txt" (entry :file {:size 5})
   "d/sub" (entry :dir)
   "d/sub/b.txt" (entry :file {:size 7})
   "e" (entry :dir)
   "e/c.txt" (entry :file {:size 9})})

;; ---------------------------------------------------------------------
;; diff (pure)

(deftest diff-partitions-entered-exited-changed
  (let [old (sorted-map "a" (entry :file {:size 1})
                        "b" (entry :file {:size 2})
                        "c" (entry :file {:size 3}))
        new (sorted-map "b" (entry :file {:size 2})
                        "c" (entry :file {:size 30})
                        "d" (entry :file {:size 4}))
        d (watch/diff old new)]
    (is (= ["d"] (keys (:entered d))))
    (is (= ["a"] (keys (:exited d))))
    (is (= ["c"] (keys (:changed d))))
    (is (= 3 (:size (get-in d [:changed "c" :from]))))
    (is (= 30 (:size (get-in d [:changed "c" :to]))))
    (is (not (watch/delta-empty? d)))))

(deftest diff-of-identical-snapshots-is-empty
  (let [snap (into (sorted-map) tree0)]
    (is (watch/delta-empty? (watch/diff snap snap)))
    (is (= watch/empty-delta (watch/diff snap snap)))))

(deftest diff-results-are-sorted-maps
  (let [d (watch/diff (sorted-map) (sorted-map "z" (entry :file) "a" (entry :file)))]
    (is (= ["a" "z"] (keys (:entered d))))))

(deftest type-change-is-one-changed-not-exit-plus-enter
  (let [d (watch/diff (sorted-map "p" (entry :file))
                      (sorted-map "p" (entry :dir)))]
    (is (= ["p"] (keys (:changed d))))
    (is (empty? (:entered d)))
    (is (empty? (:exited d)))))

(deftest identity-churn-is-not-a-change
  (testing ":ino/:dev/:nlink are outside default-same — an atomic rewrite
  that lands the same bytes at a new inode is not a change"
    (is (watch/delta-empty?
         (watch/diff (sorted-map "p" (entry :file {:ino 1 :nlink 1}))
                     (sorted-map "p" (entry :file {:ino 99 :nlink 2})))))))

(deftest same-is-configurable
  (let [old (sorted-map "p" (entry :file {:size 1 :hash "blake3:aaa"}))
        new (sorted-map "p" (entry :file {:size 1 :hash "blake3:bbb"}))]
    (is (watch/delta-empty? (watch/diff old new)))
    (is (= ["p"] (keys (:changed (watch/diff old new {:same [:size :hash]})))))
    (testing "a key absent on both sides never registers as a change"
      (is (watch/delta-empty?
           (watch/diff (sorted-map "p" (entry :file))
                       (sorted-map "p" (entry :file))
                       {:same [:size :hash]}))))))

;; ---------------------------------------------------------------------
;; watcher construction

(deftest watcher-baselines-on-the-current-tree
  (let [{:keys [host]} (fixture tree0)
        w (watch/watcher {:host host :root root})]
    (is (= (sort (keys tree0)) (keys (watch/snap w))))
    (testing "first poll over an untouched tree reports nothing"
      (let [[_ d] (watch/poll! w)]
        (is (watch/delta-empty? d))
        (is (true? (:full? d)))))))

(deftest empty-baseline-reports-the-whole-tree-as-entered
  (let [{:keys [host]} (fixture tree0)
        w (watch/watcher {:host host :root root :snap (sorted-map)})
        [_ d] (watch/poll! w)]
    (is (= (sort (keys tree0)) (keys (:entered d))))
    (is (empty? (:exited d)))))

(deftest watcher-requires-host-root-and-a-known-mode
  (let [{:keys [host]} (fixture)]
    (is (thrown? Exception (watch/watcher {:root root})))
    (is (thrown? Exception (watch/watcher {:host host})))
    (is (thrown? Exception
                 (watch/watcher {:host host :root root :mode :fsevents})))))

;; ---------------------------------------------------------------------
;; :poll mode

(deftest poll-mode-sees-every-change-without-any-hint
  (let [{:keys [tree host]} (fixture tree0)
        w (watch/watcher {:host host :root root})]
    (swap! tree #(-> %
                     (assoc "d/new.txt" (entry :file {:size 2}))
                     (dissoc "e/c.txt")
                     (assoc "d/a.txt" (entry :file {:size 500}))))
    (let [[w' d] (watch/poll! w)]
      (is (= ["d/new.txt"] (keys (:entered d))))
      (is (= ["e/c.txt"] (keys (:exited d))))
      (is (= ["d/a.txt"] (keys (:changed d))))
      (is (true? (:full? d)))
      (testing "the delta is consumed: polling again reports nothing new"
        (is (watch/delta-empty? (second (watch/poll! w'))))))))

(deftest deltas-never-carry-events
  (testing "the whole consumer contract is three snapshot-derived maps"
    (let [{:keys [tree host]} (fixture tree0)
          w (watch/watcher {:host host :root root})]
      (swap! tree assoc "d/x" (entry :file))
      (let [[_ d] (watch/poll! w)]
        (is (= #{:entered :exited :changed :full?} (set (keys d))))))))

;; ---------------------------------------------------------------------
;; :hinted mode

(deftest hinted-mode-only-rescans-what-it-was-told-about
  (let [{:keys [tree host]} (fixture tree0)
        w (watch/watcher {:host host :root root :mode :hinted})]
    (swap! tree assoc "d/new.txt" (entry :file) "e/other.txt" (entry :file))
    (testing "no hints: no IO, empty delta"
      (let [[w' d] (watch/poll! w)]
        (is (watch/delta-empty? d))
        (is (false? (:full? d)))
        (is (= w w'))))
    (let [[w' d] (watch/poll! (watch/hint w {:kind :touched :path "d"}))]
      (is (= ["d/new.txt"] (keys (:entered d))))
      (testing "the spliced snapshot is still a sorted-map, in path order"
        (is (= ["d" "d/a.txt" "d/new.txt" "d/sub" "d/sub/b.txt" "e" "e/c.txt"]
               (keys (watch/snap w')))))
      (testing "the un-hinted dir stays as the watcher last saw it"
        (is (nil? (get (watch/snap w') "e/other.txt"))))
      (testing "and is picked up whenever its own hint arrives"
        (let [[_ d2] (watch/poll! (watch/hint w' {:kind :touched :path "e"}))]
          (is (= ["e/other.txt"] (keys (:entered d2)))))))))

(deftest overflow-forces-a-full-rescan
  (let [{:keys [tree host]} (fixture tree0)
        w (watch/watcher {:host host :root root :mode :hinted})]
    (swap! tree assoc "d/new.txt" (entry :file) "e/other.txt" (entry :file))
    (let [w (-> w
                (watch/hint {:kind :touched :path "d"})
                (watch/hint {:kind :overflow}))
          [w' d] (watch/poll! w)]
      (is (= ["d/new.txt" "e/other.txt"] (keys (:entered d))))
      (is (true? (:full? d)))
      (testing "and clears the dirty set it discarded"
        (is (= #{} (:dirty w')))
        (is (watch/delta-empty? (second (watch/poll! w'))))))))

(deftest debounce-defers-a-dir-that-is-still-churning
  (let [{:keys [tree clock host]} (fixture tree0)
        w (watch/watcher {:host host :root root :mode :hinted :debounce-ms 100})]
    (swap! tree assoc "d/new.txt" (entry :file))
    (reset! clock 1000)
    (let [w (watch/hint w {:kind :touched :path "d"})]
      (testing "hinted just now: not yet quiet, nothing rescanned"
        (reset! clock 1050)
        (let [[w2 d] (watch/poll! w)]
          (is (watch/delta-empty? d))
          (testing "and it stays dirty rather than being dropped"
            (is (= #{"d"} (:dirty w2))))))
      (testing "quiet for the full debounce: rescanned"
        (reset! clock 1100)
        (let [[w2 d] (watch/poll! w)]
          (is (= ["d/new.txt"] (keys (:entered d))))
          (is (= #{} (:dirty w2))))))))

(deftest a-later-hint-restarts-the-debounce
  (let [{:keys [tree clock host]} (fixture tree0)
        w (watch/watcher {:host host :root root :mode :hinted :debounce-ms 100})]
    (swap! tree assoc "d/new.txt" (entry :file))
    (reset! clock 1000)
    (let [w (watch/hint w {:kind :touched :path "d"})
          _ (reset! clock 1090)
          w (watch/hint w {:kind :touched :path "d"})]
      (reset! clock 1150)
      (is (watch/delta-empty? (second (watch/poll! w))))
      (reset! clock 1190)
      (is (= ["d/new.txt"] (keys (:entered (second (watch/poll! w)))))))))

(deftest hinting-a-removed-dir-exits-its-whole-subtree
  (let [{:keys [tree host]} (fixture tree0)
        w (watch/watcher {:host host :root root :mode :hinted})]
    (swap! tree #(dissoc % "d/sub" "d/sub/b.txt"))
    (let [[w' d] (watch/poll! (watch/hint w {:kind :touched :path "d/sub"}))]
      (is (= ["d/sub" "d/sub/b.txt"] (keys (:exited d))))
      (testing "siblings survive the splice untouched"
        (is (= ["d" "d/a.txt" "e" "e/c.txt"] (keys (watch/snap w'))))))))

(deftest hinting-a-path-that-became-a-file-rescans-it-as-one
  (let [{:keys [tree host]} (fixture tree0)
        w (watch/watcher {:host host :root root :mode :hinted})]
    (swap! tree #(-> % (dissoc "d/sub/b.txt") (assoc "d/sub" (entry :file {:size 3}))))
    (let [[_ d] (watch/poll! (watch/hint w {:kind :touched :path "d/sub"}))]
      (is (= ["d/sub"] (keys (:changed d))))
      (is (= ["d/sub/b.txt"] (keys (:exited d)))))))

(deftest hinting-the-root-rescans-everything
  (let [{:keys [tree host]} (fixture tree0)
        w (watch/watcher {:host host :root root :mode :hinted})]
    (swap! tree assoc "e/other.txt" (entry :file))
    (let [[_ d] (watch/poll! (watch/hint w {:kind :touched :path ""}))]
      (is (= ["e/other.txt"] (keys (:entered d))))
      (is (false? (:full? d))))))

(deftest hints-in-poll-mode-are-harmless
  (let [{:keys [tree host]} (fixture tree0)
        w (watch/watcher {:host host :root root})]
    (swap! tree assoc "e/other.txt" (entry :file))
    (let [[_ d] (watch/poll! (-> w
                                 (watch/hint {:kind :touched :path "d"})
                                 (watch/hint {:kind :overflow})))]
      (is (= ["e/other.txt"] (keys (:entered d))))
      (is (true? (:full? d))))))

(deftest unknown-hint-kinds-are-refused
  (let [{:keys [host]} (fixture tree0)
        w (watch/watcher {:host host :root root :mode :hinted})]
    (is (thrown? Exception
                 (watch/hint w {:kind :inotify-raw :path "d"})))))
