(ns corevector.fs.host.jvm-test
  "Real-disk integration tests for the JVM `Host` adapter. Plain `.clj`,
  loaded by both `clojure -M:test` and `bb test` (both are JVMs with
  `java.nio.file`) — but never by clz (no adapter yet), which is why this
  lives outside the portable `.cljc` core and its own test files."
  (:require [clojure.test :refer [deftest is testing]]
            [corevector.fs :as fs]
            [corevector.fs.host.jvm :as jvm]))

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
