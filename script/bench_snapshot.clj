(ns bench-snapshot
  "art/corevector-fs#3 exit criterion: '200k-entry scale benchmark (heap +
  walk time) on the sorted-map representation — record numbers in the
  ticket before freezing.' Run: `clojure -Sdeps '{:paths [\"src\"]}' -M
  script/bench_snapshot.clj [n]` (default n=200000). JVM reference host."
  (:require [corevector.fs :as fs]
            [corevector.fs.host.jvm :as jvm]))

(defn- build-tree! [root n]
  (let [dirs-per-level 20
        files-per-dir (long (Math/ceil (/ n (double (* dirs-per-level dirs-per-level)))))
        created (atom 0)]
    (doseq [i (range dirs-per-level)]
      (let [d1 (str root "/d" i)]
        (.mkdir (java.io.File. d1))
        (doseq [j (range dirs-per-level)]
          (let [d2 (str d1 "/d" j)]
            (.mkdir (java.io.File. d2))
            (doseq [k (range files-per-dir)]
              (when (< @created n)
                (spit (str d2 "/f" k ".txt") "x")
                (swap! created inc)))))))
    @created))

(defn- heap-bytes []
  (let [rt (Runtime/getRuntime)]
    (System/gc)
    (Thread/sleep 200)
    (- (.totalMemory rt) (.freeMemory rt))))

(defn -main [& [n-arg]]
  (let [n (Long/parseLong (or n-arg "200000"))
        root (str (java.nio.file.Files/createTempDirectory
                   "corevector-fs-bench" (make-array java.nio.file.attribute.FileAttribute 0)))]
    (println "building" n "entries under" root "...")
    (let [actual (build-tree! root n)
          h (jvm/host)
          heap-before (heap-bytes)
          t0 (System/nanoTime)
          snap (fs/snapshot root {:host h})
          t1 (System/nanoTime)
          heap-after (heap-bytes)]
      (println "entries created:" actual)
      (println "entries in snapshot:" (count snap))
      (println "walk time:" (/ (- t1 t0) 1e6) "ms")
      (println "heap before snapshot (post-GC):" (long (/ heap-before 1048576)) "MiB")
      (println "heap after snapshot (post-GC):" (long (/ heap-after 1048576)) "MiB")
      (println "heap delta:" (long (/ (- heap-after heap-before) 1048576)) "MiB")
      (println "bytes/entry (approx):" (long (/ (- heap-after heap-before) (max 1 (count snap))))))
    (System/exit 0)))

(apply -main *command-line-args*)
