(ns corevector.fs.oracle-runner
  "The oracle, for real: `clojure -M:oracle`. JVM-only — test.check is a
  test-scope dep gated behind the `:oracle` alias (deps.edn), never loaded
  by `bb test` or clz.

  Property: for a `test.check`-searched, shrunk `seed`, materialize
  `corevector.fs.oracle-gen/gen-case`'s synthetic snapshot onto a real
  tmpdir, `apply!` its plan for real, re-`snapshot`, and check that
  against `simulate` (both `corevector.fs.oracle-gen/project`ed) — art/
  corevector-fs#3's oracle: `apply!` + re-snapshot ≡ `simulate`.

  test.check only ever searches/shrinks over the seed integer itself (via
  `gen/nat`), never over structure directly — that's what makes a failing
  case reproducible on Babashka and clz too, neither of which can run
  test.check: `corevector.fs.oracle-gen/gen-case` regenerates the exact
  same case from just that integer anywhere (see its docstring)."
  (:require [clojure.pprint :as pprint]
            [clojure.test.check :as tc]
            [clojure.test.check.generators :as gen]
            [clojure.test.check.properties :as prop]
            [corevector.fs :as fs]
            [corevector.fs.host :as host]
            [corevector.fs.host.jvm :as jvm]
            [corevector.fs.oracle-gen :as og])
  (:import (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:private iterations 500)

(defn- delete-tree! [^java.io.File f]
  (when (.isDirectory f)
    (doseq [child (.listFiles f)] (delete-tree! child)))
  (.delete f))

(defn- materialize! [h root snap file-content]
  (doseq [[path entry] snap]
    (case (:type entry)
      :dir (host/make-dir! h (str root "/" path))
      :file (host/write-file! h (str root "/" path) (get file-content path) :fsync))))

(defn run-case
  "Runs one seed end to end. -> `{:seed :applied :match? :simulated :real}`."
  [seed]
  (let [{:keys [snapshot plan file-content]} (og/gen-case seed)
        h (jvm/host)
        tmp (Files/createTempDirectory "corevector-fs-oracle" (make-array FileAttribute 0))
        root (str tmp)]
    (try
      (materialize! h root snapshot file-content)
      (let [applied (fs/apply! root plan {:host h})
            real (fs/snapshot root {:host h})
            simulated (fs/simulate snapshot plan)]
        {:seed seed
         :applied applied
         :match? (= (og/project simulated) (og/project real))
         :simulated (og/project simulated)
         :real (og/project real)})
      (finally
        (delete-tree! (.toFile tmp))))))

(defn oracle-prop []
  (prop/for-all [seed gen/nat]
    (let [{:keys [applied match?]} (run-case seed)]
      (and (= :ok (:status applied)) match?))))

(defn -main [& _]
  (let [result (tc/quick-check iterations (oracle-prop))]
    (if (:pass? result)
      (do (println "oracle:" iterations "cases — PASS") (System/exit 0))
      (do (println "oracle: FAIL")
          (pprint/pprint result)
          (when-let [seed (get-in result [:shrunk :smallest 0])]
            (println "shrunk failing seed:" seed)
            (pprint/pprint (run-case seed)))
          (System/exit 1)))))
