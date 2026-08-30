(ns corevector.fs.replay-test
  "Portable replay driver (art/corevector-fs#3): runs the committed
  regression corpus (`oracle_corpus.edn`) plus a handful of fixed seeds on
  every host, JVM Clojure and Babashka and clz alike — no test.check
  involved (see `corevector.fs.oracle-gen`'s docstring), just `simulate`,
  which is pure and portable.

  Run from the repo root (all three runtimes' `script/test-all.sh`
  invocations already are) — `corpus-path` is relative to it."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.edn :as edn]
            [corevector.fs.oracle-gen :as og]
            [corevector.fs.plan :as plan]))

(def ^:private corpus-path "test/corevector/fs/oracle_corpus.edn")

(deftest corpus-replay
  (testing "committed corpus: simulate matches its recorded expected projection, on this host"
    (doseq [{:keys [seed expected]} (edn/read-string (slurp corpus-path))]
      (let [{:keys [snapshot plan]} (og/gen-case seed)
            simulated (plan/simulate snapshot plan)]
        (is (= expected (og/project simulated)) (str "seed " seed))))))

;; Not in the corpus (no recorded :expected — just a spot-check every host
;; can run without a precomputed value): the generator keeps producing
;; check-valid plans, and simulate keeps running without throwing.
(def ^:private fixed-seeds (range 100000 100020))

(deftest fixed-seed-replay
  (testing "fixed seeds: generator stays check-valid by construction, simulate stays total"
    (doseq [seed fixed-seeds]
      (let [{:keys [snapshot plan]} (og/gen-case seed)]
        (is (:ok? (plan/check snapshot plan)) (str "seed " seed " check"))
        (is (map? (plan/simulate snapshot plan)) (str "seed " seed " simulate"))))))
