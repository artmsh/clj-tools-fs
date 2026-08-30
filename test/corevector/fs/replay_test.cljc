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

;; art/corevector-fs#5, part 4/4: `fuse`'s equivalence property (fused
;; plan ≡ unfused under `simulate`) is pure — no host IO, unlike the
;; `apply!`-vs-`simulate` oracle above — so it's tested the same portable
;; way as the rest of this namespace rather than needing a JVM-only
;; test.check driver: a wide fixed-seed sweep, run on every host.
;;
;; This sweep only has teeth if `fuse` actually rewrites some fraction of
;; the generated plans — checked once, not asserted every run (a hit count
;; isn't a stable property to pin to an exact number, and re-deriving it on
;; every test run would just be re-running the sweep twice): across seeds
;; 0..2000, `oracle-gen`'s `:mv`-chasing-a-directory shape produces 40
;; plans where `(not= plan (plan/fuse plan))` — non-trivial coverage of
;; both rewrites, not merely confirming `fuse` is identity everywhere.
(def ^:private fusion-seeds (range 2000))

(deftest fuse-matches-unfused-under-simulate-across-generated-plans
  (testing "fuse never changes what a check-valid generated plan converges to"
    (doseq [seed fusion-seeds]
      (let [{:keys [snapshot plan]} (og/gen-case seed)]
        (is (= (og/project (plan/simulate snapshot plan))
               (og/project (plan/simulate snapshot (plan/fuse plan))))
            (str "seed " seed))))))
