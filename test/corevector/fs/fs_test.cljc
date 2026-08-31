(ns corevector.fs.fs-test
  "Pure tests of `corevector.fs` core snapshot functions. No IO, so this
  runs on JVM Clojure, Babashka, and clz alike."
  (:require [clojure.test :refer [deftest is testing]]
            [corevector.fs :as fs]))

;; ---------------------------------------------------------------------
;; art/corevector-fs#24: on clz, `into` without a transducer drops a
;; sorted-map's sortedness even though key order looks right (`concat`
;; happens to emit the pairs in order) — nothing notices until
;; `subseq`/`rsubseq` is called on the result, which throws. `subtree`'s
;; own docstring promises "a plain sorted-map slice", so this has to hold
;; on every runtime, not just ones where `sorted?` and key order happen
;; to agree.

(deftest subtree-stays-sorted
  (testing "subtree's result is a real sorted-map, not just sorted-looking"
    (let [;; built via reduce/assoc, not `(into (sorted-map) {...})` — the
          ;; latter is the exact non-transducer `into` this test exists to
          ;; catch, so it would silently hand `subtree` an already-unsorted
          ;; `snap` on clz and throw inside the fixture instead of testing
          ;; `subtree` at all.
          snap (reduce (fn [m [k v]] (assoc m k v))
                        (sorted-map)
                        {"d" {:type :dir}
                         "d/a" {:type :file}
                         "d/b" {:type :file}
                         "other" {:type :file}})
          sub (fs/subtree snap "d")]
      (is (sorted? sub))
      (is (= ["d" "d/a" "d/b"] (keys sub)))
      ;; the actual regression: `subseq`/`rsubseq` on the result must not
      ;; throw — key order alone doesn't catch a lost sorted-map.
      (is (= ["d/a" "d/b"] (keys (subseq sub > "d"))))
      (is (= ["d/b" "d/a"] (keys (rsubseq sub > "d")))))))
