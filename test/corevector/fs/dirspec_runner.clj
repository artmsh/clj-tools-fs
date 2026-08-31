(ns corevector.fs.dirspec-runner
  "Entry point for the optional dirspec suite: `clojure -M:dirspec`,
  `bb dirspec`, and the clz leg in `script/test-all.sh`. Separate from
  `corevector.fs.test-runner` for the same reason
  `corevector.fs.relational-runner` is: the shared runner is loaded by
  four legs that cannot resolve an optional dependency."
  (:require [clojure.test :as t]
            corevector.fs.dirspec-test))

(def suites ['corevector.fs.dirspec-test])

(defn -main [& _]
  (let [{:keys [fail error]} (apply t/run-tests suites)]
    (System/exit (if (pos? (+ fail error)) 1 0))))
