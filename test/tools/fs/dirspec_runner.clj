(ns tools.fs.dirspec-runner
  "Entry point for the optional dirspec suite: `clojure -M:dirspec`,
  `bb dirspec`, and the clz leg in `script/test-all.sh`. Separate from
  `tools.fs.test-runner` for the same reason
  `tools.fs.relational-runner` is: the shared runner is loaded by
  four legs that cannot resolve an optional dependency."
  (:require [clojure.test :as t]
            tools.fs.dirspec-test))

(def suites ['tools.fs.dirspec-test])

(defn -main [& _]
  (let [{:keys [fail error]} (apply t/run-tests suites)]
    (System/exit (if (pos? (+ fail error)) 1 0))))
