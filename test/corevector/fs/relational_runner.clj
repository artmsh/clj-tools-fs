(ns corevector.fs.relational-runner
  "Entry point for the optional-dependency suite: `clojure -M:relational`,
  `bb relational`, and the clz leg in `script/test-all.sh`.

  Separate from `corevector.fs.test-runner` on purpose, and the reason is
  the same one that gave `:oracle` its own runner: the shared runner is
  loaded by four legs, one of which (bb) has no dependency resolution and
  one of which (clz) has none at all. A suite that needs
  corevector-relational on the classpath cannot be required from there
  without making every leg fail on a checkout that doesn't have the
  sibling library. Here it is opt-in, and `script/test-all.sh` skips this
  leg rather than failing when the sibling is absent."
  (:require [clojure.test :as t]
            corevector.fs.relational-test))

(def suites ['corevector.fs.relational-test])

(defn -main [& _]
  (let [{:keys [fail error]} (apply t/run-tests suites)]
    (System/exit (if (pos? (+ fail error)) 1 0))))
