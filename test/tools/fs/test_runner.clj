(ns tools.fs.test-runner
  "Entry point for `clojure -M:test` and `bb test`. clz runs everything
  here except `tools.fs.host.jvm-test` (needs `java.nio.file`),
  `tools.fs.host.digest-test` (needs `tools.fs.host.digest` — not
  `.cljc`, see its own docstring) and `tools.fs.watch.driver-test`
  (needs a real thread, same fencing reason as the namespace it tests),
  plus `tools.fs.host.clz-test`, which only clz can run — through its own
  `clz test` runner directly; see `script/test-all.sh` for the exact file
  list. `tools.fs.host.clz-test` is deliberately absent from `suites`
  below for the mirror-image reason `jvm-test` is absent from clz's list:
  every assertion in it bottoms out in a clz builtin.

  test.check-based property testing (`tools.fs.oracle-runner`) is
  deliberately not in `suites`: it's a JVM-only test-scope dep (deps.edn's
  `:oracle` alias), and `bb test` shares this exact `suites` var, so it
  must never end up needing test.check on bb's classpath."
  (:require [clojure.test :as t]
            tools.fs.fs-test
            tools.fs.selector-test
            tools.fs.plan-test
            tools.fs.editor-test
            tools.fs.differ-test
            tools.fs.reconcile-test
            tools.fs.journal-test
            tools.fs.replay-test
            tools.fs.hash-test
            tools.fs.watch-test
            tools.fs.folding-test
            tools.fs.host.jvm-test
            tools.fs.host.digest-test
            tools.fs.watch.driver-test))

(def suites
  ['tools.fs.fs-test
   'tools.fs.selector-test
   'tools.fs.plan-test
   'tools.fs.editor-test
   'tools.fs.differ-test
   'tools.fs.reconcile-test
   'tools.fs.journal-test
   'tools.fs.replay-test
   'tools.fs.hash-test
   'tools.fs.watch-test
   'tools.fs.folding-test
   'tools.fs.host.jvm-test
   'tools.fs.host.digest-test
   'tools.fs.watch.driver-test])

(defn -main [& _]
  (let [{:keys [fail error]} (apply t/run-tests suites)]
    (System/exit (if (pos? (+ fail error)) 1 0))))
