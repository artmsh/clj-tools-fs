(ns corevector.fs.test-runner
  "Entry point for `clojure -M:test` and `bb test`. clz runs the portable
  namespaces (everything here except `corevector.fs.host.jvm-test`, which
  needs a real JVM `Host`; `corevector.fs.host.digest-test`, which needs
  `corevector.fs.host.digest` — not `.cljc`, see its own docstring; and
  `corevector.fs.watch.driver-test`, which needs a real thread, same
  fencing reason as the namespace it tests) through its own `clz test`
  runner directly — see `script/test-all.sh`
  for the exact file list.

  test.check-based property testing (`corevector.fs.oracle-runner`) is
  deliberately not in `suites`: it's a JVM-only test-scope dep (deps.edn's
  `:oracle` alias), and `bb test` shares this exact `suites` var, so it
  must never end up needing test.check on bb's classpath."
  (:require [clojure.test :as t]
            corevector.fs.fs-test
            corevector.fs.selector-test
            corevector.fs.plan-test
            corevector.fs.editor-test
            corevector.fs.differ-test
            corevector.fs.reconcile-test
            corevector.fs.journal-test
            corevector.fs.replay-test
            corevector.fs.hash-test
            corevector.fs.watch-test
            corevector.fs.folding-test
            corevector.fs.host.jvm-test
            corevector.fs.host.digest-test
            corevector.fs.watch.driver-test))

(def suites
  ['corevector.fs.fs-test
   'corevector.fs.selector-test
   'corevector.fs.plan-test
   'corevector.fs.editor-test
   'corevector.fs.differ-test
   'corevector.fs.reconcile-test
   'corevector.fs.journal-test
   'corevector.fs.replay-test
   'corevector.fs.hash-test
   'corevector.fs.watch-test
   'corevector.fs.folding-test
   'corevector.fs.host.jvm-test
   'corevector.fs.host.digest-test
   'corevector.fs.watch.driver-test])

(defn -main [& _]
  (let [{:keys [fail error]} (apply t/run-tests suites)]
    (System/exit (if (pos? (+ fail error)) 1 0))))
