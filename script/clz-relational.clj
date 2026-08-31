;; clz leg for the optional fs/relation suite (art/corevector-fs#7).
;;
;; A script, not `clz test`, and that is deliberate: `clz test` ignores
;; `-L` and resolves requires from the current working directory only
;; (art/clz#328), so it cannot see the sibling corevector-relational
;; checkout no matter how it is passed. Script mode honours `-L`, so the
;; suite is required and run by hand here. Worse, `clz test` reports a
;; namespace it failed to load as `Ran 0 tests ... 0 failures` and exits
;; 0, which is why the leg in script/test-all.sh checks the test count
;; and not just the status.
(require 'clojure.test 'corevector.fs.relational-test)
(let [{:keys [fail error]} (clojure.test/run-tests 'corevector.fs.relational-test)]
  (when (pos? (+ fail error))
    (throw (ex-info "clz: fs/relation suite failed" {:fail fail :error error}))))
