;; clz leg for the optional dirspec suite (art/clj-tools-fs#7). A script
;; rather than `clz test` for the reason script/clz-relational.clj gives:
;; `clz test` ignores -L and cannot see a sibling checkout (art/clz#328).
(require 'clojure.test 'tools.fs.dirspec-test)
(let [{:keys [fail error]} (clojure.test/run-tests 'tools.fs.dirspec-test)]
  (when (pos? (+ fail error))
    (throw (ex-info "clz: dirspec suite failed" {:fail fail :error error}))))
