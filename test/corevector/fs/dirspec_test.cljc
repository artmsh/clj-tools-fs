(ns corevector.fs.dirspec-test
  "Tests for the optional dirspec companion (art/corevector-fs#7). Not in
  `corevector.fs.test-runner` — it needs corevector-parsers on the
  classpath. See `corevector.fs.dirspec-runner`."
  (:require [clojure.test :refer [deftest is testing]]
            [corevector.fs.dirspec :as ds]))

(defn- dir [] {:type :dir :size 0 :mtime-ms 1 :mode 493})
(defn- file [n] {:type :file :size n :mtime-ms 1 :mode 420})

(defn- snap [& kvs]
  (reduce (fn [m [k v]] (assoc m k v)) (sorted-map) (partition 2 kvs)))

(def project
  (snap "README.md" (file 1)
        "deps.edn" (file 2)
        "src" (dir)
        "src/core.clj" (file 3)
        "src/util.clj" (file 4)))

(def project-spec
  {:entries [:cat
             [:file "README.md"]
             [:file "deps.edn"]
             [:dir "src" {:entries [:+ [:file "*.clj"]]}]]})

;; ---------------------------------------------------------------------
;; conform

(deftest a-conformant-tree-conforms
  (let [r (ds/conform project project-spec)]
    (is (:ok? r))
    (is (= {} (:errors r)))
    (is (ds/valid? project project-spec))))

(deftest bindings-say-which-entry-satisfied-which-matcher
  (testing "the co-walk of spec and derivation tree — without it there is
  no way to know which entry [:dir \"src\" ...] matched, and so no way to
  recurse into it"
    (let [r (ds/conform project project-spec)]
      (is (= [{:name "README.md" :matcher [:file "README.md"] :type :file}
              {:name "deps.edn" :matcher [:file "deps.edn"] :type :file}
              {:name "src" :matcher [:dir "src" {:entries [:+ [:file "*.clj"]]}] :type :dir}]
             (get (:bindings r) "")))
      (is (= ["core.clj" "util.clj"] (mapv :name (get (:bindings r) "src")))))))

(deftest entries-are-matched-in-sorted-name-order
  (testing "the one order every host agrees on, so a spec means the same
  thing everywhere"
    (is (:ok? (ds/conform (snap "a" (file 1) "b" (file 1))
                          {:entries [:cat [:file "a"] [:file "b"]]})))
    (is (not (:ok? (ds/conform (snap "a" (file 1) "b" (file 1))
                               {:entries [:cat [:file "b"] [:file "a"]]}))))))

(deftest an-extra-entry-is-a-violation
  (let [r (ds/conform (assoc project "extra.txt" (file 9)) project-spec)]
    (is (not (:ok? r)))
    (is (= :no-match (:reason (get (:errors r) ""))))
    (is (contains? (set (:entries (get (:errors r) ""))) "extra.txt"))))

(deftest a-missing-required-entry-is-a-violation
  (let [r (ds/conform (dissoc project "deps.edn") project-spec)]
    (is (not (:ok? r)))
    (is (= #{""} (set (keys (:errors r)))))))

(deftest arity-is-what-a-regex-buys-over-a-bag-of-predicates
  (testing "two deps.edn-shaped files is exactly the case a predicate
  list cannot rule out"
    (let [s {:entries [:cat [:file "*.edn"]]}]
      (is (:ok? (ds/conform (snap "a.edn" (file 1)) s)))
      (is (not (:ok? (ds/conform (snap "a.edn" (file 1) "b.edn" (file 1)) s)))))))

(deftest optional-and-repeated-forms
  (let [s {:entries [:cat [:? [:file "README.md"]] [:* [:file "*.clj"]]]}]
    (is (:ok? (ds/conform (snap) s)) "zero of everything")
    (is (:ok? (ds/conform (snap "README.md" (file 1)) s)))
    (is (:ok? (ds/conform (snap "a.clj" (file 1) "b.clj" (file 1)) s)))
    (is (:ok? (ds/conform (snap "README.md" (file 1) "a.clj" (file 1)) s)))
    (is (not (:ok? (ds/conform (snap "README.md" (file 1) "README.md.bak" (file 1)) s))))))

(deftest alternation
  (let [s {:entries [:alt [:file "deps.edn"] [:file "project.clj"]]}]
    (is (:ok? (ds/conform (snap "deps.edn" (file 1)) s)))
    (is (:ok? (ds/conform (snap "project.clj" (file 1)) s)))
    (is (not (:ok? (ds/conform (snap "deps.edn" (file 1) "project.clj" (file 1)) s))))))

(deftest symlinks-are-matched-by-their-own-tag
  (let [s (snap "link" {:type :symlink :size 1 :mtime-ms 1 :mode 511 :target "x"})]
    (is (:ok? (ds/conform s {:entries [:cat [:symlink "*"]]})))
    (is (not (:ok? (ds/conform s {:entries [:cat [:file "*"]]}))))
    (is (:ok? (ds/conform s {:entries [:cat [:entry "*"]]})))))

(deftest a-type-mismatch-is-a-violation-not-a-near-miss
  (is (not (:ok? (ds/conform (snap "src" (file 1)) {:entries [:cat [:dir "src"]]}))))
  (is (:ok? (ds/conform (snap "src" (dir)) {:entries [:cat [:dir "src"]]})))
  (is (:ok? (ds/conform (snap "src" (dir)) {:entries [:cat [:entry "src"]]}))
      ":entry matches any type"))

(deftest a-failing-directory-is-not-recursed-into
  (testing "bindings under a violation would be guesses"
    (let [r (ds/conform (assoc project "extra.txt" (file 1)) project-spec)]
      (is (not (contains? (:bindings r) "src")))
      (is (= [""] (keys (:errors r)))))))

(deftest a-subdirectory-violation-is-reported-at-its-own-path
  (testing "the error tree is keyed by the same paths the snapshot is"
    (let [r (ds/conform (assoc project "src/notes.txt" (file 1)) project-spec)]
      (is (not (:ok? r)))
      (is (= ["src"] (keys (:errors r))))
      (is (contains? (:bindings r) "") "the root still conformed"))))

(deftest a-root-that-is-not-a-directory
  (let [r (ds/conform (snap "x" (file 1)) {:entries [:cat]} "x")]
    (is (= :not-a-directory (:reason (get (:errors r) "x")))))
  (let [r (ds/conform (snap) {:entries [:cat]} "nope")]
    (is (= :missing-directory (:reason (get (:errors r) "nope"))))))

(deftest an-empty-spec-matches-only-an-empty-directory
  (is (:ok? (ds/conform (snap) {:entries [:cat]})))
  (is (not (:ok? (ds/conform (snap "a" (file 1)) {:entries [:cat]})))))

;; --- conform never throws ---

(deftest an-invalid-spec-is-an-error-value-not-an-exception
  (let [r (ds/conform project {:entries [:bogus [:file "x"]]})]
    (is (not (:ok? r)))
    (is (= :invalid-spec (:reason (get (:errors r) ""))))))

(deftest a-non-vector-spec-form-is-an-error-value-too
  (let [r (ds/conform project {:entries "README.md"})]
    (is (not (:ok? r)))
    (is (= :invalid-spec (:reason (get (:errors r) ""))))))

(deftest the-engines-state-limit-is-an-error-value
  (testing "a big directory can exhaust the derivative pool; the caller
  asked a question and gets an answer, not a stack trace"
    (let [big (reduce (fn [m i] (assoc m (str "f" i ".clj") (file 1)))
                      (sorted-map)
                      (range 40))
          r (ds/conform big {:entries [:* [:file "*.clj"]]} "" {:max-states 2})]
      (is (not (:ok? r)))
      (is (= :corevector.parsers.derivative/state-limit-exceeded
             (:reason (get (:errors r) "")))))))

;; ---------------------------------------------------------------------
;; materialize

(deftest materialize-scaffolds-what-the-spec-requires
  (let [plan (ds/materialize project-spec)]
    (is (= #{"README.md" "deps.edn" "src"} (set (map :path plan)))
        "the two literal files and the directory")
    (is (= [:non-literal-glob :repetition] (mapv :reason (ds/notes plan)))
        "and nothing inside src: *.clj names a set, and picking a member
        of it is the caller's decision, not this namespace's — the [:+ ...]
        contributes both notes, one per occurrence it declined to invent")))

(deftest materialize-returns-a-plan-and-touches-nothing
  (let [plan (ds/materialize {:entries [:cat [:dir "a"] [:file "b"]]})]
    (is (= [:mkdir :write] (mapv :op plan)))
    (is (= ["a" "b"] (mapv :path plan)))))

(defn- build [plan]
  (reduce (fn [m op]
            (assoc m (:path op) (if (= :mkdir (:op op)) (dir) (file 0))))
          (sorted-map)
          plan))

(deftest a-materialized-skeleton-conforms-whenever-every-glob-is-a-name
  (testing ":non-literal-glob is the only note that means the skeleton
  will not conform — optional, repeated and alternative parts are all
  handled in a way the spec accepts"
    ;; Spec order is sorted-name order, as everywhere else in dirspec —
    ;; a skeleton can only conform if the names the spec asks for happen
    ;; to sort the way it lists them. That is the spec author's job, not
    ;; `materialize`'s.
    (let [spec {:entries [:cat [:? [:file "README.md"]]
                               [:file "deps.edn"]
                               [:* [:file "extra"]]
                               [:alt [:file "m"] [:file "n"]]
                               [:dir "src" {:entries [:+ [:file "core.clj"]]}]]}
          plan (ds/materialize spec)]
      (is (not (contains? (set (map :reason (ds/notes plan))) :non-literal-glob)))
      (is (:ok? (ds/conform (build plan) spec))))))

(deftest a-materialized-skeleton-conforms-when-the-spec-is-literal
  (let [spec {:entries [:cat [:file "deps.edn"]
                             [:dir "src" {:entries [:cat [:file "core.clj"]]}]]}
        plan (ds/materialize spec)
        built (reduce (fn [m op]
                        (assoc m (:path op) (if (= :mkdir (:op op)) (dir) (file 0))))
                      (sorted-map)
                      plan)]
    (is (= [] (ds/notes plan)))
    (is (:ok? (ds/conform built spec)))))

(deftest materialize-records-what-it-declined-to-invent
  (let [plan (ds/materialize {:entries [:cat [:file "deps.edn"]
                                             [:? [:file "README.md"]]
                                             [:* [:file "*.clj"]]
                                             [:alt [:file "a"] [:file "b"]]
                                             [:file "*.edn"]]})]
    (is (= ["deps.edn" "a"] (mapv :path plan))
        "the alternation is built — it is required, not optional")
    (is (= #{:optional :repetition :alternation :non-literal-glob}
           (set (map :reason (ds/notes plan)))))
    (is (= #{:chose-left}
           (set (map :kind (filter #(= :alternation (:reason %)) (ds/notes plan)))))
        "and the branch it picked is recorded, not hidden")))

(deftest an-alternation-picks-the-left-branch
  (testing "matching the derivative engine's own tie-break"
    (is (= ["a"] (mapv :path (ds/materialize {:entries [:alt [:file "a"] [:file "b"]]}))))))

(deftest materialize-roots-anywhere
  (is (= ["sub/a"] (mapv :path (ds/materialize {:entries [:cat [:dir "a"]]} "sub")))))

(deftest materialize-throws-on-a-spec-the-caller-wrote-wrong
  (testing "unlike conform, which is asked about someone else's tree"
    (is (thrown? Exception (ds/materialize {:entries [:bogus]})))))
