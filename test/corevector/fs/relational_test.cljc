(ns corevector.fs.relational-test
  "Tests for the optional fs/relation companion (art/corevector-fs#7).

  Not in `corevector.fs.test-runner` — it needs corevector-relational on
  the classpath, which three of the four default legs cannot resolve. See
  `corevector.fs.relational-runner`."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.set :as set]
            [corevector.fs.relational :as rel]
            [corevector.relational]
            [corevector.fs.watch :as watch]))

(defn- dir [] {:type :dir :size 0 :mtime-ms 1 :mode 493})
(defn- file [n] {:type :file :size n :mtime-ms 1 :mode 420})

(def tree
  "Two projects; only `a` has all three of build.edn/README.md/src."
  (reduce (fn [m [k v]] (assoc m k v))
          (sorted-map)
          [["a" (dir)]
           ["a/build.edn" (file 10)]
           ["a/README.md" (file 20)]
           ["a/src" (dir)]
           ["b" (dir)]
           ["b/build.edn" (file 30)]
           ["b/src" (dir)]]))

;; ---------------------------------------------------------------------
;; relation

(deftest every-tuple-has-the-full-header
  (let [r (rel/relation tree)]
    (is (= 7 (count r)))
    (is (= #{(set rel/header)} (into #{} (map (comp set keys)) r))
        "a uniform header is what divide/join/project derive their own
        headers from — one ragged tuple silently changes the question")))

(deftest paths-are-split-into-parent-name-and-depth
  (let [by-path (into {} (map (juxt :path identity)) (rel/relation tree))]
    (is (= {:parent "a" :name "README.md" :depth 2}
           (select-keys (get by-path "a/README.md") [:parent :name :depth])))
    (is (= {:parent "" :name "a" :depth 1}
           (select-keys (get by-path "a") [:parent :name :depth]))
        "a top-level entry's parent is the root, so the root answers
        contains-all like any other directory")))

(deftest entry-attributes-carry-through-and-absent-ones-are-nil
  (let [by-path (into {} (map (juxt :path identity)) (rel/relation tree))]
    (is (= 20 (:size (get by-path "a/README.md"))))
    (is (nil? (:hash (get by-path "a/README.md")))
        "no :attrs? pass ran, but the key is still present")
    (is (nil? (:target (get by-path "a"))))))

(deftest an-empty-snapshot-is-an-empty-relation
  (is (= #{} (rel/relation (sorted-map)))))

;; ---------------------------------------------------------------------
;; division

(deftest contains-all-is-relational-division
  (let [r (rel/relation tree)]
    (is (= #{"a"} (rel/contains-all r ["build.edn" "README.md"])))
    (is (= #{"a" "b"} (rel/contains-all r ["build.edn" "src"])))
    (is (= #{} (rel/contains-all r ["build.edn" "nope"])))))

(deftest one-name-is-still-division-not-a-filter
  (is (= #{"a" "b"} (rel/contains-all (rel/relation tree) ["build.edn"]))))

(deftest containing-all-of-nothing-is-every-directory
  (testing "the mathematically correct answer, and the one divide itself
  refuses to give — it throws on an empty divisor"
    (is (= #{"" "a" "b"} (rel/contains-all (rel/relation tree) [])))))

(deftest division-needs-the-projection-contains-all-does-internally
  (testing "the trap this function exists to close: dividing the full
  header asks for (parent, size, mtime, mode, ...) combinations shared by
  every name, which is empty — an answer that looks legitimate"
    (let [r (rel/relation tree)
          divisor #{{:name "build.edn"} {:name "README.md"}}]
      (is (= #{} (corevector.relational/divide r divisor)))
      (is (= #{"a"} (rel/contains-all r ["build.edn" "README.md"]))))))

;; ---------------------------------------------------------------------
;; delta -> Z-set

(defn- delta [old new] (watch/diff old new))

(deftest entered-is-plus-one-and-exited-is-minus-one
  (let [new-tree (assoc tree "a/extra.txt" (file 5))
        z (rel/delta->zset (delta tree new-tree))]
    (is (= 1 (count z)))
    (is (= [1] (vals z)))
    (is (= "a/extra.txt" (:path (first (keys z)))))
    (is (= {-1 1} (frequencies (vals (rel/delta->zset (delta new-tree tree)))))
        "the same edit in reverse is the same tuple at weight -1")))

(deftest changed-is-a-minus-one-plus-one-pair
  (let [new-tree (assoc tree "a/README.md" (file 21))
        z (rel/delta->zset (delta tree new-tree))]
    (is (= 2 (count z)))
    (is (= #{-1 1} (set (vals z))))
    (is (= #{20 21} (into #{} (map :size) (keys z))))))

(deftest a-change-the-header-cannot-see-cancels-to-nothing
  (testing "the property that makes an IVM view trustworthy: weights sum,
  so a -1/+1 pair on one tuple is dropped rather than churning the view"
    (let [;; :ino is not in the header, so this entry differs for the
          ;; watcher's :same ladder only if :same names it — and even then
          ;; the tuples are identical.
          old (assoc tree "a/README.md" (assoc (file 20) :ino 1))
          new (assoc tree "a/README.md" (assoc (file 20) :ino 2))
          d (watch/diff old new {:same [:type :size :ino]})]
      (is (seq (:changed d)) "the watcher did report a change")
      (is (= {} (rel/delta->zset d)) "the relation sees nothing"))))

(deftest an-empty-delta-is-an-empty-zset
  (is (= {} (rel/delta->zset (delta tree tree)))))

(deftest integrate-applies-a-zset-to-a-relation
  (let [new-tree (assoc tree "a/extra.txt" (file 5))
        z (rel/delta->zset (delta tree new-tree))]
    (is (= (rel/relation new-tree) (rel/integrate (rel/relation tree) z)))
    (is (= (rel/relation tree)
           (rel/integrate (rel/relation new-tree)
                          (rel/delta->zset (delta new-tree tree)))))))

;; ---------------------------------------------------------------------
;; live views

(defn- recompute [snap spec] (:rel (rel/view snap spec)))

(deftest a-stepped-view-equals-a-recomputed-one
  (testing "the only property that makes incremental maintenance worth
  trusting: after every single edit, stepped == recomputed from scratch"
    (let [spec {:select #(= :file (:type %)) :project [:parent :name]}
          edits [(fn [t] (assoc t "a/new.log" (file 1)))
                 (fn [t] (assoc t "a/README.md" (file 99)))
                 (fn [t] (dissoc t "a/build.edn"))
                 (fn [t] (assoc t "c" (dir)))
                 (fn [t] (assoc t "c/only.txt" (file 2)))
                 (fn [t] (dissoc t "c/only.txt" ))]]
      (loop [snap tree, v (rel/view tree spec), [e & more] edits, n 0]
        (when e
          (let [snap' (e snap)
                [v' _] (rel/step v (watch/diff snap snap'))]
            (is (= (recompute snap' spec) (:rel v'))
                (str "step " n))
            (is (= (rel/relation snap') (:base v'))
                (str "base relation in step " n))
            (recur snap' v' more (inc n))))))))

(deftest a-poll-a-view-cannot-see-leaves-it-untouched
  (testing "a size-only edit under a [:parent :name] projection: the
  delta-project weights cancel and the view delta is empty"
    (let [spec {:project [:parent :name]}
          v (rel/view tree spec)
          [v' dz] (rel/step v (watch/diff tree (assoc tree "a/README.md" (file 99))))]
      (is (= {} dz))
      (is (= (:rel v) (:rel v')))
      (is (not= (:base v) (:base v')) "the base relation still moved"))))

(deftest a-select-only-view-tracks-its-predicate
  (let [spec {:select #(= :dir (:type %))}
        v (rel/view tree spec)
        [v1 dz1] (rel/step v (watch/diff tree (assoc tree "a/x.txt" (file 1))))
        [_ dz2] (rel/step v1 (watch/diff (assoc tree "a/x.txt" (file 1))
                                         (assoc tree "a/x.txt" (file 1) "d" (dir))))]
    (is (= {} dz1) "a new file is invisible to a dirs-only view")
    (is (= [1] (vals dz2)))
    (is (= #{"a" "a/src" "b" "b/src"} (into #{} (map :path) (:rel v))))))

(deftest a-view-with-no-spec-is-the-whole-relation
  (let [v (rel/view tree {})
        [v' dz] (rel/step v (watch/diff tree (assoc tree "z.txt" (file 1))))]
    (is (= (rel/relation tree) (:rel v)))
    (is (= 1 (count dz)))
    (is (= (rel/relation (assoc tree "z.txt" (file 1))) (:rel v')))))

(deftest project-is-set-project
  (is (= (set/project (rel/relation tree) [:parent :name])
         (rel/project (rel/relation tree) [:parent :name]))))
