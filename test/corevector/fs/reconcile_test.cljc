(ns corevector.fs.reconcile-test
  (:require [clojure.test :refer [deftest is testing]]
            [corevector.fs.plan :as plan]
            [corevector.fs.reconcile :as reconcile]))

(defn- dir-e
  ([] (dir-e nil))
  ([hash] (cond-> {:type :dir :size 0 :mtime-ms 0 :mode 0755 :nlink 1 :ino 1 :dev 1}
            hash (assoc :hash hash))))

(defn- file-e
  ([size] (file-e size nil))
  ([size hash] (cond-> {:type :file :size size :mtime-ms 0 :mode 0644 :nlink 1 :ino 1 :dev 1}
                 hash (assoc :hash hash))))

(defn- link-e [target]
  {:type :symlink :size (count target) :mtime-ms 0 :mode 0777 :nlink 1 :ino 1 :dev 1 :target target})

;; convergence assertion: simulate the returned plan against dst, compare
;; against what src (restricted to the keys the plan actually touches plus
;; anything it left alone) says should be there. Only :type/:size (+
;; :target for symlinks) — full-entry equality would fail on every
;; external-copy synthesized entry's inert :mtime-ms/:ino/:dev (see
;; plan/default-file-entry), same class of fixture bug differ_test.cljc's
;; own converges? helper is written to dodge.
(defn- essential [e]
  (when e (select-keys e (if (= :symlink (:type e)) [:type :size :target] [:type :size]))))

(defn- converges-to?
  "Every path in `expected` (a plain snapshot, e.g. `src-f` with unwanted
  paths dissoc'd out and dst-only survivors merged in) matches, on
  :type/:size/:target, what `plan` produces when simulated against `dst`.

  Also asserts the plan is already a `canonical-order` fixed point:
  `reconcile` orders its ops with `plan/schedule`, and `check`/`simulate`/
  `dry-run`/`apply!` each re-run `canonical-order` over whatever they're
  handed, so a plan that isn't one would be re-permuted downstream (see
  `plan/schedule`, art/corevector-fs#22)."
  [dst plan expected]
  (let [result (plan/simulate dst (plan/canonical-order plan))]
    (is (= (vec plan) (plan/canonical-order plan)) "canonical-order fixed point")
    (= (into {} (map (fn [[p e]] [p (essential e)])) expected)
       (into {} (map (fn [[p e]] [p (essential e)])) (select-keys result (keys expected))))))

(def ^:private src0
  (sorted-map "d" (dir-e)
              "d/a.txt" (file-e 5 "blake3:aaa")
              "d/sub" (dir-e)
              "d/sub/b.txt" (file-e 7 "blake3:bbb")))

(deftest create-missing-file-dir-and-symlink
  (let [src (assoc src0 "e" (link-e "d/a.txt"))
        dst (sorted-map)
        plan (reconcile/reconcile src dst {:src-root "/src"})]
    (is (= #{(plan/mkdir "d")
             (plan/copy "/src/d/a.txt" "d/a.txt" {:external? true :size 5 :hash "blake3:aaa"})
             (plan/mkdir "d/sub")
             (plan/copy "/src/d/sub/b.txt" "d/sub/b.txt" {:external? true :size 7 :hash "blake3:bbb"})
             (plan/symlink "e" "d/a.txt")}
           (set plan)))
    (is (= [] (reconcile/warnings plan)))
    (is (converges-to? dst plan src))))

(deftest extraneous-defaults-to-keep
  (let [dst (assoc src0 "d/only-here.txt" (file-e 3))
        plan (reconcile/reconcile src0 dst {:src-root "/src"})]
    (is (= [] plan))))

(deftest extraneous-delete-removes-dst-only-paths
  (let [dst (-> src0 (assoc "old" (dir-e)) (assoc "old/x.txt" (file-e 2)))
        plan (reconcile/reconcile src0 dst {:src-root "/src" :extraneous :delete})]
    (is (= [(plan/rm "old/x.txt") (plan/rmdir "old")] plan))))

(deftest protect-exempts-a-dst-only-path-from-deletion-even-with-extraneous-delete
  ;; "local" itself isn't a snapshot key here (no parent dir entry) — this
  ;; is deliberately just the leaf-protection mechanism in isolation; see
  ;; the namespace docstring for what happens when a protected leaf's own
  ;; ancestor dir is *also* an unprotected extraneous candidate.
  (let [dst (assoc src0 "local/keep.txt" (file-e 2))
        plan (reconcile/reconcile src0 dst {:src-root "/src" :extraneous :delete :protect ["local/**"]})]
    (is (= [] plan))))

(deftest same-ladder-skips-a-file-whose-size-and-hash-both-match
  (let [dst src0
        plan (reconcile/reconcile src0 dst {:src-root "/src"})]
    (is (= [] plan))))

(deftest same-ladder-recopies-when-hash-differs-even-if-size-matches
  (let [dst (assoc src0 "d/a.txt" (file-e 5 "blake3:different"))
        plan (reconcile/reconcile src0 dst {:src-root "/src"})]
    (is (= [(plan/rm "d/a.txt")
            (plan/copy "/src/d/a.txt" "d/a.txt" {:external? true :size 5 :hash "blake3:aaa"})]
           plan))
    (is (converges-to? dst plan src0))))

(deftest same-size-only-treats-a-hash-only-difference-as-unchanged
  (let [dst (assoc src0 "d/a.txt" (file-e 5 "blake3:different"))
        plan (reconcile/reconcile src0 dst {:src-root "/src" :same [:size]})]
    (is (= [] plan))))

(deftest same-ladder-never-treats-missing-hash-data-as-equal
  ;; dst has no :hash at all (caller never ran with-attrs there) — a
  ;; :hash-ladder request must not silently treat that as "same".
  (let [dst (update src0 "d/a.txt" dissoc :hash)
        plan (reconcile/reconcile src0 dst {:src-root "/src"})]
    (is (= [(plan/rm "d/a.txt")
            (plan/copy "/src/d/a.txt" "d/a.txt" {:external? true :size 5 :hash "blake3:aaa"})]
           plan))))

(deftest symlink-with-a-different-target-is-rm-then-recreated
  (let [src (assoc src0 "e" (link-e "d/a.txt"))
        dst (assoc src0 "e" (link-e "d/sub/b.txt"))
        plan (reconcile/reconcile src dst {:src-root "/src"})]
    (is (= [(plan/rm "e") (plan/symlink "e" "d/a.txt")] plan))))

(deftest merkle-clean-subtree-is-never-descended-into
  ;; both sides' "d/sub" carry equal :hash — an unrelated diverging child
  ;; underneath (":extra") must never be individually visited/created.
  (let [src (-> src0 (update "d/sub" assoc :hash "blake3:subhash") (assoc "d/sub/extra.txt" (file-e 1)))
        dst (update src0 "d/sub" assoc :hash "blake3:subhash")
        plan (reconcile/reconcile src dst {:src-root "/src"})]
    (is (= [] plan))))

(deftest merkle-hash-mismatch-still-walks-the-subtree
  (let [src (-> src0 (update "d/sub" assoc :hash "blake3:one") (assoc "d/sub/extra.txt" (file-e 1)))
        dst (update src0 "d/sub" assoc :hash "blake3:two")
        plan (reconcile/reconcile src dst {:src-root "/src"})]
    (is (= [(plan/copy "/src/d/sub/extra.txt" "d/sub/extra.txt" {:external? true :size 1})] plan))))

(deftest type-change-warns-and-leaves-the-path-alone
  (let [dst (assoc src0 "d/a.txt" (dir-e))
        plan (reconcile/reconcile src0 dst {:src-root "/src"})]
    (is (= [] plan))
    (is (= [{:kind :unreconciled :path "d/a.txt" :reason :type-change}]
           (reconcile/warnings plan)))))

(deftest filter-excludes-matching-src-paths-from-creation
  (let [src (assoc src0 "d/.git" (dir-e))
        dst (sorted-map)
        plan (reconcile/reconcile src dst {:src-root "/src" :filter [[:- "**/.git/**"] [:- "**/.git"] [:+ "**"]]})]
    (is (not (some #(= "d/.git" (:path %)) plan)))))

(deftest src-root-is-required
  (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error) (reconcile/reconcile src0 (sorted-map) {}))))

(deftest same-must-be-a-subset-of-size-hash
  (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error)
                (reconcile/reconcile src0 (sorted-map) {:src-root "/src" :same [:mtime-ms]}))))

;; ---------------------------------------------------------------------
;; ordering hazard regression (art/corevector-fs#6 tracking comment): a
;; modify (rm p, external copy … p) pairing must survive an unrelated
;; deeper removal elsewhere in the same plan without canonical-order
;; splitting the pair. `plan/schedule` keeps the pair adjacent, and
;; `canonical-order` only reorders adjacent same-kind ops — the deeper
;; removals stay where they were scheduled, sorted child-before-parent
;; among themselves.

(deftest modify-pairing-survives-an-unrelated-deeper-removal
  (let [dst (-> src0
                (assoc "d/a.txt" (file-e 5 "blake3:different")) ; forces rm+copy at d/a.txt (depth 1)
                (assoc "d/sub/deep" (dir-e))
                (assoc "d/sub/deep/x.txt" (file-e 1)))          ; dst-only, depth 3 — deeper removal
        plan (reconcile/reconcile src0 dst {:src-root "/src" :extraneous :delete})]
    (is (= [(plan/rm "d/a.txt")
            (plan/copy "/src/d/a.txt" "d/a.txt" {:external? true :size 5 :hash "blake3:aaa"})
            (plan/rm "d/sub/deep/x.txt")
            (plan/rmdir "d/sub/deep")]
           plan))
    (is (converges-to? dst plan src0))))
