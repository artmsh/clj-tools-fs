(ns corevector.fs.plan-test
  (:require [clojure.test :refer [deftest is testing]]
            [corevector.fs.plan :as plan]))

(defn- dir-e [] {:type :dir :size 0 :mtime-ms 0 :mode 0755 :nlink 1 :ino 1 :dev 1})
(defn- file-e [size] {:type :file :size size :mtime-ms 0 :mode 0644 :nlink 1 :ino 1 :dev 1})

(def ^:private snap0
  (sorted-map "d" (dir-e) "d/f.txt" (file-e 5)))

(deftest op-constructors-shape
  (doseq [op [(plan/mkdir "x") (plan/mv "a" "b") (plan/copy "a" "b")
              (plan/write "a" "hi") (plan/rm "a") (plan/rmdir "a")
              (plan/chmod "a" 0644) (plan/utimes "a" 0) (plan/symlink "a" "b")]]
    (is (= #{:op :pre :crash :recover} (set (keys (select-keys op [:op :pre :crash :recover])))))
    (is (= :atomic (:crash op)))
    (is (= :reconverge (:recover op)))
    (is (vector? (:pre op)))
    (is (every? #(= :stat (:provenance %)) (:pre op)))))

(deftest canonical-order-mkdir-ascending
  (let [ops [(plan/mkdir "a/b/c") (plan/mkdir "a") (plan/mkdir "a/b")]
        ordered (plan/canonical-order ops)]
    (is (= ["a" "a/b" "a/b/c"] (mapv :path ordered)))))

(deftest canonical-order-removals-descending
  (let [ops [(plan/rmdir "a") (plan/rm "a/b/c") (plan/rmdir "a/b")]
        ordered (plan/canonical-order ops)]
    (is (= ["a/b/c" "a/b" "a"] (mapv :path ordered)))))

(deftest canonical-order-preserves-other-slots
  (let [w (plan/write "z" "hi")
        ops [(plan/mkdir "a/b") (plan/mkdir "a") w (plan/rmdir "y") (plan/rmdir "y/x")]
        ordered (plan/canonical-order ops)]
    ;; `w` never moves off its original slot (index 2), regardless of how
    ;; the mkdir/rmdir groups around it get reordered.
    (is (= w (nth ordered 2)))))

(deftest check-precondition-conflicts
  (let [{:keys [ok? conflicts]} (plan/check snap0 [(plan/mkdir "d") (plan/rm "missing")])]
    (is (not ok?))
    (is (= 2 (count conflicts)))
    (is (every? #(= :precondition (:conflict %)) conflicts))))

(deftest check-complete-scan-not-first-conflict-only
  ;; both ops are independently invalid; check must surface both, not stop
  ;; at the first.
  (let [{:keys [conflicts]} (plan/check snap0 [(plan/rmdir "d") (plan/rm "d")])]
    (is (= 2 (count conflicts)))))

(deftest check-case-collision
  (is (:ok? (plan/check (sorted-map) [(plan/mkdir "Foo") (plan/mkdir "foo")])))
  (let [{:keys [ok? conflicts]} (plan/check (sorted-map) [(plan/mkdir "Foo") (plan/mkdir "foo")]
                                             {:case-mode :ascii})]
    (is (not ok?))
    (is (some #(= :case-collision (:conflict %)) conflicts))))

(deftest check-empty-dir-precondition
  (is (not (:ok? (plan/check snap0 [(plan/rmdir "d")]))))
  (is (:ok? (plan/check snap0 [(plan/rm "d/f.txt") (plan/rmdir "d")]))))

(deftest check-mv-copy-reject-missing-destination-parent
  ;; regression: mv/copy's :pre used to omit a parent-dir clause on `to`,
  ;; so a destination under a nonexistent directory passed `check` and
  ;; blew up as a raw host exception inside `apply!` instead of aborting.
  (is (not (:ok? (plan/check snap0 [(plan/mv "d/f.txt" "nope/f.txt")]))))
  (is (not (:ok? (plan/check snap0 [(plan/copy "d/f.txt" "nope/f.txt")]))))
  (is (:ok? (plan/check snap0 [(plan/mv "d/f.txt" "f2.txt")]))))

(deftest simulate-mkdir-write-rm
  (let [s (plan/simulate snap0 [(plan/mkdir "d/sub") (plan/write "d/sub/g.txt" "hello") (plan/rm "d/f.txt")])]
    (is (= :dir (:type (get s "d/sub"))))
    (is (= 5 (:size (get s "d/sub/g.txt"))))
    (is (not (contains? s "d/f.txt")))))

(deftest simulate-mv-is-prefix-rewrite
  (let [s (plan/simulate snap0 [(plan/mv "d" "d2")])]
    (is (not (contains? s "d")))
    (is (not (contains? s "d/f.txt")))
    (is (contains? s "d2"))
    (is (contains? s "d2/f.txt"))
    (is (= (get snap0 "d/f.txt") (get s "d2/f.txt")))))

(deftest simulate-copy-preserves-source
  (let [s (plan/simulate snap0 [(plan/copy "d/f.txt" "d/f2.txt")])]
    (is (contains? s "d/f.txt"))
    (is (= (:size (get s "d/f.txt")) (:size (get s "d/f2.txt"))))))

(deftest copy-external-drops-the-from-clause-and-carries-size
  (let [op (plan/copy "/Volumes/src/notes/a.txt" "notes/a.txt" {:external? true :size 5 :hash "blake3:aaa"})]
    (is (:external? op))
    (is (= 5 (:size op)))
    (is (= "blake3:aaa" (:hash op)))
    ;; only :to's :absent clause (plus its parent-dir clause) — no :from
    ;; clause at all, since :from isn't a path inside this plan's own root.
    (is (= [{:path "notes/a.txt" :kind :absent :provenance :stat}
            {:path "notes" :kind :dir :provenance :stat}]
           (:pre op)))))

(deftest copy-external-requires-size
  (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error)
                (plan/copy "/abs/a.txt" "b.txt" {:external? true}))))

(deftest copy-non-external-pre-unchanged
  (is (= [{:path "a" :kind :non-dir :provenance :stat}
          {:path "b" :kind :absent :provenance :stat}]
         (:pre (plan/copy "a" "b")))))

(deftest simulate-copy-external-synthesizes-entry-from-size
  (let [s (plan/simulate snap0 [(plan/copy "/Volumes/src/notes/a.txt" "notes/a.txt" {:external? true :size 42})])]
    (is (= {:type :file :size 42 :mtime-ms 0 :mode 0644 :nlink 1 :ino -1 :dev -1}
           (get s "notes/a.txt")))))

(deftest simulate-chmod-and-utimes-update-fields-in-place
  (let [s (plan/simulate snap0 [(plan/chmod "d/f.txt" 0600) (plan/utimes "d/f.txt" 999)])]
    (is (= 0600 (:mode (get s "d/f.txt"))))
    (is (= 999 (:mtime-ms (get s "d/f.txt"))))
    ;; only the targeted fields move — :size/:type untouched
    (is (= 5 (:size (get s "d/f.txt"))))
    (is (= :file (:type (get s "d/f.txt"))))))

(deftest simulate-symlink-creates-entry-with-verbatim-target
  (let [s (plan/simulate snap0 [(plan/symlink "link" "../nowhere")])]
    (is (= :symlink (:type (get s "link"))))
    (is (= "../nowhere" (:target (get s "link"))))))

(deftest check-chmod-utimes-reject-absent-path
  (is (not (:ok? (plan/check snap0 [(plan/chmod "missing" 0644)]))))
  (is (not (:ok? (plan/check snap0 [(plan/utimes "missing" 0)]))))
  (is (:ok? (plan/check snap0 [(plan/chmod "d/f.txt" 0600)]))))

(deftest check-symlink-target-is-never-validated
  ;; a dangling target is legal — no :pre clause on it at all, unlike
  ;; mv/copy's `to`.
  (is (:ok? (plan/check snap0 [(plan/symlink "link" "nowhere/at/all")])))
  (is (not (:ok? (plan/check snap0 [(plan/symlink "d" "x")])))) ; :path must be absent
  (is (not (:ok? (plan/check snap0 [(plan/symlink "nope/link" "x")]))))) ; parent must exist

;; ---------------------------------------------------------------------
;; rm :verify :bytes / :hash-provenance clauses (art/corevector-fs#5,
;; slice 3/3 of hash attrs, charter decision 7)

(deftest rm-verify-bytes-adds-a-hash-provenance-clause
  (let [op (plan/rm "d/f.txt" {:verify :bytes :hash "blake3:abc123"})]
    (is (= [{:path "d/f.txt" :kind :non-dir :provenance :stat}
            {:path "d/f.txt" :kind :hash :provenance :hash :hash "blake3:abc123"}]
           (:pre op)))))

(deftest rm-without-verify-has-only-the-stat-clause
  (is (= [{:path "a" :kind :non-dir :provenance :stat}] (:pre (plan/rm "a")))))

(deftest rm-rejects-unsupported-verify
  (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error)
               (plan/rm "a" {:verify :checksum :hash "blake3:abc"}))))

(deftest rm-verify-bytes-requires-hash
  (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error)
               (plan/rm "a" {:verify :bytes}))))

(deftest check-hash-clause-holds-only-when-snapshot-entry-carries-a-matching-hash
  (let [snap-with-hash (assoc-in snap0 ["d/f.txt" :hash] "blake3:abc123")
        matching (plan/rm "d/f.txt" {:verify :bytes :hash "blake3:abc123"})
        mismatched (plan/rm "d/f.txt" {:verify :bytes :hash "blake3:different"})]
    (is (:ok? (plan/check snap-with-hash [matching])))
    (is (not (:ok? (plan/check snap-with-hash [mismatched]))))
    ;; conservative: an un-enriched snapshot entry has no :hash to compare
    ;; against at all, so the clause fails rather than vacuously passing.
    (is (not (:ok? (plan/check snap0 [matching]))))))

(deftest fuse-collapses-a-two-hop-mv-chain
  (let [fused (plan/fuse [(plan/mv "d/f.txt" "d/g.txt") (plan/mv "d/g.txt" "d/h.txt")])]
    (is (= [(plan/mv "d/f.txt" "d/h.txt")] fused))))

(deftest fuse-collapses-a-three-hop-mv-chain
  (let [fused (plan/fuse [(plan/mv "a" "b") (plan/mv "b" "c") (plan/mv "c" "d")])]
    (is (= [(plan/mv "a" "d")] fused))))

(deftest fuse-fuses-across-an-unrelated-op-in-between
  ;; the fused op takes op-i's earliest slot; the commuted between-op
  ;; shifts to right after it — either order is simulate-equivalent here
  ;; (mkdir "elsewhere" shares no subtree with d/f.txt, d/g.txt, d/h.txt),
  ;; this pins down which one `fuse` actually produces.
  (let [fused (plan/fuse [(plan/mv "d/f.txt" "d/g.txt") (plan/mkdir "elsewhere")
                           (plan/mv "d/g.txt" "d/h.txt")])]
    (is (= [(plan/mv "d/f.txt" "d/h.txt") (plan/mkdir "elsewhere")] fused))))

(deftest fuse-does-not-fuse-across-an-op-touching-the-intermediate-path
  ;; something between the two mv's writes under "d/g.txt" — collapsing
  ;; past it would silently drop that write's dependency on g.txt existing.
  (let [ops [(plan/mv "d/f.txt" "d/g.txt") (plan/chmod "d/g.txt" 0600) (plan/mv "d/g.txt" "d/h.txt")]]
    (is (= ops (plan/fuse ops)))))

(deftest fuse-does-not-fuse-across-an-op-touching-the-final-destination
  (let [ops [(plan/mv "d/f.txt" "d/g.txt") (plan/mkdir "d/h.txt") (plan/mv "d/g.txt" "d/h.txt/nope")]]
    (is (= ops (plan/fuse ops)))))

(deftest fuse-drops-a-round-trip-mv-chain-entirely
  (let [fused (plan/fuse [(plan/mv "d/f.txt" "tmp") (plan/mv "tmp" "d/f.txt")])]
    (is (= [] fused))))

(deftest fuse-eliminates-a-redundant-duplicate-mkdir
  (let [fused (plan/fuse [(plan/mkdir "x") (plan/write "x/a.txt" "hi") (plan/mkdir "x")])]
    (is (= [(plan/mkdir "x") (plan/write "x/a.txt" "hi")] fused))))

(deftest fuse-keeps-a-mkdir-that-follows-a-removal-of-the-same-path
  (let [ops [(plan/mkdir "x") (plan/rmdir "x") (plan/mkdir "x")]]
    (is (= ops (plan/fuse ops)))))

(deftest fuse-never-collapses-two-writes-to-the-same-path
  ;; charter decision 6: two writes to one path is a conflict, never
  ;; last-wins — fuse must leave both in place for `check` to catch.
  (let [ops [(plan/write "new.txt" "a") (plan/write "new.txt" "b")]]
    (is (= ops (plan/fuse ops)))
    (is (not (:ok? (plan/check snap0 ops))))))

(deftest fuse-never-collapses-two-copies-to-the-same-destination
  (let [ops [(plan/copy "d/f.txt" "new.txt") (plan/copy "d/f.txt" "new.txt")]]
    (is (= ops (plan/fuse ops)))
    (is (not (:ok? (plan/check snap0 ops))))))

(deftest fuse-on-empty-or-single-op-plan-is-a-no-op
  (is (= [] (plan/fuse [])))
  (let [op (plan/mkdir "x")]
    (is (= [op] (plan/fuse [op])))))

(deftest fuse-is-equivalent-to-the-unfused-plan-under-simulate
  (doseq [ops [[(plan/mv "d/f.txt" "d/g.txt") (plan/mv "d/g.txt" "d/h.txt")]
               [(plan/mkdir "x") (plan/mkdir "y") (plan/mkdir "x")]
               [(plan/mv "d/f.txt" "tmp") (plan/mv "tmp" "d/f.txt")]]]
    (is (= (plan/simulate snap0 ops) (plan/simulate snap0 (plan/fuse ops))) (str ops))))

(deftest dry-run-itemizes-in-canonical-order-with-conflicts
  (let [{:keys [ok? items]} (plan/dry-run snap0 [(plan/mkdir "d") (plan/write "d/f.txt" "x")])]
    (is (not ok?))
    (is (= 2 (count items)))
    (is (some :conflicts items))))
