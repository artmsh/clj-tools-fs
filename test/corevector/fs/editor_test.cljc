(ns corevector.fs.editor-test
  (:require [clojure.test :refer [deftest is testing]]
            [corevector.fs.editor :as editor]))

(defn- dir-e [] {:type :dir :size 0 :mtime-ms 0 :mode 0755 :nlink 1 :ino 1 :dev 1})
(defn- file-e [size] {:type :file :size size :mtime-ms 0 :mode 0644 :nlink 1 :ino 1 :dev 1})

(def ^:private snap0
  (sorted-map "d" (dir-e)
              "d/a.txt" (file-e 5)
              "d/sub" (dir-e)
              "d/sub/b.txt" (file-e 7)
              "e" (dir-e)))

(deftest move-file-relocates-and-preserves-entry
  (let [moved (editor/move snap0 "d/a.txt" "e/a.txt")]
    (is (nil? (get moved "d/a.txt")))
    (is (= (file-e 5) (get moved "e/a.txt")))))

(deftest move-directory-carries-whole-subtree
  (let [moved (editor/move snap0 "d/sub" "e/sub")]
    (is (nil? (get moved "d/sub")))
    (is (nil? (get moved "d/sub/b.txt")))
    (is (= (dir-e) (get moved "e/sub")))
    (is (= (file-e 7) (get moved "e/sub/b.txt")))
    ;; untouched siblings stay exactly where they were
    (is (= (file-e 5) (get moved "d/a.txt")))))

(deftest move-onto-not-yet-existing-parent-is-allowed
  ;; the value editor doesn't run plan/check — synthesizing the implied
  ;; mkdir is fs/plan-diff's job (art/corevector-fs#6, slice 2), not this
  ;; function's.
  (let [moved (editor/move snap0 "d/a.txt" "pdf/2026-08/a.txt")]
    (is (= (file-e 5) (get moved "pdf/2026-08/a.txt")))
    (is (nil? (get moved "pdf/2026-08")))))

(deftest move-missing-from-throws
  (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error) (editor/move snap0 "nope" "x"))))

(deftest move-onto-present-to-throws
  (is (thrown? #?(:clj clojure.lang.ExceptionInfo :cljs js/Error) (editor/move snap0 "d/a.txt" "e"))))

(deftest move-records-intent
  (let [moved (editor/move snap0 "d/a.txt" "e/a.txt")]
    (is (= [{:type :move :from "d/a.txt" :to "e/a.txt"}] (editor/intent-log moved)))))

(deftest move-intent-accumulates-across-calls
  (let [moved (-> snap0
                   (editor/move "d/a.txt" "e/a.txt")
                   (editor/move "d/sub" "e/sub"))]
    (is (= [{:type :move :from "d/a.txt" :to "e/a.txt"}
            {:type :move :from "d/sub" :to "e/sub"}]
           (editor/intent-log moved)))))

(deftest rewrite-names-same-directory-new-basename
  (let [renamed (editor/rewrite-names snap0 "d/a.txt" "renamed.txt")]
    (is (nil? (get renamed "d/a.txt")))
    (is (= (file-e 5) (get renamed "d/renamed.txt")))
    (is (= [{:type :rewrite-name :from "d/a.txt" :to "d/renamed.txt"}]
           (editor/intent-log renamed)))))

(deftest rewrite-names-at-root
  (let [renamed (editor/rewrite-names snap0 "e" "f")]
    (is (nil? (get renamed "e")))
    (is (= (dir-e) (get renamed "f")))))

(deftest write-content-new-file-matches-simulate-write-shape
  (let [written (editor/write-content snap0 "d/new.txt" "hello")]
    (is (= {:type :file :size 5 :mtime-ms 0 :mode 0644 :nlink 1 :ino -1 :dev -1}
           (get written "d/new.txt")))
    (is (= [{:type :write-content :path "d/new.txt" :content "hello"}]
           (editor/intent-log written)))))

(deftest write-content-utf8-byte-length
  (let [written (editor/write-content snap0 "d/u.txt" "héllo")]
    (is (= 6 (:size (get written "d/u.txt"))))))

(deftest fresh-snapshot-has-no-intent-log
  (is (nil? (editor/intent-log snap0))))

(deftest subtree-slice-drops-intent-log
  ;; documented contract in corevector.fs.editor's ns docstring: a rebuild
  ;; from scratch (into (sorted-map) ...), which fs/subtree performs, is
  ;; not required to carry the intent log forward.
  (let [moved (editor/move snap0 "d/a.txt" "e/a.txt")
        rebuilt (into (sorted-map) moved)]
    (is (some? (editor/intent-log moved)))
    (is (nil? (editor/intent-log rebuilt)))))

(deftest metadata-survives-plain-assoc-and-update
  (testing "assoc/dissoc/update on the snapshot map preserve the intent log — the
            contract fs/plan-diff will rely on"
    (let [moved (editor/move snap0 "d/a.txt" "e/a.txt")
          via-assoc (assoc moved "z" (dir-e))
          via-dissoc (dissoc moved "e")
          via-update (update moved "e/a.txt" assoc :mode 0600)]
      (is (= (editor/intent-log moved) (editor/intent-log via-assoc)))
      (is (= (editor/intent-log moved) (editor/intent-log via-dissoc)))
      (is (= (editor/intent-log moved) (editor/intent-log via-update))))))
