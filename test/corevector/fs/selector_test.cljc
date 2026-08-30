(ns corevector.fs.selector-test
  (:require [clojure.test :refer [deftest is testing]]
            [corevector.fs.selector :as sel]))

(deftest glob-matching
  (testing "* does not cross /"
    (is ((sel/glob->pred "*.jpg") "c.jpg"))
    (is (not ((sel/glob->pred "*.jpg") "a/c.jpg"))))
  (testing "** crosses /"
    (is ((sel/glob->pred "**/*.jpg") "a/b/c.jpg"))
    (is ((sel/glob->pred "**/*.jpg") "c.jpg")))
  (testing "? matches exactly one non-/ char"
    (is ((sel/glob->pred "a?.txt") "ab.txt"))
    (is (not ((sel/glob->pred "a?.txt") "abc.txt")))
    (is (not ((sel/glob->pred "a?.txt") "a/.txt"))))
  (testing "{a,b} alternation"
    (is ((sel/glob->pred "{foo,bar}.txt") "foo.txt"))
    (is ((sel/glob->pred "{foo,bar}.txt") "bar.txt"))
    (is (not ((sel/glob->pred "{foo,bar}.txt") "baz.txt"))))
  (testing "[...] and [!...] char classes"
    (is ((sel/glob->pred "[abc].txt") "a.txt"))
    (is (not ((sel/glob->pred "[abc].txt") "d.txt")))
    (is ((sel/glob->pred "[!abc].txt") "d.txt"))
    (is (not ((sel/glob->pred "[!abc].txt") "a.txt"))))
  (testing "literal regex metachars are escaped"
    (is ((sel/glob->pred "a.b+c") "a.b+c"))
    (is (not ((sel/glob->pred "a.b+c") "aXb+c")))))

(deftest case-modes
  (is (not ((sel/glob->pred "*.TXT") "a.txt")))
  (is ((sel/glob->pred "*.TXT" {:case-mode :ascii}) "a.txt")))

(def ^:private entries
  [["a.jpg" {:type :file :size 10 :mtime-ms 5}]
   ["sub" {:type :dir :size 0 :mtime-ms 5}]
   ["sub/b.jpg" {:type :file :size 200 :mtime-ms 5}]
   ["sub/link" {:type :symlink :size 3 :mtime-ms 5}]])

(deftest compile-selector-ast
  (testing ":and / :or / :not"
    (is (= ["sub/b.jpg"] (map first (sel/select entries [:and [:glob "**/*.jpg"] [:> :size 100]]))))
    (is (= #{"a.jpg" "sub" "sub/b.jpg"} (set (map first (sel/select entries [:or [:file] [:dir]])))))
    (is (= #{"a.jpg" "sub" "sub/b.jpg"} (set (map first (sel/select entries [:not [:symlink]]))))))
  (testing ":prefix"
    (is (= #{"sub" "sub/b.jpg" "sub/link"} (set (map first (sel/select entries [:prefix "sub"]))))))
  (testing ":depth"
    (is (= #{"a.jpg" "sub"} (set (map first (sel/select entries [:depth 0]))))))
  (testing "comparators"
    (is (= #{"sub/b.jpg"} (set (map first (sel/select entries [:>= :size 200])))))
    (is (= #{"a.jpg"} (set (map first (sel/select entries [:= :size 10])))))))
