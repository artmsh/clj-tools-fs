(ns tools.fs.selector-test
  (:require [clojure.test :refer [deftest is testing]]
            [tools.fs.selector :as sel]))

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

(deftest a-folding-mode-folds-the-pattern-not-the-regex-it-compiles-to
  (testing "art/clj-tools-fs#32: the fold used to run over the finished
  regex source, so it rewrote the metacharacters this compiler had just
  emitted. A backslash is a literal glob character; folding `\\Q` to `\\q`
  made an illegal escape and the pattern threw"
    (is ((sel/glob->pred "a\\Qb") "a\\Qb")
        ":sensitive matches the literal backslash verbatim")
    (doseq [mode [:ascii :unicode]]
      (is ((sel/glob->pred "a\\Qb" {:case-mode mode}) "a\\qb")
          (str mode ": the letter folds, the backslash stays a literal"))
      (is (not ((sel/glob->pred "a\\Qb" {:case-mode mode}) "aqb"))
          (str mode ": and the backslash is not regex quoting"))))

  (testing "a character class keeps its syntax and folds only its members"
    (is ((sel/glob->pred "[A-Z]x.txt" {:case-mode :ascii}) "qx.txt"))
    (is (not ((sel/glob->pred "[A-Z]x.txt" {:case-mode :ascii}) "0x.txt")))
    (is ((sel/glob->pred "[!A-Z]x.txt" {:case-mode :ascii}) "0x.txt"))
    (is (not ((sel/glob->pred "[!A-Z]x.txt" {:case-mode :ascii}) "qx.txt"))))

  (testing "alternation branches fold as literals"
    (is ((sel/glob->pred "{Src,Doc}/*" {:case-mode :ascii}) "src/x"))
    (is (not ((sel/glob->pred "{Src,Doc}/*" {:case-mode :ascii}) "lib/x"))))

  (testing "an escaped literal stays escaped once folded"
    (is ((sel/glob->pred "A.b" {:case-mode :ascii}) "a.b"))
    (is (not ((sel/glob->pred "A.b" {:case-mode :ascii}) "axb"))))

  (testing "an unpaired [ or { is a literal, not a regex fragment"
    (is ((sel/glob->pred "a[b" {:case-mode :ascii}) "a[b"))
    (is ((sel/glob->pred "a{b" {:case-mode :ascii}) "a{b")))

  (testing "a caller-supplied :unicode fold reaches the literals too, and
  cannot corrupt the emitted syntax"
    (let [pred (sel/glob->pred "[A-Z]*.TXT" {:case-mode :unicode
                                             :fold #(clojure.string/lower-case %)})]
      (is (pred "readme.txt"))
      (is (not (pred "0readme.txt"))))))

(deftest glob-and-quantifiers-inside-alternation
  (testing "art/clj-tools-fs#35: `*`, `?` and `[...]` inside a `{}` branch
  recurse through the same per-character compiler as everywhere else,
  rather than being escaped to literals by the alternation branch"
    (is ((sel/glob->pred "{ba*r,foo}.txt") "bar.txt"))
    (is ((sel/glob->pred "{ba*r,foo}.txt") "baXXXr.txt"))
    (is (not ((sel/glob->pred "{ba*r,foo}.txt") "baz.txt")))
    (is ((sel/glob->pred "{a?c,foo}.txt") "abc.txt"))
    (is (not ((sel/glob->pred "{a?c,foo}.txt") "ac.txt")))
    (is (not ((sel/glob->pred "{a?c,foo}.txt") "a/c.txt")) "? does not cross /")
    (is ((sel/glob->pred "{[abc]x,foo}.txt") "ax.txt"))
    (is (not ((sel/glob->pred "{[abc]x,foo}.txt") "dx.txt")))))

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
  (testing "art/clj-tools-fs#35: :prefix honours :case-mode like every other
  literal-comparing node instead of always matching case-sensitively"
    (let [entries [["Docs/x.txt" {:type :file}] ["docs/y.txt" {:type :file}]]]
      (is (= #{"Docs/x.txt"} (set (map first (sel/select entries [:prefix "Docs"])))))
      (is (= #{"Docs/x.txt" "docs/y.txt"}
             (set (map first (sel/select entries [:prefix "Docs"] {:case-mode :ascii})))))
      (is (= #{"Docs/x.txt" "docs/y.txt"}
             (set (map first (sel/select entries [:prefix "Docs"] {:case-mode :unicode})))))))
  (testing ":depth"
    (is (= #{"a.jpg" "sub"} (set (map first (sel/select entries [:depth 0]))))))
  (testing "comparators"
    (is (= #{"sub/b.jpg"} (set (map first (sel/select entries [:>= :size 200])))))
    (is (= #{"a.jpg"} (set (map first (sel/select entries [:= :size 10])))))))
