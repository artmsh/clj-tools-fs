(ns corevector.fs.hash-test
  (:require [clojure.test :refer [deftest is]]
            [corevector.fs.hash :as hash]))

(deftest tag-formats-alg-tagged-strings
  (is (= "blake3:abc123" (hash/tag :blake3 "abc123")))
  (is (= "sha-256:def456" (hash/tag :sha-256 "def456"))))

(deftest parse-tag-round-trips-tag
  (doseq [alg hash/algs]
    (is (= {:alg alg :hex "0123abcd"} (hash/parse-tag (hash/tag alg "0123abcd"))))))

(deftest parse-tag-rejects-unknown-alg-or-missing-separator
  (is (nil? (hash/parse-tag "md5:abc123")))
  (is (nil? (hash/parse-tag "no-colon-at-all"))))
