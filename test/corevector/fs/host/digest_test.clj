(ns corevector.fs.host.digest-test
  "JVM Clojure + Babashka only — `corevector.fs.host.digest` isn't `.cljc`
  (see its namespace docstring); not run under clz, same as
  `corevector.fs.host.jvm-test`."
  (:require [clojure.test :refer [deftest is testing]]
            [clojure.edn :as edn]
            [corevector.fs.host.digest :as digest]))

(def ^:private vectors-path "test/corevector/fs/host/blake3_vectors.edn")

;; The official vectors' input is the repeating byte pattern (i mod 251);
;; generated once up to the largest case (102400) and sliced per case
;; rather than regenerated per case.
(def ^:private max-input-len 102400)
(def ^:private pattern
  (byte-array (map #(mod % 251) (range max-input-len))))

(defn- input-of ^bytes [len]
  (byte-array (take len pattern)))

(deftest blake3-matches-official-test-vectors
  (testing "boundary-crossing lengths (1024/1025 chunk boundary,
            2048/2049 and 4096/4097 subtree-merge boundaries) are exactly
            the point of this corpus — a pass on 0..1024 with a failure at
            1025 means a chunk-chaining bug, a failure only past 2048/4096
            means a parent-node tree-merge bug"
    (doseq [{:keys [input-len blake3-hex]} (edn/read-string (slurp vectors-path))]
      (is (= blake3-hex (digest/blake3-hex (input-of input-len)))
          (str "input-len " input-len)))))

(deftest blake3-tag-format
  (is (= 64 (count (digest/blake3-hex (byte-array 0)))))
  (is (re-matches #"[0-9a-f]{64}" (digest/blake3-hex (byte-array [1 2 3])))))

(deftest sha256-matches-known-vector
  ;; well-known: SHA-256("abc"), cross-checked against `shasum -a 256`
  (is (= "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad"
         (digest/sha256-hex (.getBytes "abc" "UTF-8")))))
