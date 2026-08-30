(ns corevector.fs.hash
  "Portable alg-tag layer for content hashes (charter art/corevector-fs#1
  decision 7): `tag`/`parse-tag` format and parse alg-tagged hex strings
  like `\"blake3:<64 hex chars>\"`. Pure string manipulation, no IO, no
  digest computation — that lives in `corevector.fs.host.digest` (JVM
  Clojure + Babashka only; see its own docstring for why), which this
  namespace deliberately does not require, so `corevector.fs.hash` keeps
  loading and running on clz, same discipline as `corevector.fs.plan`/
  `.selector`."
  (:require [clojure.string :as str]))

(def algs
  "Valid hash algorithm keywords. `:blake3` is the default (decision 7);
  `:sha-256` is selectable."
  #{:blake3 :sha-256})

(defn- alg-name [alg]
  (case alg :blake3 "blake3" :sha-256 "sha-256"))

(defn- alg-keyword [s]
  (case s "blake3" :blake3 "sha-256" :sha-256 nil))

(defn tag
  "`\"blake3:<hex>\"` / `\"sha-256:<hex>\"` — the alg-tagged string form
  every hash attribute value takes (decision 7). `alg` must be in `algs`."
  [alg hex]
  (str (alg-name alg) ":" hex))

(defn parse-tag
  "`{:alg :blake3 :hex \"...\"}`, or nil if `s` isn't a well-formed
  alg-tagged hash (unrecognized alg prefix, or no `:` separator at all)."
  [s]
  (let [i (str/index-of s ":")]
    (when i
      (when-let [alg (alg-keyword (subs s 0 i))]
        {:alg alg :hex (subs s (inc i))}))))
