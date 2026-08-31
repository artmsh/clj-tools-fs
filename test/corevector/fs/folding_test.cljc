(ns corevector.fs.folding-test
  "Pure tests of the `:case :auto` probe (art/corevector-fs#29) against an
  in-memory fake `Host`, same shape as `corevector.fs.watch-test`: the
  probe only ever calls `lstat` and `list-dir`, so a fake covers it
  completely and this runs on JVM Clojure, Babashka and clz alike. The
  probe against a *real* volume — where the answer depends on the mount and
  cannot be asserted — lives in `corevector.fs.host.jvm-test`."
  (:require [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [corevector.fs :as fs]
            [corevector.fs.folding :as folding]
            [corevector.fs.host :as host]
            [corevector.fs.plan :as plan]))

(defn- unused [_] (throw (ex-info "fake-host: method not exercised by these tests" {})))

(def ^:private root "/r")

(defn- entry [ino]
  {:type :file :size 1 :mtime-ms 0 :mode 0644 :nlink 1 :ino ino :dev 1})

(defn- fake-host
  "`names` is a map of basename -> ino, the directory's real dirents.
  `fold?` says whether the volume resolves a differently-cased spelling
  back to an existing dirent — i.e. exactly the behaviour being probed.
  `fold-fn` is how *this* volume folds a name for that lookup, which is
  what separates an ASCII-only-folding volume from a Unicode-folding one."
  [names {:keys [fold? fold-fn] :or {fold? false fold-fn str/lower-case}}]
  (reify host/Host
    (list-dir [_ abs]
      (if (= abs root)
        (vec (keys names))
        (unused abs)))
    (lstat [_ abs]
      (let [n (subs abs (inc (count root)))]
        (if-let [ino (get names n)]
          (entry ino)
          ;; not a dirent: on a folding volume the same lookup still lands
          ;; on whichever dirent folds to the same key, which is the only
          ;; thing that makes two spellings one file.
          (when fold?
            (let [k (fold-fn n)]
              (when-let [[_ ino] (first (filter (fn [[dirent _]] (= k (fold-fn dirent))) names))]
                (entry ino)))))))
    (realpath [_ abs] abs)
    (read-link [_ abs] (unused abs))
    (make-dir! [_ p] (unused p))
    (remove-dir! [_ p] (unused p))
    (remove-file! [_ p] (unused p))
    (rename! [_ f t] (unused [f t]))
    (chmod! [_ p m] (unused [p m]))
    (set-mtime! [_ p t] (unused [p t]))
    (make-symlink! [_ p t] (unused [p t]))
    (write-file! [_ p c d] (unused [p c d]))
    (copy-file! [_ f t d] (unused [f t d]))
    (read-file [_ p] (unused p))
    (append-file! [_ p l d] (unused [p l d]))
    (create-file! [_ p c] (unused [p c]))
    (process-id [_] "1")
    (now-ms [_] 0)
    (process-alive? [_ p] (unused p))
    (hash-file [_ p a] (unused [p a]))
    (hash-string [_ s a] (unused [s a]))
    (capabilities [_] {:folding-tier :probe})))

;; ---------------------------------------------------------------------
;; probe

(deftest sensitive-volume-probes-sensitive
  (testing "the swapped spelling resolves to nothing, so the volume keeps
  the two apart"
    (let [p (folding/probe (fake-host {"Readme.md" 1 "src" 2} {:fold? false}) root)]
      (is (= :sensitive (:tier p)))
      (is (= :distinct (get-in p [:evidence :ascii]))))))

(deftest folding-volume-probes-insensitive
  (testing "both spellings resolve to one (dev, ino), which is the whole
  signal — and with no non-ASCII name to test with, the tier is the wider
  of the two, never :ascii"
    (let [p (folding/probe (fake-host {"Readme.md" 1} {:fold? true}) root)]
      (is (= :unicode (:tier p)))
      (is (= {:ascii :folds :unicode :untested} (:evidence p))))))

(def ^:private unicode-casing?
  "Does *this* runtime's `clojure.string/lower-case` know non-ASCII case at
  all? True on the JVM and Babashka, false on clz, whose `lower-case` is
  ASCII-only — charter decision 12's \":ascii (clz) vs :unicode (JVM)
  capability\", showing up here as a limit on what the probe can even ask.
  The two tests below assert opposite-but-correct outcomes on either side
  of it rather than being fenced off from clz: a runtime that cannot fold
  `Ä` can never gather Unicode evidence, so it must fall back to the wider
  tier, and that fallback is worth pinning too."
  (not= "Ä" (str/lower-case "Ä")))

(deftest ascii-tier-needs-positive-unicode-evidence
  (testing "a volume that folds ASCII but leaves a non-ASCII cased name
  alone is the only thing that earns :ascii"
    (let [ascii (set (str "abcdefghijklmnopqrstuvwxyz" "ABCDEFGHIJKLMNOPQRSTUVWXYZ"))
          ascii-only (fn [s] (str/join (map (fn [c]
                                              (if (contains? ascii c)
                                                (str/lower-case (str c))
                                                (str c)))
                                            s)))
          p (folding/probe (fake-host {"Readme.md" 1 "Ärger.txt" 2}
                                       {:fold? true :fold-fn ascii-only})
                           root)]
      (if unicode-casing?
        (do (is (= :ascii (:tier p)))
            (is (= {:ascii :folds :unicode :distinct} (:evidence p))))
        (do (is (= :unicode (:tier p)))
            (is (= {:ascii :folds :unicode :untested} (:evidence p))
                "an ASCII-only runtime cannot spell the swapped name, so the Unicode axis stays untested and the tier stays wide"))))))

(deftest unicode-folding-volume-probes-unicode
  (let [p (folding/probe (fake-host {"Ärger.txt" 1} {:fold? true}) root)]
    (is (= :unicode (:tier p))
        "either way this is :unicode — by evidence on a Unicode-casing runtime, by conservative fallback on clz")
    (is (= (if unicode-casing? :folds :untested) (get-in p [:evidence :unicode])))))

(deftest an-empty-directory-is-unknown-not-a-guess
  (testing "the case the exit criterion names: nothing to probe with must
  read as :unknown, since either default loses somewhere"
    (let [p (folding/probe (fake-host {} {:fold? true}) root)]
      (is (= :unknown (:tier p)))
      (is (= {:ascii :untested :unicode :untested} (:evidence p))))))

(deftest an-uncased-directory-is-unknown-too
  (let [p (folding/probe (fake-host {"1234" 1 "_-." 2} {:fold? true}) root)]
    (is (= :unknown (:tier p)))))

(deftest two-listed-spellings-with-distinct-inodes-prove-sensitivity
  (testing "the strongest signal available: a volume that lists both
  `a.txt` and `A.txt` as separate files demonstrably does not fold"
    (let [p (folding/probe (fake-host {"a.txt" 1 "A.txt" 2} {:fold? false}) root)]
      (is (= :sensitive (:tier p)))
      (is (= :distinct (get-in p [:evidence :ascii]))))))

(deftest a-hardlinked-case-pair-is-not-mistaken-for-folding
  (testing "both spellings are real dirents sharing one inode — a hardlink
  pair on a case-sensitive volume. A bare lstat-and-compare would call
  that :unicode and start folding a volume that does not; the listing
  check is what stops it"
    (let [p (folding/probe (fake-host {"a.txt" 7 "A.txt" 7} {:fold? false}) root)]
      (is (= :unknown (:tier p)))
      (is (= :untested (get-in p [:evidence :ascii]))))))

(deftest probe-never-writes
  (testing "every mutating Host method on this fake throws; a probe that
  created or unlinked anything would fail here rather than pass quietly"
    (is (map? (folding/probe (fake-host {"Readme.md" 1} {:fold? true}) root)))))

;; ---------------------------------------------------------------------
;; resolve-case-mode

(deftest explicit-modes-pass-through-untouched
  (doseq [m [:sensitive :ascii :unicode]]
    (is (= m (folding/resolve-case-mode m (fake-host {} {}) root))
        "no probe runs at all for an explicit mode — the empty dir would be :unknown")))

(deftest auto-resolves-through-the-probe
  (is (= :sensitive (folding/resolve-case-mode :auto (fake-host {"Readme.md" 1} {:fold? false}) root)))
  (is (= :unicode (folding/resolve-case-mode :auto (fake-host {"Readme.md" 1} {:fold? true}) root))))

(deftest auto-throws-on-unknown-rather-than-defaulting
  (let [e (try (folding/resolve-case-mode :auto (fake-host {} {}) root)
               nil
               (catch #?(:clj Exception :cljs :default) e e))]
    (is (some? e) "an unresolvable :auto must be loud")
    (is (str/includes? (ex-message e) ":case-mode"))
    (is (= :unknown (:tier (ex-data e))))))

;; ---------------------------------------------------------------------
;; :case-mode :auto through check / select

(def ^:private snap-with-collision
  {"Readme.md" {:type :file :size 1 :mtime-ms 0 :mode 0644 :nlink 1 :ino 1 :dev 1}
   "README.md" {:type :file :size 1 :mtime-ms 0 :mode 0644 :nlink 1 :ino 2 :dev 1}})

(deftest plan-check-refuses-auto-instead-of-silently-folding-nothing
  (testing "plan/check has no host, so :auto there could only ever be a
  silent :sensitive — the one outcome that loses a file"
    (is (thrown? #?(:clj Exception :cljs :default)
                 (plan/check snap-with-collision [] {:case-mode :auto})))))

(deftest fs-check-auto-finds-the-collision-a-folding-volume-would-hit
  (let [h (fake-host {"Readme.md" 1} {:fold? true})
        {:keys [ok? conflicts]} (fs/check snap-with-collision [] {:case-mode :auto :host h :root root})]
    (is (not ok?))
    (is (= [:case-collision] (mapv :conflict conflicts)))
    (is (= #{"Readme.md" "README.md"} (:paths (first conflicts))))))

(deftest fs-check-auto-stays-quiet-on-a-sensitive-volume
  (let [h (fake-host {"Readme.md" 1} {:fold? false})]
    (is (:ok? (fs/check snap-with-collision [] {:case-mode :auto :host h :root root})))))

(deftest fs-check-auto-demands-host-and-root
  (is (thrown? #?(:clj Exception :cljs :default)
               (fs/check snap-with-collision [] {:case-mode :auto :root root})))
  (is (thrown? #?(:clj Exception :cljs :default)
               (fs/check snap-with-collision [] {:case-mode :auto :host (fake-host {} {})}))))

(deftest fs-select-resolves-auto-too
  (let [h (fake-host {"Readme.md" 1} {:fold? true})
        hits (fs/select snap-with-collision [:glob "readme.md"]
                        {:case-mode :auto :host h :root root})]
    (is (= #{"Readme.md" "README.md"} (set (map first hits)))
        "a folding volume makes one glob match both spellings")
    (is (empty? (fs/select snap-with-collision [:glob "readme.md"]
                           {:case-mode :auto :host (fake-host {"Readme.md" 1} {:fold? false})
                            :root root}))
        "a sensitive one matches neither")))
