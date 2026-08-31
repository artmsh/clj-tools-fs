(ns corevector.fs.differ-test
  (:require [clojure.test :refer [deftest is testing]]
            [corevector.fs.differ :as differ]
            [corevector.fs.differ-gen :as dg]
            [corevector.fs.editor :as editor]
            [corevector.fs.plan :as plan]))

(defn- dir-e
  ([] (dir-e 0755))
  ([mode] {:type :dir :size 0 :mtime-ms 0 :mode mode :nlink 1 :ino 1 :dev 1}))

(defn- file-e
  ([size] (file-e size nil))
  ([size hash] (cond-> {:type :file :size size :mtime-ms 0 :mode 0644 :nlink 1 :ino 1 :dev 1}
                 hash (assoc :hash hash))))

;; `desired` values built purely from `corevector.fs.editor` calls never
;; carry entries for parent dirs `plan-diff` had to imply (charter design
;; example 6) — `simulate`'s result is a strict superset of `desired`'s own
;; keys in that case, not structurally `=` to it. `converges?` is the right
;; assertion shape for those; plain `=` is fine (and used directly) whenever
;; `desired` is already a complete, self-contained snapshot.
(defn- converges? [old plan desired]
  (let [result (plan/simulate old (plan/canonical-order plan))]
    (= (select-keys result (keys desired)) desired)))

(def ^:private snap0
  (sorted-map "d" (dir-e)
              "d/a.txt" (file-e 5 "blake3:aaa")
              "d/sub" (dir-e)
              "d/sub/b.txt" (file-e 7 "blake3:bbb")
              "e" (dir-e)))

(deftest no-change-diffs-to-empty-plan
  (let [plan (differ/plan-diff snap0 snap0)]
    (is (= [] plan))
    (is (= [] (differ/warnings plan)))))

;; ---------------------------------------------------------------------
;; step 1: intent log

(deftest write-content-intent-becomes-write-op
  (let [desired (editor/write-content snap0 "d/new.txt" "hello")
        plan (differ/plan-diff snap0 desired)]
    (is (= [(plan/write "d/new.txt" "hello")] plan))
    (is (converges? snap0 plan desired))
    (is (= [] (differ/warnings plan)))))

(deftest write-content-overwrite-becomes-rm-then-write
  (let [desired (editor/write-content snap0 "d/a.txt" "new content")
        plan (differ/plan-diff snap0 desired)]
    (is (= [(plan/rm "d/a.txt") (plan/write "d/a.txt" "new content")] plan))
    (is (converges? snap0 plan desired))))

(deftest write-content-overwrite-survives-an-unrelated-deeper-removal
  ;; Regression: `canonical-order` sorts :rm/:rmdir ops depth-descending,
  ;; and used to do it across the whole plan — so an unrelated removal
  ;; deeper than this overwrite's own `rm d/a.txt` (here, `d/sub/b.txt`,
  ;; dropped from `desired` alongside the overwrite) could take the earlier
  ;; removal slot and push `rm d/a.txt` past the `write d/a.txt` that has
  ;; to follow it. Two things keep that from happening now: `plan/schedule`
  ;; emits the rm/write pair adjacently (it places each op only once its
  ;; own `:pre` holds), and `canonical-order` only ever reorders *adjacent*
  ;; same-kind ops, so no removal crosses a create in between.
  (let [desired (-> snap0
                     (editor/write-content "d/a.txt" "new content")
                     (dissoc "d/sub/b.txt"))
        plan (differ/plan-diff snap0 desired)]
    (is (= [(plan/rm "d/a.txt") (plan/write "d/a.txt" "new content") (plan/rm "d/sub/b.txt")]
           plan))
    (is (converges? snap0 plan desired))))

(deftest move-intent-onto-existing-parent-becomes-mv
  (let [desired (editor/move snap0 "d/a.txt" "e/a.txt")
        plan (differ/plan-diff snap0 desired)]
    (is (= [(plan/mv "d/a.txt" "e/a.txt")] plan))
    (is (converges? snap0 plan desired))
    (is (= [] (differ/warnings plan)))))

(deftest move-intent-onto-implied-parent-synthesizes-parent-first-mkdirs
  ;; charter design example 6: fs/move is allowed to target a not-yet-
  ;; existing parent; plan-diff works out the implied mkdir(s), parent
  ;; before child.
  (let [desired (editor/move snap0 "d/a.txt" "pdf/2026-08/a.txt")
        plan (differ/plan-diff snap0 desired)]
    (is (= [(plan/mkdir "pdf")
            (plan/mkdir "pdf/2026-08")
            (plan/mv "d/a.txt" "pdf/2026-08/a.txt")]
           plan))
    (is (:ok? (plan/check snap0 plan)))
    (is (converges? snap0 plan desired))))

(deftest rewrite-name-intent-chain-fuses-through-plan-fuse
  ;; two hops of the same subtree (recorded as separate intents) collapse
  ;; to one mv, same as any other mv-chain plan/fuse handles.
  (let [desired (-> snap0
                     (editor/move "d/a.txt" "e/a.txt")
                     (editor/rewrite-names "e/a.txt" "final.txt"))
        plan (differ/plan-diff snap0 desired)]
    (is (= [(plan/mv "d/a.txt" "e/final.txt")] plan))
    (is (converges? snap0 plan desired))))

;; ---------------------------------------------------------------------
;; step 2: Merkle-guess pairing (hand-built desired, no intent log)

(deftest hand-built-rename-with-matching-hash-becomes-mv-and-warns
  (let [desired (-> snap0 (dissoc "d/a.txt") (assoc "e/a.txt" (file-e 5 "blake3:aaa")))
        plan (differ/plan-diff snap0 desired)]
    (is (nil? (editor/intent-log desired)))
    (is (= [(plan/mv "d/a.txt" "e/a.txt")] plan))
    (is (converges? snap0 plan desired))
    (is (= [{:kind :lost-rename :from "d/a.txt" :to "e/a.txt" :reason :no-intent-log}]
           (differ/warnings plan)))))

(deftest merkle-pairing-still-runs-alongside-a-real-intent-log
  ;; d/a.txt -> e/a.txt is recorded via fs/move; d/sub/b.txt -> e/b.txt is
  ;; a raw hand-edit (same content, no intent) — merkle-guess must still
  ;; catch the second one and warn it as unrecorded, not silently drop it.
  (let [via-editor (editor/move snap0 "d/a.txt" "e/a.txt")
        desired (-> via-editor (dissoc "d/sub/b.txt") (assoc "e/b.txt" (file-e 7 "blake3:bbb")))
        plan (differ/plan-diff snap0 desired)]
    (is (some? (editor/intent-log desired)))
    (is (= #{(plan/mv "d/a.txt" "e/a.txt") (plan/mv "d/sub/b.txt" "e/b.txt")} (set plan)))
    (is (converges? snap0 plan desired))
    (is (= [{:kind :lost-rename :from "d/sub/b.txt" :to "e/b.txt" :reason :unrecorded-rename}]
           (differ/warnings plan)))))

;; ---------------------------------------------------------------------
;; step 3: generic remainder diff

(deftest delete-only-old-file-and-dir
  (let [desired (dissoc snap0 "d/sub/b.txt" "d/sub")
        plan (differ/plan-diff snap0 desired)]
    (is (= [(plan/rm "d/sub/b.txt") (plan/rmdir "d/sub")] plan))
    (is (converges? snap0 plan desired))))

(deftest create-only-desired-dir-and-symlink
  ;; entries shaped exactly like what `simulate` synthesizes for a
  ;; freshly-created mkdir/symlink (inert :ino -1 :dev -1, full shape) —
  ;; `dir-e`/a hand-shortened entry describes something that already
  ;; existed, not something `plan-diff` is being asked to create.
  (let [new-dir-e {:type :dir :size 0 :mtime-ms 0 :mode 0755 :nlink 1 :ino -1 :dev -1}
        ;; :size is the byte length of the target string itself ("d/a.txt",
        ;; 7 bytes) — a symlink's :size mirrors lstat on the link, not
        ;; anything about what it points at (plan.cljc's default-symlink-entry).
        new-link-e {:type :symlink :size 7 :mtime-ms 0 :mode 0777 :nlink 1 :ino -1 :dev -1 :target "d/a.txt"}
        desired (-> snap0 (assoc "e/newdir" new-dir-e) (assoc "e/link" new-link-e))
        plan (differ/plan-diff snap0 desired)]
    (is (= #{(plan/mkdir "e/newdir") (plan/symlink "e/link" "d/a.txt")} (set plan)))
    (is (converges? snap0 plan desired))))

(deftest create-only-desired-file-with-no-content-source-warns-and-skips
  (let [desired (assoc snap0 "e/mystery.txt" (file-e 3 "blake3:ccc"))
        plan (differ/plan-diff snap0 desired)]
    (is (= [] plan))
    (is (= [{:kind :unreconciled :path "e/mystery.txt" :reason :no-content}]
           (differ/warnings plan)))))

(deftest common-path-mode-and-mtime-divergence-becomes-chmod-and-utimes
  (let [desired (update snap0 "d/a.txt" assoc :mode 0600 :mtime-ms 123)
        plan (differ/plan-diff snap0 desired)]
    (is (= #{(plan/chmod "d/a.txt" 0600) (plan/utimes "d/a.txt" 123)} (set plan)))
    (is (converges? snap0 plan desired))))

(deftest common-path-content-change-with-no-source-warns-and-skips
  (let [desired (assoc snap0 "d/a.txt" (file-e 999))
        plan (differ/plan-diff snap0 desired)]
    (is (= [] plan))
    (is (= [{:kind :unreconciled :path "d/a.txt" :reason :no-content}]
           (differ/warnings plan)))))

(deftest common-path-type-change-warns-and-skips
  (let [desired (assoc snap0 "d/a.txt" (dir-e))
        plan (differ/plan-diff snap0 desired)]
    (is (= [] plan))
    (is (= [{:kind :unreconciled :path "d/a.txt" :reason :type-change}]
           (differ/warnings plan)))))

;; ---------------------------------------------------------------------
;; warnings survive canonical-order + fuse

(deftest warnings-survive-on-the-value-plan-diff-actually-returns
  (let [desired (-> snap0 (dissoc "d/a.txt") (assoc "e/a.txt" (file-e 5 "blake3:aaa")))
        plan (differ/plan-diff snap0 desired)]
    ;; plan-diff already ran canonical-order + fuse internally — this just
    ;; re-asserts metadata is on the returned value, not some intermediate.
    (is (seq (differ/warnings plan)))))

(deftest no-plan-diff-has-empty-warnings-by-default
  (is (= [] (differ/warnings (differ/plan-diff snap0 snap0)))))

(deftest write-content-intent-to-a-path-vacated-earlier-in-the-same-log-converges
  ;; Regression for a `consume-intents` bug the differ-gen property sweep
  ;; (below) surfaced: `write-content`'s "does this path need a preceding
  ;; `rm`?" check used to ask only `old` — wrong once an earlier intent in
  ;; the *same* `desired` log already changed `path`'s occupancy. Here
  ;; `move d f` vacates "d", then `write-content d ...` reoccupies it:
  ;; `consume-intents` must see "d" as live-again (via its own running
  ;; `:live` path set, not `old`'s stale membership) and emit an `rm d`
  ;; before the write, or `simulate` ends up trying to create an already-
  ;; occupied path.
  (let [desired (-> snap0
                     (editor/move "d/a.txt" "f")
                     (editor/write-content "d/a.txt" "reoccupied"))
        plan (differ/plan-diff snap0 desired)]
    (is (= [] (differ/warnings plan)))
    (is (converges? snap0 plan desired))))

(deftest reusing-a-moved-from-path-as-a-write-target-converges
  ;; art/corevector-fs#22, reproducer 1. `move a c` vacates "a", then two
  ;; `write-content a ...` intents reoccupy it (the second overwriting the
  ;; first). `consume-intents` emits a correct order — mv, write, rm,
  ;; write — but `plan-diff` used to hoist *every* removal to the front
  ;; unconditionally, putting `rm a` ahead of the `mv a c` whose own
  ;; precondition needs "a" still present.
  (let [old (sorted-map "a" (dir-e))
        desired (-> old
                    (editor/move "a" "c")
                    (editor/write-content "a" "content1")
                    (editor/write-content "a" "content2"))
        plan (differ/plan-diff old desired)]
    (is (= [] (differ/warnings plan)))
    (is (converges? old plan desired))))

(deftest an-implied-parent-another-op-will-create-is-not-mkdir-ed
  ;; art/corevector-fs#22, reproducer 2. `mv e a` makes "a" a directory,
  ;; so `write a/b` needs no implied `mkdir a` — but `plan/implied-mkdirs`
  ;; asked only whether "a" was a dir in `old` (it was a file), and the
  ;; `mkdir a` it synthesized has an `absent a` precondition that nothing
  ;; in the plan can satisfy.
  (let [old (sorted-map "a" (file-e 3) "e" (dir-e))
        desired (-> old
                    (editor/move "a" "d")
                    (editor/move "e" "a")
                    (editor/write-content "a/b" "content"))
        plan (differ/plan-diff old desired)]
    (is (= [] (differ/warnings plan)))
    (is (converges? old plan desired))))

;; ---------------------------------------------------------------------
;; art/corevector-fs#6 exit criterion: "differ property green" —
;; `simulate(plan-diff(a,b))` applied to `a` ≡ `b`, generative over random
;; edit sequences. Portable seed sweep (`corevector.fs.differ-gen`), same
;; shape as `corevector.fs.replay-test`'s wave-1 sweeps: no test.check
;; needed since `plan-diff` and `simulate` are both pure, so this runs on
;; every host (JVM Clojure, Babashka, clz) via this one namespace.
;;
;; The sweep excludes nothing: `differ-gen` generates every sequence the
;; `editor` fns accept, path-reuse shapes included. Those were held back
;; while `plan-diff`'s op ordering reasoned against the *old* snapshot
;; (art/corevector-fs#22, fixed by `plan/schedule`); the two reproducers
;; from that issue are pinned as unit tests above.
;;
;; 5000 seeds, not 2000: art/corevector-fs#22's residual op-ordering failures
;; lived at seeds 2048, 2804 — just past where the sweep used to stop.
(def ^:private property-seeds (range 5000))

(deftest plan-diff-simulate-round-trip-across-generated-edit-sequences
  (testing "simulate(plan-diff(old, desired)) converges to desired, for every generated case"
    (doseq [seed property-seeds]
      (let [{:keys [old desired]} (dg/gen-case seed)
            plan (differ/plan-diff old desired)]
        (is (= [] (differ/warnings plan)) (str "seed " seed " warnings"))
        (is (converges? old plan desired) (str "seed " seed " convergence"))
        ;; `check`/`simulate`/`dry-run`/`apply!` each run `canonical-order`
        ;; over whatever plan they're handed, so a plan-diff result that
        ;; isn't already a fixed point of it would be re-permuted (and
        ;; possibly re-broken) downstream — see `plan/schedule`.
        (is (= plan (plan/canonical-order plan)) (str "seed " seed " canonical fixed point"))))))
