(ns corevector.fs.editor
  "Value editors: pure snapshot-value -> snapshot-value edits with zero IO
  and no plan/apply cycle — `move`, `rewrite-names`, `write-content`. Each
  rewrites the sorted-map value directly (reusing the same
  subtree-carrying rewrite `corevector.fs.plan/apply-op-to-snapshot`'s
  `:mv` case uses, via the now-public `plan/subtree-range` /
  `plan/rewrite-prefix`) and records what it did as an *intent* entry in
  the snapshot's own Clojure metadata, building an accumulating intent
  log. `corevector.fs/plan-diff` (art/corevector-fs#6, slice 2) consults
  that log first, so a `move` recorded here always synthesizes as a real
  `mv` op — never degrades to a delete+create pair the way a blind
  content-hash diff against a hand-built `desired` value would. Charter
  decision 9.

  Metadata-preservation contract (load-bearing — read before adding a new
  snapshot-producing function anywhere in this codebase): the intent log
  lives under `::intent` in `(meta snap)`. It survives `assoc` / `dissoc`
  / `update` on the snapshot map on all three hosts — JVM and Babashka
  via standard Clojure `IObj` semantics, clz because its `assoc`/`dissoc`
  builtins explicitly propagate metadata via `preserveCollectionMeta`
  (`core.clj`'s `update` is `(assoc m k (f (get m k)))`, so it inherits
  the same guarantee). It does **not** survive anything that rebuilds the
  map from scratch — `corevector.fs/subtree`'s `into (sorted-map) ...)`
  chief among them. That's intentional, not an oversight: a sub-snapshot
  slice's intent history describes edits against the *whole* tree and is
  meaningless torn out of that context. Any new function that produces a
  snapshot value by rebuilding rather than `assoc`/`dissoc`-ing an
  existing one must document which side of this line it falls on."
  (:require [corevector.fs.plan :as plan]))

(defn intent-log
  "The accumulated vector of intent entries recorded on `snap` by `move` /
  `rewrite-names` / `write-content` calls, oldest first. `nil` if `snap`
  carries none (e.g. a freshly taken `corevector.fs/snapshot`, or one that
  passed through a metadata-dropping rebuild — see this namespace's
  docstring)."
  [snap]
  (::intent (meta snap)))

(defn- record [snap entry]
  (vary-meta snap update ::intent (fnil conj []) entry))

(defn- relocate
  "Shared prefix-rewrite behind `move` and `rewrite-names`: every entry in
  `from`'s subtree moves to the same relative position under `to`,
  carrying its own entry map (hash and all) unchanged."
  [snap from to]
  (when-not (contains? snap from)
    (throw (ex-info "fs/move: path not present in snap" {:path from})))
  (when (and (not= from to) (contains? snap to))
    (throw (ex-info "fs/move: destination already present in snap" {:to to})))
  (let [moved (seq (plan/subtree-range snap from))]
    (as-> snap s
      (reduce (fn [s [p _]] (dissoc s p)) s moved)
      (reduce (fn [s [p e]] (assoc s (plan/rewrite-prefix p from to) e)) s moved))))

(defn move
  "Relocates `from` (file or whole directory subtree) to `to` in `snap`'s
  value. A directory move carries its entire subtree with it, same as a
  real `mv` — this is the same rewrite `plan/apply-op-to-snapshot`'s
  `:mv` case performs, just without a preceding `plan/check`: `to`'s
  parent need not already exist as a `:dir` in `snap` (bulk-restructure
  callers routinely move into not-yet-existing destinations — charter
  design example 6 — and it's `plan-diff`'s job, not this function's, to
  work out the implied `mkdir`). Records `{:type :move :from :to}`.
  Throws if `from` is absent, or if `to` is already present."
  [snap from to]
  (record (relocate snap from to) {:type :move :from from :to to}))

(defn rewrite-names
  "Renames `from`'s basename in place, to `new-name` — same directory,
  new final path segment (`\"a/b/old.txt\"` -> `\"a/b/new.txt\"`).
  Narrower than `move`: for relocating to a different parent, use `move`
  (bulk relocation is `reduce`-ing `move` over a selector — see the
  README's bulk-restructure walkthrough — `rewrite-names` doesn't
  duplicate that). One `{:type :rewrite-name :from :to}` intent per call,
  so bulk basename edits driven by `reduce` still get per-path
  granularity in the intent log, which `plan-diff` needs to emit one `mv`
  per renamed path. Throws under the same conditions as `move`."
  [snap from new-name]
  (let [parent (plan/parent-path from)
        to (if (= parent "") new-name (str parent "/" new-name))]
    (record (relocate snap from to) {:type :rewrite-name :from from :to to})))

(defn write-content
  "Sets `path`'s desired content to the UTF-8 string `content` in `snap`'s
  value, as a `:file` entry shaped exactly like `simulate` would produce
  for a real `plan/write` (`plan/default-file-entry`) — so a `desired`
  snapshot built purely from value editors is directly convergent under
  `plan-diff` + `simulate`, no special-casing needed. Records
  `{:type :write-content :path :content}`, carrying the real bytes:
  nothing else about a snapshot *value* holds file content, and
  `plan-diff` needs them to build a real `plan/write` op."
  [snap path content]
  (-> snap
      (assoc path (plan/default-file-entry (plan/utf8-byte-length content)))
      (record {:type :write-content :path path :content content})))
