# corevector-fs

`corevector.fs` is a tri-target filesystem query/modify DSL for Clojure: walk
a subtree into an immutable sorted-map **snapshot**, query it with `subseq`
range algebra or a compiled selector AST, and build mutations as a **plan**
that four interpreters can run over — `check` (zero-IO conflict scan),
`dry-run`, `simulate` (pure snapshot → snapshot, the correctness oracle), and
`apply!` (journaled, preconditioned). See the charter for the full design and
decision log: art/corevector-fs#1 (clj-tools-fs#1).

## Hosts

| Host          | Status      |
| ------------- | ----------- |
| JVM Clojure   | reference   |
| Babashka      | supported   |
| clz | supported |

One source tree (`.cljc`, zero-dep core) runs unmodified on all three.

## Crash recovery

`apply!` takes an optional `:journal path` (`path` outside the tree being
journaled): an append-only, fsync'd-per-op-boundary EDN log plus an advisory
per-journal lockfile (O_EXCL, stale-by-pid-or-age) that refuses a concurrent
overlapping `apply!` rather than leaving it undefined.

```clojure
(fs/apply! root plan {:host h :journal "/var/lib/myapp/plan.journal"})
```

If the process dies mid-plan — crash, kill, an unexpected host error —
`fs/recover!` resumes from exactly the journal's last `:done` op-boundary
record, never re-executing what already ran:

```clojure
(fs/recover! root {:host h :journal "/var/lib/myapp/plan.journal"})
;; => {:status :ok :completed [...]}            plan finished
;;    {:status :aborted ...}                     real drift hit mid-resume
;;    {:status :already-complete}                nothing to do, safe to call twice
;;    {:status :nothing-to-recover}              no journal, or none started
```

See `corevector.fs.journal` and `fs/apply!`/`fs/recover!`'s docstrings for the
record format, lock-staleness rules, and durability semantics.
Art/corevector-fs#5 is the crash-injection suite backing this: every
generated plan is killed at every op boundary and `recover!`'d, checked
against `simulate`'s oracle.

## Content hashing and dedupe

`corevector.fs/with-attrs` enriches a snapshot's `:file` entries with a
content-hash `:hash` (default vendored `:blake3`, `:sha-256` selectable),
memoized by `(alg, dev, inode, size, mtime)` so a repeat scan only
rehashes what actually changed:

```clojure
(let [snap (fs/with-attrs (fs/snapshot root {:host h}) {:host h :root root})
      dupes (->> (fs/entries snap)
                 (filter (fn [[_ e]] (= :file (:type e))))
                 (group-by (fn [[_ e]] (:hash e)))
                 (vals)
                 (filter #(< 1 (count %))))]
  ;; each element of `dupes` is a seq of [path entry] pairs sharing one hash
  dupes)
```

A hash found during that scan is a *candidate* signal, not a green light —
content can change between the scan and the moment a plan actually runs.
`rm`'s `:verify :bytes` closes that window: it adds a hash-provenance
`:pre` clause that `apply!` checks live, by re-reading the file's real
bytes immediately before the syscall, not by trusting the snapshot's
(possibly stale) `:hash`.

Which duplicate to keep is a policy decision this library doesn't make for
you — `group-by`'s grouping order is unspecified. The example below picks
the lexically-first path to keep, deterministically, and removes the rest:

```clojure
(let [group (sort-by first (first dupes))
      [_keep-path _] (first group)
      [dupe-path dupe-entry] (second group)
      plan [(fs/rm dupe-path {:verify :bytes :hash (:hash dupe-entry)})]]
  (fs/apply! root plan {:host h}))
;; => {:status :ok ...}                      content still matched, removed
;;    {:status :aborted :failure {:clause {:kind :hash ...}} ...}
;;                                            content drifted since the scan — never deleted
```

`check` (the zero-IO scan) judges a `:hash` clause the same conservative
way: it only passes against a snapshot that was itself put through
`with-attrs` — an un-enriched entry has no `:hash` to compare, so the
clause fails rather than passing on missing data. See `corevector.fs.plan`'s
`rm` and `corevector.fs/with-attrs` docstrings for the full memoization
and parallelism contract — art/corevector-fs#5, charter decision 7.

## Value editors and the intent log

`corevector.fs.editor`'s `move`/`rewrite-names`/`write-content` are pure
snapshot-value edits: they don't touch disk, they record *intent* (via
`corevector.fs/intent-log`, metadata on the returned snapshot) so
`fs/plan-diff` can later tell "renamed" from "coincidentally deleted here,
created there" without guessing from content hashes alone.

```clojure
(require '[corevector.fs :as fs] '[clojure.string :as str])

(defn- ext [path]
  (let [i (str/last-index-of path ".")]
    (if i (subs path (inc i)) "misc")))

(defn organize [snap]
  (reduce (fn [s [path e]]
            (if (and (= :file (:type e)) (not (str/includes? path "/")))
              (fs/move s path (str (ext path) "/" path))
              s))
          snap
          (fs/entries snap)))

(def snap (fs/snapshot "/Users/art/Downloads" {:host h}))
(def plan (fs/plan-diff snap (organize snap)))
(fs/plan-diff-warnings plan)
;; => [] — every move is intent-logged, so plan-diff never has to guess

(fs/dry-run snap plan {:host h})
;; => {:ok? true
;;     :items [{:line "+d jpg" ...} {:line "+d pdf" ...} {:line "+d txt" ...}
;;             {:line "~f IMG_0042.jpg -> jpg/IMG_0042.jpg" ...}
;;             {:line "~f IMG_0099.jpg -> jpg/IMG_0099.jpg" ...}
;;             {:line "~f invoice.pdf -> pdf/invoice.pdf" ...}
;;             {:line "~f notes.txt -> txt/notes.txt" ...}]}

(fs/apply! "/Users/art/Downloads" plan {:host h})
;; => {:status :ok ...}

;; convergent: recompute `organize` against a fresh snapshot of the same
;; tree and plan-diff returns [] — nothing left to do
(let [snap2 (fs/snapshot "/Users/art/Downloads" {:host h})]
  (= [] (fs/plan-diff snap2 (organize snap2))))
;; => true
```

Ran against a real temp tree (`IMG_0042.jpg`, `IMG_0099.jpg`, `invoice.pdf`,
`notes.txt`) to confirm the exact `dry-run`/`apply!`/convergence sequence
above, art/corevector-fs#6 slice 5.

The convergence check above isn't only spot-checked by hand:
`corevector.fs.differ-test`'s
`plan-diff-simulate-round-trip-across-generated-edit-sequences` sweeps
2000 deterministic seeds (`corevector.fs.differ-gen`, portable, no
test.check — same shape as the wave-1 oracle's replay sweeps), each a
random `move`/`rewrite-names`/`write-content` sequence against a
synthetic tree, asserting `simulate(plan-diff(old, desired))` converges
to `desired` with zero warnings every time — art/corevector-fs#6's
"differ property green" exit criterion. Building this sweep surfaced (and
fixed) a real `consume-intents` bug: a `write-content` reoccupying a path
an earlier `move` in the same log had vacated used to check `old` for
whether it needed a preceding `rm`, instead of the log's own running
state; that shape is now pinned as a dedicated regression test and stays
in the sweep. One narrower shape stays out of the sweep and is tracked as
its own open issue, art/corevector-fs#22: a `write-content`/`move` reusing
a path any *other* `move` in the same log already touched can still hit
an op-ordering bug in `plan-diff` itself (its removals-first reorder, and
separately `plan/implied-mkdirs`, both reason about `old`, not about what
an earlier op in the same emitted plan already did).

## Mirror (`fs/reconcile`)

`fs/reconcile` is a *two-tree* diff — `(src-snap, dst-snap, opts) -> plan`
that makes `dst` structurally match `src` — unlike `plan-diff`'s one-tree
before/after. No rename-detection: a path missing on one side is always a
plain create or delete. See `corevector.fs.reconcile`'s namespace docstring
for the full `opts` contract (`:same` projection ladder, `:filter`,
`:protect`, `:extraneous`, Merkle-clean subtree skip, type-change warnings).

```clojure
(require '[corevector.fs :as fs])

(def src-snap (fs/with-attrs (fs/snapshot "/Users/art/notes" {:host h})
                              {:host h :root "/Users/art/notes"}))
(def dst-snap (fs/with-attrs (fs/snapshot "/Volumes/backup/notes" {:host h})
                              {:host h :root "/Volumes/backup/notes"}))

(def plan
  (fs/reconcile src-snap dst-snap
                {:src-root "/Users/art/notes"
                 :same [:size :hash]                     ; projection ladder
                 :filter [[:- "**/.git/**"] [:+ "**"]]   ; rsync-style, ordered
                 :protect ["local/**"]                   ; never deleted
                 :extraneous :delete}))

(fs/dry-run dst-snap plan {:host h})
;; => {:ok? true
;;     :items [{:line "-f a.txt" ...}      ; content differs: rm...
;;             {:line "-f old.txt" ...}    ; extraneous, unprotected
;;             {:line "+f a.txt" ...}       ; ...then recopy (no
;;             {:line "+f b.txt" ...}       ;  rename-detection here)
;;             {:line "+f local/scratch.txt" ...}]}
;; local/keep.txt never appears — :protect exempted it before extraneous
;; deletion was even considered. Run `fs/merkle-hash` over both snapshots
;; first (not shown above) and a subtree with an equal dir-level :hash on
;; both sides is skipped without being walked at all — the plan is
;; unaffected here since every changed path already sits outside any
;; Merkle-clean subtree, but it's the mechanism that keeps `reconcile`
;; cheap on a mostly-unchanged tree.

(fs/apply! "/Volumes/backup/notes" plan
           {:host h :journal "/Volumes/backup/.corevector-fs-journal"})
;; crash mid-plan (kill -9, host error) leaves the journal's :done
;; records as the source of truth — no re-checking preconditions, no
;; guessing which failures mean "already did this":
(fs/recover! "/Volumes/backup/notes"
             {:host h :journal "/Volumes/backup/.corevector-fs-journal"})
;; => {:status :ok :completed [...]}    resumed at the first undone op,
;;                                      never re-ran what already landed

;; convergent: re-snapshot both sides, reconcile again -> []
```

Ran end to end against real temp trees — `fs/dry-run`, an `fs/apply!`
crashed mid-plan via a syscall-boundary fault injection (same technique
art/corevector-fs#5's crash-injection suite uses), then `fs/recover!`
resuming and completing — confirming: the plan above (delete the
unprotected extraneous file, recopy the changed one, create the missing
one), the protected `local/keep.txt` survives untouched throughout, and
reconciling again afterward returns `[]`. art/corevector-fs#6 slice 5
exit criterion.

## Running the tests

```sh
script/test-all.sh
```

## License

Apache License 2.0.
