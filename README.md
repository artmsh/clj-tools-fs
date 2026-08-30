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

## Running the tests

```sh
script/test-all.sh
```

## License

Apache License 2.0.
