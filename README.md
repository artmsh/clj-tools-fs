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

## Running the tests

```sh
script/test-all.sh
```

## License

Apache License 2.0.
