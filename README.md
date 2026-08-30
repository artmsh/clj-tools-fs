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

## Running the tests

```sh
script/test-all.sh
```

## License

Apache License 2.0.
