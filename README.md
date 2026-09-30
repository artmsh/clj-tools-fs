# clj-tools-fs

`tools.fs` is a tri-target filesystem query/modify DSL for Clojure: walk
a subtree into an immutable sorted-map **snapshot**, query it with `subseq`
range algebra or a compiled selector AST, and build mutations as a **plan**
that four interpreters can run over — `check` (zero-IO conflict scan),
`dry-run`, `simulate` (pure snapshot → snapshot, the correctness oracle), and
`apply!` (journaled, preconditioned). See the charter for the full design and
decision log: art/clj-tools-fs#1 (clj-tools-fs#1).

## Hosts

Every syscall goes through a `tools.fs.host/Host` adapter, supplied by the
caller as `(:host opts)`. The core — `tools.fs`, `plan`, `selector`, the
differ, `folding`, the journal record format — is pure `.cljc` with no IO of
its own, and runs unmodified on all three runtimes.

| Host          | Status    | Adapter                | `:durability-max` | `:hash-algs`        | `:parallel-hash?` | `:resolution` |
| ------------- | --------- | ---------------------- | ----------------- | ------------------- | ----------------- | ------------- |
| JVM Clojure   | reference | `tools.fs.host.jvm`    | `:barrier`        | vendored BLAKE3, JDK SHA-256 | yes      | `:path`       |
| Babashka      | supported | `tools.fs.host.jvm`    | `:barrier`        | same (bb is a JVM)  | yes               | `:path`       |
| clz | supported | `tools.fs.host.clz` | `:barrier` | Zig-accelerated BLAKE3 + SHA-256 | no — clz has no threads | `:dirfd` |

The two adapters are separate plain `.clj` files, never required from the
`.cljc` core, so each runtime loads only the one it can run. clz's sits on
the lstat-level primitives art/clz#341 (clz#341)
added for this protocol (clz v49+); on an older clz the core still loads and
`script/test-all.sh` skips that one leg rather than failing it.

`:resolution :dirfd` is charter decision 2's hardening
(#41 (clj-tools-fs#41)). On clz with directory
handles (art/clz#492 (clz#492)), `snapshot`,
`apply!`, `recover!` and `rollback!` resolve every path under their root by
never-follow descent from the root's own handle. A directory swapped for a
symlink between `snapshot` and `apply!` is refused with `{:reason
:symlink-ancestor}` instead of redirecting the write outside the tree.
`java.nio` has no `*at()` family, so the JVM/bb host stays `:path`, and so
does a clz that predates the handles.

The oracle — `apply!` + re-snapshot ≡ `simulate` — is replayed over the same
committed corpus against a *real* filesystem on every host
(`tools.fs.oracle-replay`, driven from each host's own test namespace), which
is what keeps "supported" from meaning "loads".

## Case folding (`:case-mode :auto`)

Whether `Readme.md` and `README.md` are one file or two is a property of the
mounted volume, not of the OS — an APFS volume can be either, and a mount
below your root can differ from it. So `check` and `select` take a
`:case-mode`, and `:auto` answers it by *probing*, without writing anything:

```clojure
(fs/check snap plan {:case-mode :auto :host h :root root})
;; case-collision conflicts appear only if this volume actually folds

(fs/probe-folding h root)
;; => {:tier :unicode :evidence {:ascii :folds :unicode :folds} :dir "/…"}
```

The probe reads names already in the directory, `lstat`s a differently-cased
spelling of each and compares `(dev, ino)` identity — no create/stat/unlink
dance in a tree you have not decided to touch. It runs once per `check` call,
not once per comparison.

Two rules worth knowing. Ties break toward the **wider** fold: over-folding
costs a spurious conflict you can see and dismiss, under-folding silently
loses a file, so `:ascii` is reported only on positive evidence that a
non-ASCII name did *not* fold. And a directory with nothing to probe (empty,
or no cased names) is `:unknown`, which `:auto` **throws** on rather than
defaulting — pass an explicit `:case-mode` there. See
`tools.fs.folding` for the known limits, normalization included.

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

See `tools.fs.journal` and `fs/apply!`/`fs/recover!`'s docstrings for the
record format, lock-staleness rules, and durability semantics.
Art/clj-tools-fs#5 is the crash-injection suite backing this: every
generated plan is killed at every op boundary and `recover!`'d, checked
against `simulate`'s oracle.

## Content hashing and dedupe

`tools.fs/with-attrs` enriches a snapshot's `:file` entries with a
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
clause fails rather than passing on missing data. See `tools.fs.plan`'s
`rm` and `tools.fs/with-attrs` docstrings for the full memoization
and parallelism contract — art/clj-tools-fs#5, charter decision 7.

## Value editors and the intent log

`tools.fs.editor`'s `move`/`rewrite-names`/`write-content` are pure
snapshot-value edits: they don't touch disk, they record *intent* (via
`tools.fs/intent-log`, metadata on the returned snapshot) so
`fs/plan-diff` can later tell "renamed" from "coincidentally deleted here,
created there" without guessing from content hashes alone.

```clojure
(require '[tools.fs :as fs] '[clojure.string :as str])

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
above, art/clj-tools-fs#6 slice 5.

The convergence check above isn't only spot-checked by hand:
`tools.fs.differ-test`'s
`plan-diff-simulate-round-trip-across-generated-edit-sequences` sweeps
2000 deterministic seeds (`tools.fs.differ-gen`, portable, no
test.check — same shape as the wave-1 oracle's replay sweeps), each a
random `move`/`rewrite-names`/`write-content` sequence against a
synthetic tree, asserting `simulate(plan-diff(old, desired))` converges
to `desired` with zero warnings every time — art/clj-tools-fs#6's
"differ property green" exit criterion. Building this sweep surfaced (and
fixed) a real `consume-intents` bug: a `write-content` reoccupying a path
an earlier `move` in the same log had vacated used to check `old` for
whether it needed a preceding `rm`, instead of the log's own running
state; that shape is now pinned as a dedicated regression test and stays
in the sweep. It also surfaced a second, separate bug — op *ordering*
rather than intent consumption (art/clj-tools-fs#22): `plan-diff`'s
removals-first reorder, and its implied-parent-mkdir pass, both reasoned
about `old` rather than about what an earlier op in the same emitted plan
had already done, so reusing a path an earlier `move` touched could emit a
plan `simulate` never converged on. Ordering is now derived by
`plan/schedule`, which threads a virtual snapshot through the assembled
ops — placing each only once its own `:pre` holds, and synthesizing a
parent `mkdir` at the moment one turns out to be missing — so the sweep
excludes no legal edit sequence at all.

## Mirror (`fs/reconcile`)

`fs/reconcile` is a *two-tree* diff — `(src-snap, dst-snap, opts) -> plan`
that makes `dst` structurally match `src` — unlike `plan-diff`'s one-tree
before/after. No rename-detection: a path missing on one side is always a
plain create or delete. See `tools.fs.reconcile`'s namespace docstring
for the full `opts` contract (`:same` projection ladder, `:filter`,
`:protect`, `:extraneous`, Merkle-clean subtree skip, type-change warnings).

```clojure
(require '[tools.fs :as fs])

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
           {:host h :journal "/Volumes/backup/.clj-tools-fs-journal"})
;; crash mid-plan (kill -9, host error) leaves the journal's :done
;; records as the source of truth — no re-checking preconditions, no
;; guessing which failures mean "already did this":
(fs/recover! "/Volumes/backup/notes"
             {:host h :journal "/Volumes/backup/.clj-tools-fs-journal"})
;; => {:status :ok :completed [...]}    resumed at the first undone op,
;;                                      never re-ran what already landed

;; convergent: re-snapshot both sides, reconcile again -> []
```

Ran end to end against real temp trees — `fs/dry-run`, an `fs/apply!`
crashed mid-plan via a syscall-boundary fault injection (same technique
art/clj-tools-fs#5's crash-injection suite uses), then `fs/recover!`
resuming and completing — confirming: the plan above (delete the
unprotected extraneous file, recopy the changed one, create the missing
one), the protected `local/keep.txt` survives untouched throughout, and
reconciling again afterward returns `[]`. art/clj-tools-fs#6 slice 5
exit criterion.

## Standing queries (`fs/live!`)

`tools.fs.watch` turns a subtree into a stream of **snapshot deltas** —
`{:entered :exited :changed}`, computed by diffing two snapshots. Consumers
never see filesystem events, only deltas; that is what lets a native watcher
(FSEvents, `WatchService`) ship later as a pure latency upgrade without an
API change. Charter decision 10.

The portable core is *pull*-shaped: a watcher is a plain value and `poll!`
is an ordinary function, so all of the delta logic runs on JVM Clojure,
Babashka and clz alike, and is tested with a fake clock and no threads.

```clojure
(require '[tools.fs.watch :as watch])

(def w (watch/watcher {:host h :root "/Users/art/notes"}))
;; ... something writes c.md ...
(let [[w' delta] (watch/poll! w)]
  delta)
;; => {:entered {"c.md" {:type :file :size 5 ...}}
;;     :exited  {} :changed {} :full? true}
;; poll! again with w' and nothing changed => an empty delta
```

The interval loop lives in `tools.fs.watch.driver` — plain `.clj`,
JVM/bb only, since a loop needs a thread and a sleep (same fencing as
`tools.fs.host.digest`). The clz host (`tools.fs.host.clz`) keeps
every semantic and just calls `poll!` from whatever scheduler it has.

```clojure
(require '[tools.fs.watch.driver :as live])

(def handle (live/live! {:host h :root root :interval-ms 50}
                        (fn [delta] (prn delta))))
;; each non-empty delta, as they landed:
;; {:entered ("notes/b.md") :exited nil       :changed ("notes")       :full? true}
;; {:entered nil            :exited nil       :changed ("notes/a.md")  :full? true}
;; {:entered nil            :exited ("notes/b.md") :changed ("notes")  :full? true}
(live/stop! handle)
```

Note the `"notes"` directory itself showing up as `:changed`: creating and
deleting a child bumps its parent's mtime, and a delta reports what the
snapshot says, not what it guesses you meant. `:same` picks which entry keys
count (default `[:type :size :mtime-ms :mode :target]` — deliberately not
`:ino`, which every atomic rewrite changes); pass `:same [:type :size :hash]`
with `:attrs? true` for content-truth deltas, and a shared `:cache` atom so
polling a quiet tree doesn't re-hash it every interval.

A native tier feeds **hints**, never deltas: `{:kind :touched :path dir}`
narrows the next `poll!`'s rescan to that directory once it has been quiet
for `:debounce-ms`, and `{:kind :overflow}` — what every kernel event queue
eventually reports — discards the narrowing and forces a full rescan. A
dropped or duplicated hint therefore costs latency or CPU, never
correctness: the snapshot comparison is the source of truth on every path.
`:mode :hinted` opts into that narrowing; the default `:mode :poll` (the
`:watch-tier :poll` every host reports today) rescans the root every time.

Ran end to end on both JVM Clojure and Babashka against a real temp tree —
the deltas above are that run's actual output, `live/snap` stays a real
sorted-map throughout, and the pull API reproduces the same deltas with no
thread involved. art/clj-tools-fs#7, `fs/live!` slice.

## Relations (`fs/relation`)

`tools.fs.relational` projects a snapshot into a **set of tuples**, so
questions that are relational can be asked with relational algebra instead of
a hand-rolled fold. It is the one namespace in this library with a
dependency — [corevector-relational][rel] — and the dependency is optional
and one-way: nothing in the core requires it, so a consumer who never loads
this namespace never sees it on the classpath. It has its own `:relational`
alias, its own test runner, and its own (skippable) legs in
`script/test-all.sh`.

[rel]: corevector-relational

```clojure
(require '[tools.fs :as fs]
         '[tools.fs.host.jvm :as jvm]
         '[tools.fs.relational :as rel])

(def snap (fs/snapshot root {:host (jvm/host)}))
(def r (rel/relation snap))

(first (filter #(= "a/README.md" (:path %)) r))
;; {:path "a/README.md" :parent "a" :name "README.md" :depth 2
;;  :type :file :size 2 :mtime-ms 1756... :mode 420 :target nil :hash nil}
```

Every tuple carries every key in `rel/header`, `nil` where the entry does not
have one. That uniformity is load-bearing rather than tidy: `divide`, `join`
and `project` all derive their header from `(first rel)`, so one ragged tuple
silently changes the question being asked.

The headline question is **relational division** — "which directories contain
*all* of these?":

```clojure
(rel/contains-all r ["build.edn" "README.md"])   ;=> #{"a"}
(rel/contains-all r ["build.edn" "src"])         ;=> #{"a" "b"}
```

`contains-all` projects to `[:parent :name]` before dividing, and that
projection is the whole reason it is a function rather than a line in this
README. `divide` derives the quotient header as *everything not in the
divisor*, so dividing the full header by `#{{:name "build.edn"}}` asks for
(parent, size, mtime, mode, …) combinations shared by every name — reliably
empty, and wrong in a way that looks like a legitimate answer.

### Live views

A view can be **maintained** from `fs/live!` deltas rather than recomputed
per poll, and the reason is an exact correspondence rather than an analogy: a
Z-set is `{tuple -> weight}`, and a watch delta is precisely a set of `+1`s
(`:entered`), `-1`s (`:exited`) and `-1`/`+1` pairs (`:changed`).

```clojure
(def v (rel/view snap {:select #(= :file (:type %)) :project [:parent :name]}))

(sort-by (juxt :parent :name) (:rel v))
;; ({:parent "a" :name "README.md"} {:parent "a" :name "build.edn"}
;;  {:parent "b" :name "build.edn"})

;; ... a README.md appears under b/ ...
(let [[v' delta] (rel/step v (second (watch/poll! w)))]
  delta                                            ;=> {{:parent "b" :name "README.md"} 1}
  (rel/contains-all (:base v') ["build.edn" "README.md"]))
;;=> #{"a" "b"}
```

Weights summing is what makes this trustworthy in the other direction too. A
file whose `:size` moved is a `:changed` entry, but under a `[:parent :name]`
projection the `-1` and `+1` land on the *same* tuple, cancel, and the view is
not touched at all — a poll it cannot see costs it nothing.

The suite asserts the property that actually matters: after every single edit
in a sequence, the stepped view equals one recomputed from scratch.

Ran end to end on JVM Clojure and Babashka against a real temp tree — the
outputs above are that run's; the suite behind them is green on clz too (the
walkthrough itself is not, it opens a real directory through JVM interop).
art/clj-tools-fs#7, `fs/relation` slice.

## Typed filestores (`dirspec`)

`tools.fs.dirspec` says what a directory tree is *allowed to contain*,
the way `clojure.spec`'s `s/cat` says what a sequence is allowed to contain —
as a regular expression, here over a directory's entries in sorted-name
order. It is the second optional dependency ([clj-tools-parsers][par], the
Brzozowski derivative engine), wired exactly like `fs/relation`'s: its own
alias, runner and skippable legs, and nothing in the core requires it.

[par]: https://github.com/artmsh/clj-tools-parsers

```clojure
(require '[tools.fs.dirspec :as ds])

(def spec
  {:entries [:cat [:file "README.md"]
                  [:file "deps.edn"]
                  [:dir "src" {:entries [:+ [:file "*.clj"]]}]]})

(:ok? (ds/conform snap spec))                    ;=> true
```

A regex rather than a list of predicates because "exactly one `deps.edn`, at
most one README, at least one `.clj`" is a statement about **arity and
alternation**, and a bag of predicates loses precisely that — nothing in it
stops a second `deps.edn`. Forms are `[:cat …]`, `[:alt …]`, `[:* x]`,
`[:+ x]`, `[:? x]`, and the matchers `[:file glob]`, `[:dir glob]`,
`[:dir glob subspec]`, `[:symlink glob]`, `[:entry glob]` (any type). A type
mismatch is a violation, not a near-miss: `[:file "src"]` does not match a
directory named `src`.

`conform` returns the **bindings** as well as the verdict — which entry
satisfied which matcher, which is also how it knows what to recurse into:

```clojure
(get (:bindings (ds/conform snap spec)) "")
;; [{:name "README.md" :matcher [:file "README.md"] :type :file}
;;  {:name "deps.edn"  :matcher [:file "deps.edn"]  :type :file}
;;  {:name "src"       :matcher [:dir "src" {...}]  :type :dir}]
```

### It never throws

Not "rarely". A violation is an ordinary value, keyed by the same paths the
snapshot uses, so an error's location is read exactly like an entry's:

```clojure
;; a stray notes.txt appears
(:errors (ds/conform snap spec))
;;=> {"" {:reason :no-match
;;        :entries ["README.md" "deps.edn" "notes.txt" "src"]
;;        :spec [:cat ...]}}

(:errors (ds/conform snap {:entries [:bogus]}))
;;=> {"" {:reason :invalid-spec :message "dirspec: unknown spec form" ...}}
```

The engine has three ways to raise — an invalid grammar, `:max-states`
exceeded, and this namespace's own limit (a directory with more entries than
the private-use area has codepoints, since each directory's entries *are* its
alphabet) — and all three come back as `:reason`s. The caller asking "does
this tree conform?" is not in an exceptional situation when the answer is no.
A directory whose own entries do not match is not recursed into: bindings
under a failure would be guesses.

### `materialize` scaffolds, it does not write

```clojure
(ds/materialize {:entries [:cat [:file "deps.edn"]
                                [:dir "src" {:entries [:cat [:file "core.clj"]]}]]})
;;=> [{:op :write :path "deps.edn" ...}
;;    {:op :mkdir :path "src" ...}
;;    {:op :write :path "src/core.clj" ...}]
```

A plan, in `fs/canonical-order`, for `fs/apply!` to run — the same zero-IO
shape `fs/plan-diff` and `fs/reconcile` have, so a skeleton can be inspected
or `fs/dry-run`'d before anything touches a disk. Only what the spec
*requires* is built; optional and repeated pieces, and any matcher whose glob
is a pattern rather than a name, are left out and listed by `ds/notes`,
because "which of these did you want" is the caller's question.

An alternation is the exception, because it is not optional — `[:alt a b]`
requires one of its branches, so skipping it would hand back a skeleton that
is knowably non-conformant. The left branch is built (the derivative engine's
own tie-break) and the choice recorded. That leaves exactly one note meaning
"this will not conform", `:non-literal-glob`, so a spec whose matchers are all
literal names materializes into a tree that conforms to it — asserted in the
suite, not asserted by this paragraph.

Ran end to end on JVM Clojure and Babashka against a real temp tree — the
outputs above are that run's; the suite behind them is green on clz too (the
walkthrough itself is not, it opens a real directory through JVM interop).
art/clj-tools-fs#7, dirspec slice.

## Running the tests

```sh
script/test-all.sh
```

Four legs by default — JVM Clojure, its test.check oracle, Babashka and clz
(whose leg picks up `tools.fs.host.clz-test` when the runner's clz is v49+,
and says so when it skips it) — plus three more for each optional companion — `fs/relation` when a
`../corevector-relational` checkout is present, dirspec when
`../clj-tools-parsers` is. Without them those sections report `skipped` and
the rest still runs green.

## License

Apache License 2.0.
