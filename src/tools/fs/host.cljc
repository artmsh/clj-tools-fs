(ns tools.fs.host
  "Host adapter protocol: the only seam where `tools.fs` touches a real
  filesystem. The core (`tools.fs`, `tools.fs.plan`,
  `tools.fs.selector`) is pure data manipulation and has zero IO of its
  own; every syscall goes through an implementation of `Host` supplied by the
  caller as `(:host opts)`.

  Reference implementation: `tools.fs.host.jvm` (JVM Clojure + Babashka,
  both run on a JVM and share it). Second implementation:
  `tools.fs.host.clz`, on the lstat-level primitives art/clz#341 added
  for exactly this protocol — art/clj-tools-fs#1 decision 13's last leg,
  art/clj-tools-fs#28. Both are plain `.clj`, and code in this file and in
  `tools.fs`, `tools.fs.plan`, `tools.fs.selector` must stay
  host-adapter-free so it keeps loading and running on every host
  regardless of which adapter (if any) the caller supplies.")

(defprotocol Host
  "All paths are absolute strings, host-native separators (`/`). `Host`
  implementations never follow symlinks except where a method name says so."

  (lstat [host path]
    "Stat `path` itself (not what it points to). Returns a map with keys
    `:type` (:file :dir :symlink :other), `:size` `:mtime-ms` `:mode`
    `:nlink` `:ino` `:dev` (all present, all longs except `:type`/`:mode` —
    `:mode` is an int, the raw POSIX mode word including type bits), or nil
    if nothing exists at `path`.")

  (list-dir [host path]
    "Child basenames (strings, no path separators) directly under directory
    `path`, in unspecified order. `path` must be a directory per `lstat`.")

  (realpath [host path]
    "Canonicalize `path`, resolving symlinks and `.`/`..` — the one place a
    `Host` is allowed to follow links. `tools.fs/snapshot` calls this
    exactly once, on the root, before it starts lstat-walking.")

  (read-link [host path]
    "The verbatim target string of the symlink at `path` (not resolved,
    not joined against its parent).")

  (make-dir! [host path]
    "mkdir `path`. Throws if `path` exists or its parent does not.")

  (remove-dir! [host path]
    "rmdir `path`. Throws if `path` is not an empty directory.")

  (remove-file! [host path]
    "unlink `path` (file or symlink, never a directory).")

  (rename! [host from to]
    "Atomic, same-filesystem rename. No-replace: throws if `to` already
    exists. Both `from` and `to` must be within `host`'s writable scope.")

  (chmod! [host path mode]
    "Set `path`'s POSIX permission bits to `mode` (an int, same encoding as
    `lstat`'s `:mode` — permission bits only; implementations must not
    require or interpret the type bits `lstat` also packs into `:mode`).
    Unlike every other method here, this *does* follow a symlink at
    `path` to its target: POSIX `chmod(2)` always does, and unlike
    `set-mtime!` below there is no portable `lchmod`-equivalent (Linux
    exposes none at all; it's a BSD-only extension elsewhere) — so a
    caller `chmod!`ing a `:symlink` entry is chmod'ing what it points to.
    Charter decision 2's never-follow stance is about *resolution*
    (existence/type checks); this is a platform ceiling on this one
    write, not an exception to that.")

  (set-mtime! [host path mtime-ms]
    "Set `path`'s mtime to `mtime-ms` (epoch milliseconds, same encoding as
    `lstat`'s `:mtime-ms`). Acts on `path` itself, never what it points to
    — unlike `chmod!` above, this one has a real portable never-follow
    primitive to sit on (`utimensat(2)`'s `AT_SYMLINK_NOFOLLOW`, exposed
    by `java.nio.file`'s `LinkOption/NOFOLLOW_LINKS`).")

  (make-symlink! [host path target]
    "Create a symlink at `path` whose content is the verbatim string
    `target` — not resolved, not joined against any directory, not
    required to point at anything that exists (a dangling symlink is
    legal; charter decision 2 keeps resolution never-follow, so nothing
    here ever validates `target`). Throws if `path` already exists.")

  (write-file! [host path content durability]
    "Atomically create `path` with string `content` (UTF-8 — encoding is
    the Host's job precisely so this protocol, and everything above it,
    never has to touch a byte array): write to a tmp file in `path`'s own
    directory, apply `durability` (`:none`/`:fsync`/`:barrier`, see
    `tools.fs/host-capabilities`), then rename into place. Throws if
    `path` already exists.")

  (copy-file! [host from to durability]
    "Atomically create `to` as a byte-for-byte copy of `from`, same
    tmp+durability+rename discipline as `write-file!`. Throws if `to`
    already exists.")

  (read-file [host path]
    "Full UTF-8 string content of `path`, or nil if nothing exists there.
    Wave 2 (art/clj-tools-fs#5): backs journal replay and lock inspection
    — not part of the plan-algebra data path, which never reads content.")

  (append-file! [host path line durability]
    "Append string `line` to `path` (creating it if absent) and apply
    `durability` to the write, same enum as `write-file!`. Unlike
    `write-file!`, no-replace does not apply — this is the journal's one
    genuinely-append primitive, not a create.")

  (create-file! [host path content]
    "Atomically create `path` with string `content` (UTF-8), O_EXCL: throws
    if `path` already exists. Fsync'd unconditionally (lockfiles are small
    and this is the one write whose durability isn't caller-tunable) — used
    for the advisory per-journal lockfile, never plan data.")

  (process-id [host]
    "A string identifying this OS process, best-effort — used only as the
    `:pid` written into a lockfile for staleness diagnosis, never for
    anything security-sensitive.")

  (now-ms [host]
    "Current wall-clock time, epoch milliseconds — used for lockfile
    `:ts`/age, nowhere else.")

  (process-alive? [host pid]
    "Best-effort: is a process identified by `pid` (a `process-id` string)
    still running? Used only to help decide whether a lockfile is stale.
    Must default to `true` (\"assume alive\", i.e. *not* stale by this
    signal) whenever liveness can't be determined — a false negative here
    would let a live writer's lock be stolen out from under it, exactly
    what the advisory lock exists to prevent; a false positive only delays
    reclaiming a dead one, which the age-based signal still catches.")

  (capabilities [host]
    "This host's `tools.fs/host-capabilities` map.")

  (hash-file [host path alg]
    "Alg-tagged content-hash string (`tools.fs.hash/tag`, e.g.
    `\"blake3:<hex>\"`) of the regular file at `path`, or nil if nothing
    exists there. `alg` must be one of `(:hash-algs (capabilities
    host))` — art/clj-tools-fs#5, charter decision 7. Always reads the
    file's real bytes fresh; any memoization by `(alg, dev, inode, size,
    mtime)` is `tools.fs/with-attrs`'s job, not this method's — a
    `Host` has no snapshot to key a cache against.")

  (hash-string [host s alg]
    "Alg-tagged content-hash string, same tag format as `hash-file`, of
    the UTF-8 bytes of in-memory string `s` — no filesystem IO at all.
    `alg` must be one of `(:hash-algs (capabilities host))`, same
    constraint as `hash-file`. This is `tools.fs/merkle-hash`'s one
    seam into the host-scoped digest primitive (art/clj-tools-fs#6,
    slice 3): a directory's aggregate hash is computed by combining its
    already-known children hashes into a canonical string and hashing
    *that*, not by rereading any file's bytes a second time."))

(defprotocol DirStat
  "Optional batched readdir+stat, the fourth builtin charter
  art/clj-tools-fs#1 decision 13 asked of the clz runtime. A `Host` that
  also satisfies this lets `tools.fs/snapshot` read a directory's children
  in one call instead of `list-dir` then one `lstat` (plus one `read-link`
  per symlink) per child. A `Host` that does not is walked per-entry, and
  that walk is the reference semantics this must reproduce exactly."

  (list-dir-stat [host path]
    "Every child directly under directory `path` as a `[name entry]` pair,
    in unspecified order: `name` a basename as `list-dir` answers it,
    `entry` exactly what `lstat` would answer for that child, plus
    `:target` (what `read-link` would answer) on a `:symlink`. A child that
    vanishes between the directory read and its stat is omitted, as the
    per-entry walk omits one whose `lstat` answers nil. nil means this host
    cannot batch after all (its runtime lacks the primitive), and the
    caller falls back to the per-entry walk."))

(defprotocol Anchor
  "Optional: charter art/clj-tools-fs#1 decision 2's dirfd-anchored
  resolution (art/clj-tools-fs#41). `tools.fs/snapshot`, `apply!`,
  `recover!` and `rollback!` call `anchor` on their root when the host
  satisfies this, and use what it returns for that one call."

  (anchor [host root]
    "A `Host` equivalent to `host`, except that a path at or under `root`
    resolves by never-follow descent from `root` itself: every ancestor
    between `root` and the path's last component is opened relative to
    its parent and refused if it is a symlink, so a component swapped for
    a symlink after a `snapshot` cannot redirect a later read or write
    outside the tree. `root` is trusted as given, including any symlinks
    in its own path. Paths outside `root` (a journal, an external `copy`
    source) behave exactly as on `host`. Returns `host` itself when this
    host cannot anchor after all (its runtime lacks the primitives) or
    `root` does not exist."))
