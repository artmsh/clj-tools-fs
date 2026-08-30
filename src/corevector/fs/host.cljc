(ns corevector.fs.host
  "Host adapter protocol: the only seam where `corevector.fs` touches a real
  filesystem. The core (`corevector.fs`, `corevector.fs.plan`,
  `corevector.fs.selector`) is pure data manipulation and has zero IO of its
  own; every syscall goes through an implementation of `Host` supplied by the
  caller as `(:host opts)`.

  Reference implementation: `corevector.fs.host.jvm` (JVM Clojure + Babashka,
  both run on a JVM and share it). No clz implementation yet — clz's `clz.fs`
  namespace has no lstat-level primitives (mode/ino/dev/nlink, or a
  non-follow `exists?`); see art/corevector-fs#1 decision 13 and
  art/clz#152's follow-ups. Code in this file and in `corevector.fs`,
  `corevector.fs.plan`, `corevector.fs.selector` must stay host-adapter-free
  so it keeps loading and running on clz regardless.")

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
    `Host` is allowed to follow links. `corevector.fs/snapshot` calls this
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

  (write-file! [host path content durability]
    "Atomically create `path` with string `content` (UTF-8 — encoding is
    the Host's job precisely so this protocol, and everything above it,
    never has to touch a byte array): write to a tmp file in `path`'s own
    directory, apply `durability` (`:none`/`:fsync`/`:barrier`, see
    `corevector.fs/host-capabilities`), then rename into place. Throws if
    `path` already exists.")

  (copy-file! [host from to durability]
    "Atomically create `to` as a byte-for-byte copy of `from`, same
    tmp+durability+rename discipline as `write-file!`. Throws if `to`
    already exists.")

  (capabilities [host]
    "This host's `corevector.fs/host-capabilities` map."))
