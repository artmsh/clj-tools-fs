(ns tools.fs.host.clz
  "`tools.fs.host/Host` implementation on clz's own `fs`/`crypto`/`hex`/`sys`
  builtins — the third host of charter art/clj-tools-fs#1 decision 13
  (\"JVM-first reference, bb second, clz host last\"), art/clj-tools-fs#28.

  Plain `.clj`, fenced exactly like `tools.fs.host.jvm` is, and for the
  mirror-image reason: every call in here resolves against builtins only clz
  has, so a JVM or Babashka load would fail at the first `fs/lstat`. Nothing
  in the portable `.cljc` core requires this namespace; `clz test` loads it
  only through `tools.fs.host.clz-test`, which `script/test-all.sh` runs on
  the clz leg alone.

  The primitives this sits on landed upstream in art/clz#341 / art/clz#342
  (clz v49): `fs/lstat`, `fs/realpath`, `fs/read-link`, `fs/symlink!`,
  `fs/set-mtime!`, `fs/remove-dir!`, `fs/write-atomic!`, `fs/copy-atomic!`,
  `fs/create-exclusive!`, `fs/append!`, `fs/hash-file`, `crypto/blake3`,
  `crypto/sha256`, `hex/encode`, `sys/self-pid`, `sys/process-alive?`. Call
  `available?` below rather than assuming them — a clz older than that
  loads this file fine and only fails when a method runs.

  `fs/list-dir-stat` (art/clz#352, clz v51) is newer still, and optional:
  it backs `tools.fs.host/DirStat`, decision 13's batched readdir+stat.
  `host` probes for it once (`batched-walk?`) and a v49/v50 host answers nil
  from `list-dir-stat`, so `tools.fs/snapshot` walks per-entry there
  instead of failing. What batching buys is not speed (upstream measured
  the two within a millisecond per 3000 entries) but one value per child
  and a child `lstat`/`readlink` anchored on the directory's own fd rather
  than re-walking the full path.

  Four protocol contracts are *not* free here and are enforced in this
  namespace rather than by the builtin underneath:

  - `make-dir!` must throw when `path` exists or its parent does not;
    `fs/make-dir!` is mkdir-p and silently succeeds in both cases.
  - `rename!` is documented no-replace, and POSIX `rename(2)` — which
    `fs/rename` is — always clobbers. Guarded with an `lstat` pre-check.
    The same guard is now in the JVM adapter, which had the same
    divergence (its `ATOMIC_MOVE` without `REPLACE_EXISTING` is plain
    `rename(2)`): a pre-check is racy in the abstract, but the two hosts
    agreeing is what decision 15's cross-host oracle replay actually
    tests, and single-writer-ness is the journal lockfile's job, not this
    method's. clz's `fs/write-atomic!` does have a genuinely
    atomic-no-replace publish (`link(2)`+`unlink(2)`), but that is a
    content write, not a rename of an arbitrary existing inode.
  - `remove-file!` must unlink a symlink *as itself*; `fs/delete!` decides
    what it is looking at by following the path, so it refuses a
    symlink-to-directory and silently no-ops on a dangling one.
  - `read-file` must answer nil for a missing path; `slurp` throws."
  (:require [clojure.string :as str]
            [tools.fs.hash :as hash]
            [tools.fs.host]))

(defn- basename [p]
  (if-let [i (str/last-index-of p "/")]
    (subs p (inc i))
    p))

(defn- parent-of [p]
  (let [i (str/last-index-of p "/")]
    (cond
      (nil? i) "."
      (zero? i) "/"
      :else (subs p 0 i))))

(defn- missing-file-error?
  "clz exceptions carry no `ex-message`; their printed form is
  `\"<builtin>: <ErrorName>\"`. `FileNotFound` is the one this namespace
  ever wants to swallow — everything else (a permission error, say) is a
  real failure and rethrown."
  [e]
  (str/includes? (str e) "FileNotFound"))

(defn- digest-bytes [s alg]
  (case alg
    :blake3 (crypto/blake3 s)
    :sha-256 (crypto/sha256 s)))

(defrecord ClzHost [batched?]
  tools.fs.host/Host

  (lstat [_ path]
    ;; clz's `fs/lstat` already returns exactly this protocol's map —
    ;; :type/:size/:mtime-ms/:mode/:nlink/:ino/:dev, nil when absent. It was
    ;; specified against this docstring (art/clz#341), so there is nothing
    ;; to translate.
    (fs/lstat path))

  (list-dir [_ path]
    ;; `fs/list-dir` yields full paths; the protocol wants basenames.
    (mapv basename (fs/list-dir path)))

  (realpath [_ path]
    (fs/realpath path))

  (read-link [_ path]
    (fs/read-link path))

  (make-dir! [_ path]
    ;; `fs/make-dir!` is mkdir-p and idempotent; the protocol is neither.
    (when (some? (fs/lstat path))
      (throw (ex-info "fs/make-dir!: path already exists" {:path path})))
    (let [parent (parent-of path)]
      (when-not (= :dir (:type (fs/lstat parent)))
        (throw (ex-info "fs/make-dir!: parent is not an existing directory"
                        {:path path :parent parent}))))
    (fs/make-dir! path)
    nil)

  (remove-dir! [_ path]
    (fs/remove-dir! path)
    nil)

  (remove-file! [_ path]
    ;; `fs/delete!` decides what it is looking at by *following* the path:
    ;; it throws `IsDir` on a symlink pointing at a directory, and — worse
    ;; — silently succeeds without unlinking anything on a dangling one.
    ;; Both are wrong for a never-follow protocol whose whole job includes
    ;; removing links. `fs/rm-tree` is the builtin that unlinks a symlink
    ;; as itself (verified for all three flavours: dangling, to-file,
    ;; to-dir — it never descends through one), so symlinks route there.
    ;; A real directory still throws, per this method's contract; a
    ;; missing path is left to `fs/delete!` so it throws the way `unlink`
    ;; would rather than being silently swallowed here.
    (let [entry (fs/lstat path)]
      (case (:type entry)
        :dir (throw (ex-info "fs/remove-file!: path is a directory" {:path path}))
        :symlink (fs/rm-tree path)
        (fs/delete! path)))
    nil)

  (rename! [_ from to]
    (when (some? (fs/lstat to))
      (throw (ex-info "fs/rename!: destination already exists" {:from from :to to})))
    (fs/rename from to)
    nil)

  (chmod! [_ path mode]
    ;; Permission bits only, type bits masked off — same contract as the
    ;; JVM adapter, and same deliberate symlink-following: `fs/chmod` is
    ;; `chmod(2)`, and there is no portable `lchmod` (see the protocol's
    ;; own `chmod!` docstring). Verified: chmod'ing a symlink here changes
    ;; the target's mode, not the link's.
    (fs/chmod path (bit-and (int mode) 4095))
    nil)

  (set-mtime! [_ path mtime-ms]
    ;; Never-follow: `fs/set-mtime!` is `utimensat` with
    ;; AT_SYMLINK_NOFOLLOW, and leaves atime alone via UTIME_OMIT.
    (fs/set-mtime! path mtime-ms)
    nil)

  (make-symlink! [_ path target]
    ;; link-first argument order, `target` stored verbatim, throws when
    ;; `path` exists — the protocol's three requirements, all native.
    (fs/symlink! path target)
    nil)

  (write-file! [_ path content durability]
    (fs/write-atomic! path content {:durability durability :replace false})
    nil)

  (copy-file! [_ from to durability]
    (fs/copy-atomic! from to {:durability durability :replace false})
    nil)

  (read-file [_ path]
    (try
      (slurp path)
      (catch Exception e
        (if (missing-file-error? e) nil (throw e)))))

  (append-file! [_ path line durability]
    (fs/append! path line {:durability durability})
    nil)

  (create-file! [_ path content]
    ;; O_EXCL + unconditional fsync, both inside `fs/create-exclusive!`.
    (fs/create-exclusive! path content)
    nil)

  (process-id [_]
    (str (sys/self-pid)))

  (now-ms [_]
    (System/currentTimeMillis))

  (process-alive? [_ pid]
    ;; `sys/process-alive?` already defaults to true wherever liveness
    ;; can't be determined (EPERM, anything but a definite ESRCH). The one
    ;; case it can't cover is a `pid` string that isn't a number at all —
    ;; same default applies, per the protocol.
    (if-let [n (parse-long (str pid))]
      (sys/process-alive? n)
      true))

  (hash-file [_ path alg]
    ;; `fs/hash-file` streams the file and returns bare hex, or nil when
    ;; nothing is there — decision 7's accelerated digest. Not the
    ;; vendored portable BLAKE3 (`tools.fs.host.digest`), which clz could
    ;; not run anyway: it needs `int-array`.
    (when-let [hex (fs/hash-file path alg)]
      (hash/tag alg hex)))

  (hash-string [_ s alg]
    (hash/tag alg (hex/encode (digest-bytes s alg))))

  (capabilities [_]
    {:durability-max :barrier ; fs/write-atomic! implements all three ranks
                              ; natively: tmp write, file fsync, publish,
                              ; parent-dir fsync — in that order.
     :folding-tier :probe     ; same answer as the JVM host, and for the same
                              ; reason: fold behaviour is a property of the
                              ; mounted volume, not the runtime.
                              ; `tools.fs.folding/probe` is portable `.cljc`
                              ; over lstat + list-dir, so it runs here
                              ; unchanged. (Charter decision 12's ":ascii
                              ; (clz)" shows up one level down, in what
                              ; `clojure.string/lower-case` can spell here —
                              ; see that namespace's docstring.)
     :watch-tier :poll        ; no native watch adapter on any host yet.
     :hash-algs hash/algs     ; both, and both accelerated — no fallback.
     :parallel-hash? false})  ; clz has no threads (art/clj-tools-fs#7), so
                              ; `with-attrs` hashes sequentially here.

  tools.fs.host/DirStat
  (list-dir-stat [_ path]
    ;; Each map is already an `lstat` map plus `:name`, and `:target` on a
    ;; symlink — same fields, same builtin underneath (`lstatAt` on the
    ;; directory fd). A child gone mid-scan is dropped by the builtin, which
    ;; is this protocol's contract too.
    (when batched?
      (mapv (fn [e] [(:name e) (dissoc e :name)]) (fs/list-dir-stat path)))))

(defn available?
  "Does this clz build actually carry the art/clz#341 primitives? True on
  clz v49+, false on anything older. `script/test-all.sh` runs the same
  probe inline (`clz -e '(fs/lstat \"/\")'`, which needs no namespace
  loaded) to gate the `host.clz-test` leg, so a runner with a stale binary
  skips that leg rather than failing it."
  []
  (try
    (fs/lstat "/")
    true
    (catch Exception _ false)))

(defn batched-walk?
  "Does this clz build carry `fs/list-dir-stat` (art/clz#352, clz v51+)?
  Decides whether `host` batches its snapshot walk."
  []
  (try
    (fs/list-dir-stat "/")
    true
    (catch Exception _ false)))

(defn host
  "The clz `Host`. `(fs/snapshot path {:host (clz/host)})`."
  []
  (->ClzHost (batched-walk?)))
