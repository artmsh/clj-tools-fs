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
  - `read-file` must answer nil for a missing path; `slurp` throws.

  Directory handles (art/clz#492, clz `3e52f8e`+) back charter decision
  2's dirfd-anchored resolution, art/clj-tools-fs#41. `ClzHost` satisfies
  `tools.fs.host/Anchor`: `tools.fs/snapshot`, `apply!`, `recover!` and
  `rollback!` anchor it on their root, and the `AnchoredClzHost` they get
  back opens the root once per call, descends one `fs/open-dir-at`
  (`O_NOFOLLOW`) at a time, and runs the `*-at` builtin on the last
  component. An ancestor that is a symlink by then is refused with
  `{:reason :symlink-ancestor}` instead of followed. The same four
  adapted contracts above hold on this tier too, plus three that are
  deliberately *not* anchored, because the protocol requires following or
  there is no `*-at` builtin:

  - `chmod!` on a symlink follows it, as the protocol documents, so that
    one case goes through `fs/chmod`; `fs/chmod-at` refuses symlinks.
  - `copy-file!` from a symlink copies what it points to, as
    `fs/copy-atomic!` does; the source is realpath'd first. An external
    source (outside the root) is realpath'd the same way.
  - `read-file` and `hash-file` stay path-based: clz has no handle-relative
    read. Neither writes, and `:hash` clauses re-read fresh anyway.

  `host` probes for the handle builtins once (`anchored-resolution?`); on
  an older clz `anchor` returns the path host unchanged and
  `:resolution` reports `:path`."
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

(defn- refuse-symlink-ancestor! [name]
  (throw (ex-info "tools.fs.host.clz: an ancestor is a symlink; refusing to follow it"
                  {:reason :symlink-ancestor :component name})))

(defn- open-child!
  "`fs/open-dir-at`, which answers `NotDir` for a symlink child exactly as
  for a file. Tell the two apart and refuse the symlink by name; anything
  else rethrows as the builtin raised it."
  [dir name]
  (try
    (fs/open-dir-at dir name)
    (catch Exception e
      (if (= :symlink (:type (fs/lstat-at dir name)))
        (refuse-symlink-ancestor! name)
        (throw e)))))

(defn- in-dir
  "`(f handle)` on the directory `comps` names under the root at `real`,
  reached one never-follow component at a time. Every handle opened on the
  way is closed before this returns."
  [real comps f]
  (let [opened (atom [])
        track! (fn [h] (swap! opened conj h) h)]
    (try
      (f (reduce (fn [dir name] (track! (open-child! dir name)))
                 (track! (fs/open-dir real))
                 comps))
      (finally
        (doseq [h (reverse @opened)] (fs/close-dir! h))))))

(defn- in-parent
  "`(f parent-handle name)` for the entry `comps` names under `real`."
  [real comps f]
  (in-dir real (pop comps) (fn [dir] (f dir (peek comps)))))

(defn- absent-error?
  "The builtin's own answer for a missing entry or a non-directory
  ancestor — what a path-based `lstat` turns into nil. Never our own
  symlink refusal, which carries ex-data and must propagate."
  [e]
  (and (nil? (ex-data e))
       (let [s (str e)] (or (str/includes? s "FileNotFound") (str/includes? s "NotDir")))))

(defn- in-real-parent
  "`(f handle name)` for a path outside the anchored root: its parent
  realpath'd and opened, the way the path twin would reach it. `path`
  itself need not exist (a rename destination)."
  [path f]
  (with-open [dir (fs/open-dir (fs/realpath (parent-of path)))]
    (f dir (basename path))))

(defn- digest-bytes [s alg]
  (case alg
    :blake3 (crypto/blake3 s)
    :sha-256 (crypto/sha256 s)))

(defn- components
  "`path`'s components below the anchored root, as a vector ([] for the
  root itself), or nil when `path` is not under it. Both spellings of the
  root match: `apply!` joins onto the root as its caller gave it, while
  `snapshot` walks from its realpath."
  [roots path]
  (some (fn [root]
          (cond
            (= path root) []
            (str/starts-with? path (if (= root "/") "/" (str root "/")))
            (let [comps (filterv seq (str/split (subs path (count root)) #"/"))]
              (when (some #{"." ".."} comps)
                (throw (ex-info "tools.fs.host.clz: `.`/`..` in an anchored path"
                                {:path path})))
              comps)))
        roots))

(defrecord AnchoredClzHost [base roots real]
  tools.fs.host/Host

  (lstat [_ path]
    (let [cs (components roots path)]
      (if (empty? cs)
        (tools.fs.host/lstat base path)
        (try
          (in-parent real cs fs/lstat-at)
          (catch Exception e
            (if (absent-error? e) nil (throw e)))))))

  (list-dir [_ path]
    (if-let [cs (components roots path)]
      (in-dir real cs (fn [dir] (mapv :name (fs/list-dir-stat dir))))
      (tools.fs.host/list-dir base path)))

  (realpath [_ path]
    (tools.fs.host/realpath base path))

  (read-link [_ path]
    (let [cs (components roots path)]
      (if (empty? cs)
        (tools.fs.host/read-link base path)
        (in-parent real cs fs/read-link-at))))

  (make-dir! [_ path]
    (let [cs (components roots path)]
      (if (empty? cs)
        (tools.fs.host/make-dir! base path)
        ;; `fs/make-dir-at!` succeeds silently on an existing directory.
        (in-parent real cs (fn [dir name]
                             (when (some? (fs/lstat-at dir name))
                               (throw (ex-info "fs/make-dir!: path already exists" {:path path})))
                             (fs/make-dir-at! dir name)))))
    nil)

  (remove-dir! [_ path]
    (let [cs (components roots path)]
      (if (empty? cs)
        (tools.fs.host/remove-dir! base path)
        (in-parent real cs fs/remove-dir-at!)))
    nil)

  (remove-file! [_ path]
    (let [cs (components roots path)]
      (if (empty? cs)
        (tools.fs.host/remove-file! base path)
        ;; `fs/delete-at!` no-ops on a missing entry and answers
        ;; `AccessDenied` for a directory; the protocol wants both loud.
        (in-parent real cs (fn [dir name]
                             (case (:type (fs/lstat-at dir name))
                               nil (throw (ex-info "fs/remove-file!: no such path" {:path path}))
                               :dir (throw (ex-info "fs/remove-file!: path is a directory" {:path path}))
                               (fs/delete-at! dir name))))))
    nil)

  (rename! [_ from to]
    ;; Either side may be outside the root (`rm` trash-stages into the
    ;; journal's directory, `rollback!` renames back out of it). An outside
    ;; side is reached through its realpath'd parent; both handles stay open
    ;; for the one `renameat`. No-replace is ours: `fs/rename-at` clobbers.
    (let [from-cs (components roots from)
          to-cs (components roots to)
          slot (fn [cs path f]
                 (if (seq cs) (in-parent real cs f) (in-real-parent path f)))]
      (if (and (empty? from-cs) (empty? to-cs))
        (tools.fs.host/rename! base from to)
        (slot from-cs from
              (fn [from-dir from-name]
                (slot to-cs to
                      (fn [to-dir to-name]
                        (when (some? (fs/lstat-at to-dir to-name))
                          (throw (ex-info "fs/rename!: destination already exists" {:from from :to to})))
                        (fs/rename-at from-dir from-name to-dir to-name)))))))
    nil)

  (chmod! [_ path mode]
    (let [cs (components roots path)]
      (if (empty? cs)
        (tools.fs.host/chmod! base path mode)
        (in-parent real cs (fn [dir name]
                             (if (= :symlink (:type (fs/lstat-at dir name)))
                               ;; The protocol's one following write; see ns doc.
                               (tools.fs.host/chmod! base path mode)
                               (fs/chmod-at dir name (bit-and (int mode) 4095)))))))
    nil)

  (set-mtime! [_ path mtime-ms]
    (let [cs (components roots path)]
      (if (empty? cs)
        (tools.fs.host/set-mtime! base path mtime-ms)
        (in-parent real cs (fn [dir name] (fs/set-mtime-at! dir name mtime-ms)))))
    nil)

  (make-symlink! [_ path target]
    (let [cs (components roots path)]
      (if (empty? cs)
        (tools.fs.host/make-symlink! base path target)
        (in-parent real cs (fn [dir name] (fs/symlink-at! dir name target)))))
    nil)

  (write-file! [_ path content durability]
    (let [cs (components roots path)]
      (if (empty? cs)
        (tools.fs.host/write-file! base path content durability)
        (in-parent real cs (fn [dir name]
                             (fs/write-atomic-at! dir name content
                                                  {:durability durability :replace false})))))
    nil)

  (copy-file! [this from to durability]
    (let [from-cs (components roots from)
          to-cs (components roots to)]
      (if (empty? to-cs)
        (tools.fs.host/copy-file! base from to durability)
        (let [copy! (fn [from-dir from-name]
                      (in-parent real to-cs
                                 (fn [to-dir to-name]
                                   (fs/copy-atomic-at! from-dir from-name to-dir to-name
                                                       {:durability durability :replace false}))))]
          (if (and (seq from-cs)
                   (not= :symlink (:type (tools.fs.host/lstat this from))))
            (in-parent real from-cs copy!)
            ;; External, or a symlink the path twin would follow: copy
            ;; what it resolves to (see ns doc).
            (in-real-parent (fs/realpath from) copy!)))))
    nil)

  (read-file [_ path]
    (tools.fs.host/read-file base path))

  (append-file! [_ path line durability]
    (let [cs (components roots path)]
      (if (empty? cs)
        (tools.fs.host/append-file! base path line durability)
        (in-parent real cs (fn [dir name] (fs/append-at! dir name line {:durability durability})))))
    nil)

  (create-file! [_ path content]
    (let [cs (components roots path)]
      (if (empty? cs)
        (tools.fs.host/create-file! base path content)
        (in-parent real cs (fn [dir name] (fs/create-exclusive-at! dir name content)))))
    nil)

  (process-id [_] (tools.fs.host/process-id base))
  (now-ms [_] (tools.fs.host/now-ms base))
  (process-alive? [_ pid] (tools.fs.host/process-alive? base pid))
  (hash-file [_ path alg] (tools.fs.host/hash-file base path alg))
  (hash-string [_ s alg] (tools.fs.host/hash-string base s alg))
  (capabilities [_] (tools.fs.host/capabilities base))

  tools.fs.host/DirStat
  (list-dir-stat [_ path]
    (if-let [cs (components roots path)]
      (in-dir real cs (fn [dir] (mapv (fn [e] [(:name e) (dissoc e :name)]) (fs/list-dir-stat dir))))
      (tools.fs.host/list-dir-stat base path)))

  tools.fs.host/Anchor
  (anchor [_ root]
    (tools.fs.host/anchor base root)))

(defn- trim-root [root]
  (if (and (not= root "/") (str/ends-with? root "/"))
    (subs root 0 (dec (count root)))
    root))

(defrecord ClzHost [batched? anchored?]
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
     :parallel-hash? false    ; clz has no threads (art/clj-tools-fs#7), so
                              ; `with-attrs` hashes sequentially here.
     :resolution (if anchored? :dirfd :path)}) ; what `snapshot`/`apply!`/
                              ; `recover!`/`rollback!` get through `anchor`,
                              ; which is where this host is ever used on a tree.

  tools.fs.host/DirStat
  (list-dir-stat [_ path]
    ;; Each map is already an `lstat` map plus `:name`, and `:target` on a
    ;; symlink — same fields, same builtin underneath (`lstatAt` on the
    ;; directory fd). A child gone mid-scan is dropped by the builtin, which
    ;; is this protocol's contract too.
    (when batched?
      (mapv (fn [e] [(:name e) (dissoc e :name)]) (fs/list-dir-stat path))))

  tools.fs.host/Anchor
  (anchor [this root]
    (let [root (trim-root root)
          real (when anchored?
                 (try (fs/realpath root) (catch Exception _ nil)))]
      (if (and real (= :dir (:type (fs/lstat real))))
        (->AnchoredClzHost this (distinct [root real]) real)
        this))))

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

(defn anchored-resolution?
  "Does this clz build carry directory handles (`fs/open-dir` and the
  `*-at` family, art/clz#492)? Decides whether `host` can anchor."
  []
  (try
    (fs/close-dir! (fs/open-dir "/"))
    true
    (catch Exception _ false)))

(defn host
  "The clz `Host`. `(fs/snapshot path {:host (clz/host)})`."
  []
  (->ClzHost (batched-walk?) (anchored-resolution?)))
