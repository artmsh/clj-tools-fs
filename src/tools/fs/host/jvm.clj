(ns tools.fs.host.jvm
  "Reference `tools.fs.host/Host` implementation on `java.nio.file`.

  Runs on JVM Clojure and on Babashka unmodified — both are JVMs and both
  expose the `java.nio.file` classes and the `\"unix:*\"` attribute view
  used here. Plain `.clj`, not `.cljc`: clz's reader treats `:clj` reader-
  conditional branches as its own (see `tools.fs.host`'s docstring), so
  any Java interop here would be *parsed* by clz and then fail to resolve at
  runtime — keeping this out of the `.cljc` core and never `require`d from
  it is what keeps clz's leg of the suite green.

  Not to be confused with the `tools.fs.host/Host` abstraction itself
  being JVM-only: it's a protocol precisely so the clz adapter
  (`tools.fs.host.clz`, art/clj-tools-fs#1 decision 13 / #28) can satisfy
  it without touching this namespace — which is how it was written, and
  how it turned up two contracts this file only claimed to honour (see
  `rename!` and `write-bytes-durably!` below)."
  (:require [clojure.string :as str]
            [tools.fs.hash :as hash]
            [tools.fs.host.digest :as digest])
  (:import (java.io ByteArrayOutputStream)
           (java.nio.file CopyOption
                           Files
                           LinkOption
                           Path
                           Paths
                           StandardOpenOption)
           (java.nio.file.attribute FileAttribute)))

(set! *warn-on-reflection* true)

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def ^:private follow (make-array LinkOption 0))
(def ^:private no-attrs (make-array FileAttribute 0))
(def ^:private no-copy-opts (make-array CopyOption 0))

(defn- ^Path ->path [s] (Paths/get s (make-array String 0)))

(defn- attrs->type [^java.util.Map attrs]
  (cond
    (get attrs "isSymbolicLink") :symlink
    (get attrs "isDirectory") :dir
    (get attrs "isRegularFile") :file
    :else :other))

(defn- ^java.util.Map read-unix-attrs [^Path p]
  (try
    (Files/readAttributes p "unix:*" ^"[Ljava.nio.file.LinkOption;" no-follow)
    (catch java.nio.file.NoSuchFileException _ nil)))

(defn- attrs->entry [attrs]
  (let [^java.nio.file.attribute.FileTime mtime (get attrs "lastModifiedTime")]
    {:type (attrs->type attrs)
     :size (long (get attrs "size"))
     :mtime-ms (.toMillis mtime)
     :mode (int (get attrs "mode"))
     :nlink (int (get attrs "nlink"))
     :ino (long (get attrs "ino"))
     :dev (long (get attrs "dev"))}))

;; durability -------------------------------------------------------------

(defn- fsync-file! [^Path p]
  (with-open [ch (Files/newByteChannel p (into-array StandardOpenOption [StandardOpenOption/WRITE]))]
    (.force ^java.nio.channels.FileChannel ch true)))

(defn- fsync-dir! [^Path dir]
  ;; POSIX allows opening a directory read-only and fsync'ing it to persist
  ;; the directory-entry changes (renames/creates/removals) inside it.
  (try
    (with-open [ch (java.nio.channels.FileChannel/open dir (into-array java.nio.file.OpenOption []))]
      (.force ch true))
    (catch java.io.IOException _
      ;; Some platforms/filesystems reject opening a directory for read
      ;; (e.g. certain overlay/exotic FSes) — :barrier best-effort degrades
      ;; to file-level fsync there rather than throwing.
      nil)))

(defn- apply-durability! [^Path written-path durability]
  (case durability
    :none nil
    :fsync (fsync-file! written-path)
    :barrier (do (fsync-file! written-path)
                 (fsync-dir! (.getParent written-path)))))

(defn- fsync-content! [^Path p durability]
  (when (not= :none durability) (fsync-file! p)))

(defn- fsync-entry! [^Path published durability]
  (when (= :barrier durability) (fsync-dir! (.getParent published))))

(defn- tmp-sibling [^Path target]
  (let [dir (.getParent target)
        name (str (.getFileName target))]
    (.resolve dir (str "." name ".clj-tools-fs-tmp." (System/nanoTime)))))

(defn- write-bytes-durably! [^Path target ^bytes bytes durability]
  ;; Order matters and is easy to get subtly wrong (art/clj-tools-fs#28):
  ;; the tmp file's *content* is fsync'd before it is published, and the
  ;; parent directory *after*. Syncing the directory first — which this did
  ;; until #28, by calling `apply-durability!` on the tmp path — persists
  ;; nothing about a rename that has not happened yet, so a crash between
  ;; the two could leave `:barrier` having promised a durable entry that
  ;; isn't one. The clz adapter's `fs/write-atomic!` sits on the same
  ;; discipline; this is the JVM half agreeing with it.
  (let [tmp (tmp-sibling target)]
    (try
      (with-open [ch (Files/newByteChannel tmp (into-array StandardOpenOption
                                                             [StandardOpenOption/CREATE_NEW
                                                              StandardOpenOption/WRITE]))]
        (.write ^java.nio.channels.FileChannel ch (java.nio.ByteBuffer/wrap bytes)))
      (fsync-content! tmp durability)
      ;; no REPLACE_EXISTING: `Files/move` itself is the no-replace check
      ;; `write-file!`/`copy-file!` document.
      (Files/move tmp target no-copy-opts)
      (fsync-entry! target durability)
      (catch Throwable t
        (Files/deleteIfExists tmp)
        (throw t)))))

(defn- write-string-durably! [^Path target ^String content durability]
  (write-bytes-durably! target (.getBytes content "UTF-8") durability))

(defrecord JvmHost []
  tools.fs.host/Host

  (lstat [_ path]
    (some-> (read-unix-attrs (->path path)) attrs->entry))

  (list-dir [_ path]
    (with-open [ds (Files/newDirectoryStream (->path path))]
      (mapv #(str (.getFileName ^Path %)) (seq ds))))

  (realpath [_ path]
    (str (.toRealPath (->path path) (make-array LinkOption 0))))

  (read-link [_ path]
    (str (Files/readSymbolicLink (->path path))))

  (make-dir! [_ path]
    (Files/createDirectory (->path path) no-attrs)
    nil)

  (remove-dir! [_ path]
    (Files/delete (->path path))
    nil)

  (remove-file! [_ path]
    (Files/delete (->path path))
    nil)

  (rename! [_ from to]
    ;; ATOMIC_MOVE without REPLACE_EXISTING is plain POSIX `rename(2)`,
    ;; which *always* clobbers — so this silently violated the protocol's
    ;; documented no-replace contract until art/clj-tools-fs#28 surfaced it
    ;; while writing the clz adapter. Guarded with an lstat pre-check
    ;; rather than a truly atomic primitive because there isn't one that
    ;; works here: `renameat2(RENAME_NOREPLACE)`/`renamex_np(RENAME_EXCL)`
    ;; are unportable and unexposed by `java.nio.file`, and the
    ;; `link(2)`+`unlink(2)` trick clz's `fs/write-atomic!` uses cannot
    ;; move a *directory*, which `:mv` routinely does. The check is racy in
    ;; the abstract; keeping single-writer-ness is the journal lockfile's
    ;; job, and both hosts now agree, which is what decision 15's cross-host
    ;; oracle replay actually tests.
    (let [dest (->path to)]
      (when (Files/exists dest ^"[Ljava.nio.file.LinkOption;" no-follow)
        (throw (java.nio.file.FileAlreadyExistsException. (str to))))
      (Files/move (->path from) dest
                  (into-array CopyOption [java.nio.file.StandardCopyOption/ATOMIC_MOVE])))
    nil)

  (chmod! [_ path mode]
    ;; unmasked to the permission bits `lstat` already reports (attrs->entry
    ;; reads the raw "unix:mode" int, type bits included) — the unix view's
    ;; setter only interprets the permission bits anyway, but strip type
    ;; bits explicitly so a caller passing lstat's own :mode straight back
    ;; can't accidentally depend on that.
    ;;
    ;; `follow`, not `no-follow`, deliberately: there is no portable lchmod
    ;; (see the Host protocol's `chmod!` docstring), so this always follows
    ;; a symlink at `path` to its target, matching that documented
    ;; contract. Passing NOFOLLOW_LINKS anyway would not buy never-follow
    ;; semantics — it silently still follows through on macOS, but on
    ;; Linux (which truly has no lchmod at all) it makes
    ;; `Files/setAttribute` throw FileSystemException on any symlink path
    ;; instead. (`follow` — an empty LinkOption array — rather than
    ;; omitting the arg entirely: bb's sci interop can't resolve the
    ;; 3-arg call against this varargs method.)
    (Files/setAttribute (->path path) "unix:mode" (Integer/valueOf (bit-and (int mode) 07777)) follow)
    nil)

  (set-mtime! [_ path mtime-ms]
    (Files/setAttribute (->path path) "lastModifiedTime"
                         (java.nio.file.attribute.FileTime/fromMillis mtime-ms) no-follow)
    nil)

  (make-symlink! [_ path target]
    (Files/createSymbolicLink (->path path) (->path target) no-attrs)
    nil)

  (write-file! [_ path content durability]
    (write-string-durably! (->path path) content durability)
    nil)

  (copy-file! [_ from to durability]
    (let [content (with-open [in (Files/newInputStream (->path from) (make-array java.nio.file.OpenOption 0))
                               out (ByteArrayOutputStream.)]
                    (.transferTo in out)
                    (.toByteArray out))]
      (write-bytes-durably! (->path to) content durability))
    nil)

  (read-file [_ path]
    (try
      (String. (Files/readAllBytes (->path path)) "UTF-8")
      (catch java.nio.file.NoSuchFileException _ nil)))

  (append-file! [_ path line durability]
    (let [p (->path path)]
      (with-open [ch (Files/newByteChannel p (into-array StandardOpenOption
                                                           [StandardOpenOption/CREATE
                                                            StandardOpenOption/APPEND
                                                            StandardOpenOption/WRITE]))]
        (.write ^java.nio.channels.FileChannel ch (java.nio.ByteBuffer/wrap (.getBytes ^String line "UTF-8"))))
      (apply-durability! p durability))
    nil)

  (create-file! [_ path content]
    (let [p (->path path)]
      (with-open [ch (Files/newByteChannel p (into-array StandardOpenOption
                                                           [StandardOpenOption/CREATE_NEW
                                                            StandardOpenOption/WRITE]))]
        (.write ^java.nio.channels.FileChannel ch (java.nio.ByteBuffer/wrap (.getBytes ^String content "UTF-8"))))
      (fsync-file! p))
    nil)

  (process-id [_]
    (str (.pid (java.lang.ProcessHandle/current))))

  (now-ms [_]
    (System/currentTimeMillis))

  (process-alive? [_ pid]
    (try
      (let [opt (java.lang.ProcessHandle/of (Long/parseLong (str pid)))]
        (if (.isPresent opt)
          (.isAlive ^java.lang.ProcessHandle (.get opt))
          false))
      ;; can't determine liveness (bad pid string, JVM/OS quirk): assume
      ;; alive per this method's documented default — see host.cljc.
      (catch Throwable _ true)))

  (hash-file [_ path alg]
    (let [bytes (try (Files/readAllBytes (->path path))
                      (catch java.nio.file.NoSuchFileException _ nil))]
      (when bytes
        (hash/tag alg (case alg
                        :blake3 (digest/blake3-hex bytes)
                        :sha-256 (digest/sha256-hex bytes))))))

  (hash-string [_ s alg]
    (let [bytes (.getBytes ^String s "UTF-8")]
      (hash/tag alg (case alg
                      :blake3 (digest/blake3-hex bytes)
                      :sha-256 (digest/sha256-hex bytes)))))

  (capabilities [_]
    ;; art/clj-tools-fs#4: verified on Babashka too, not just JVM Clojure
    ;; — same values, no bb-specific gap. bb's FileChannel/force and
    ;; java.nio.file class set match the JVM's exactly (it IS a JVM), so
    ;; :durability-max stays :barrier rather than degrading to :fsync.
    {:durability-max :barrier
     :folding-tier :probe    ; case-fold behavior varies per mounted volume; must
                              ; be probed (charter decision 12's :case :auto), not
                              ; assumed from the host OS.
     :watch-tier :poll       ; no native watch adapter yet (live! is post-wave-3).
     :hash-algs hash/algs    ; both vendored (:blake3 default) and JDK (:sha-256),
                              ; charter decision 7.
     :parallel-hash? true    ; both JVM Clojure and bb have real `future`s — verified
                              ; on bb too, same reasoning as :durability-max above.
     :resolution :path}))    ; java.nio exposes no *at() family (see rename! above).

(defn host
  "The reference JVM `Host`. `(fs/snapshot path {:host (jvm/host)})`."
  []
  (->JvmHost))
