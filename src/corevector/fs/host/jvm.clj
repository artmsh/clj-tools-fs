(ns corevector.fs.host.jvm
  "Reference `corevector.fs.host/Host` implementation on `java.nio.file`.

  Runs on JVM Clojure and on Babashka unmodified — both are JVMs and both
  expose the `java.nio.file` classes and the `\"unix:*\"` attribute view
  used here. Plain `.clj`, not `.cljc`: clz's reader treats `:clj` reader-
  conditional branches as its own (see `corevector.fs.host`'s docstring), so
  any Java interop here would be *parsed* by clz and then fail to resolve at
  runtime — keeping this out of the `.cljc` core and never `require`d from
  it is what keeps clz's leg of the suite green.

  Not to be confused with the `corevector.fs.host/Host` abstraction itself
  being JVM-only forever: it's a protocol precisely so a future clz adapter
  (blocked on new Zig builtins, art/corevector-fs#1 decision 13) can satisfy
  it without touching this namespace."
  (:require [clojure.string :as str]
            [corevector.fs.hash :as hash]
            [corevector.fs.host.digest :as digest])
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

(defn- tmp-sibling [^Path target]
  (let [dir (.getParent target)
        name (str (.getFileName target))]
    (.resolve dir (str "." name ".corevector-fs-tmp." (System/nanoTime)))))

(defn- write-bytes-durably! [^Path target ^bytes bytes durability]
  (let [tmp (tmp-sibling target)]
    (try
      (with-open [ch (Files/newByteChannel tmp (into-array StandardOpenOption
                                                             [StandardOpenOption/CREATE_NEW
                                                              StandardOpenOption/WRITE]))]
        (.write ^java.nio.channels.FileChannel ch (java.nio.ByteBuffer/wrap bytes)))
      (apply-durability! tmp durability)
      (Files/move tmp target no-copy-opts)
      (catch Throwable t
        (Files/deleteIfExists tmp)
        (throw t)))))

(defn- write-string-durably! [^Path target ^String content durability]
  (write-bytes-durably! target (.getBytes content "UTF-8") durability))

(defrecord JvmHost []
  corevector.fs.host/Host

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
    (Files/move (->path from) (->path to)
                (into-array CopyOption [java.nio.file.StandardCopyOption/ATOMIC_MOVE]))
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
    ;; art/corevector-fs#4: verified on Babashka too, not just JVM Clojure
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
     :parallel-hash? true})) ; both JVM Clojure and bb have real `future`s — verified
                              ; on bb too, same reasoning as :durability-max above.

(defn host
  "The reference JVM `Host`. `(fs/snapshot path {:host (jvm/host)})`."
  []
  (->JvmHost))
