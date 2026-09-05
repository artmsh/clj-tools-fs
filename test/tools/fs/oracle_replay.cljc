(ns tools.fs.oracle-replay
  "The real-host half of the oracle, factored out so every host runs the
  *same* code (art/clj-tools-fs#28, charter decision 15: \"`apply!` +
  re-snapshot ≡ `simulate`, replayed on all hosts\").

  `tools.fs.replay-test` already replays the committed corpus on every
  host, but through `simulate` alone — pure, portable, and touching no
  disk. That pins `simulate`'s cross-host behaviour and nothing about real
  IO. `tools.fs.oracle-runner` does drive real IO, but it is JVM-only
  (test.check) and hard-wires `tools.fs.host.jvm`. This namespace is the
  missing middle: given any `Host` and a way to make an empty directory, it
  runs a seed end to end against that host for real.

  Deliberately `.cljc` and dependency-free beyond the portable core: it is
  loaded by `tools.fs.host.jvm-test` (JVM Clojure + Babashka) and by
  `tools.fs.host.clz-test` (clz) alike. It contains no `deftest` of its
  own — each host's test namespace supplies the assertions, so a failure
  names the host it failed on.

  Making and removing the scratch directory stays the caller's job: there
  is no portable tmpdir primitive across these three runtimes (`clz` has
  neither `Files/createTempDirectory` nor `java.io.File`), and each host
  test already has one."
  (:require [tools.fs :as fs]
            [tools.fs.host :as host]
            [tools.fs.oracle-gen :as og]
            [tools.fs.plan :as plan]))

(defn materialize!
  "Write `snap`'s synthetic tree under real directory `root` via `h`.
  Paths are created parent-first — `snap` is path-sorted, so iterating it
  in order already is."
  [h root snap file-content]
  (doseq [[path entry] snap]
    (case (:type entry)
      :dir (host/make-dir! h (str root "/" path))
      :file (host/write-file! h (str root "/" path) (get file-content path) :fsync))))

(defn run-seed
  "One oracle case, for real, against `h` and the *empty* directory `root`.

  Materializes `(og/gen-case seed)`'s snapshot on disk, `apply!`s its plan
  through `h`, re-`snapshot`s the result, and compares that against
  `simulate` of the same inputs — both `og/project`ed, so the comparison is
  over plan-relevant structure and not over inodes or mtimes.

  Returns `{:seed :applied :match? :simulated :real}`. Same shape as
  `tools.fs.oracle-runner/run-case`, minus that namespace's tmpdir
  management."
  [h root seed]
  (let [{:keys [snapshot plan file-content]} (og/gen-case seed)]
    (materialize! h root snapshot file-content)
    (let [applied (fs/apply! root plan {:host h})
          real (fs/snapshot root {:host h})
          simulated (plan/simulate snapshot plan)]
      {:seed seed
       :applied applied
       :match? (= (og/project simulated) (og/project real))
       :simulated (og/project simulated)
       :real (og/project real)})))
