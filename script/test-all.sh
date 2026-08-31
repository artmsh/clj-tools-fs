#!/usr/bin/env bash
# Run the suite on every supported runtime. Any failure fails the script.
set -euo pipefail
cd "$(dirname "$0")/.."

fail=0

echo "── JVM Clojure ────────────────────────────"
# `clojure`, not `clj`: the latter wraps the former in rlwrap, which aborts
# with "My terminal reports width=0" when there is no TTY — i.e. under CI.
clojure -M:test || fail=1

echo
echo "── JVM Clojure: oracle (test.check) ────────"
clojure -M:oracle || fail=1

echo
echo "── Babashka ───────────────────────────────"
bb test || fail=1

echo
echo "── clz ────────────────────────────────────"
# Portable namespaces only — no corevector.fs.host.jvm-test (needs a real
# JVM Host clz doesn't have yet, art/corevector-fs#1 decision 13), no
# corevector.fs.host.digest-test (needs corevector.fs.host.digest, not
# .cljc — clz's runtime has no int-array yet, see that ns's docstring),
# no corevector.fs.watch.driver-test (needs a real thread — clz has none,
# art/corevector-fs#7), and no oracle-runner (test.check is JVM-only).
# replay-test, hash-test and watch-test still run here: none of them needs
# anything host-specific (watch-test drives a fake in-memory Host).
clz_out=$(clz -L src -L test test \
  test/corevector/fs/selector_test.cljc \
  test/corevector/fs/plan_test.cljc \
  test/corevector/fs/editor_test.cljc \
  test/corevector/fs/differ_test.cljc \
  test/corevector/fs/reconcile_test.cljc \
  test/corevector/fs/journal_test.cljc \
  test/corevector/fs/replay_test.cljc \
  test/corevector/fs/hash_test.cljc \
  test/corevector/fs/watch_test.cljc 2>&1) || fail=1
echo "$clz_out" | tail -4
if ! echo "$clz_out" | grep -Eq '^Ran [1-9][0-9]* tests\.$' ||
   ! echo "$clz_out" | grep -q ' 0 failures, 0 errors'; then
  fail=1
fi

echo
if [ "$fail" -eq 0 ]; then
  echo "all runtimes green"
else
  echo "FAILURES — see above"
fi
exit "$fail"
