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
  test/corevector/fs/fs_test.cljc \
  test/corevector/fs/selector_test.cljc \
  test/corevector/fs/plan_test.cljc \
  test/corevector/fs/editor_test.cljc \
  test/corevector/fs/differ_test.cljc \
  test/corevector/fs/reconcile_test.cljc \
  test/corevector/fs/journal_test.cljc \
  test/corevector/fs/replay_test.cljc \
  test/corevector/fs/hash_test.cljc \
  test/corevector/fs/watch_test.cljc \
  test/corevector/fs/folding_test.cljc 2>&1) || fail=1
echo "$clz_out" | tail -4
if ! echo "$clz_out" | grep -Eq '^Ran [1-9][0-9]* tests\.$' ||
   ! echo "$clz_out" | grep -q ' 0 failures, 0 errors'; then
  fail=1
fi

echo
echo "── fs/relation (optional dep) ─────────────"
# corevector.fs.relational is the one namespace with a dependency, and it
# is optional (art/corevector-fs#7): it has its own alias, its own test
# runner and its own legs here, so a checkout without the sibling library
# still runs a full green suite. Skipped, not failed, when it is absent.
rel_root=../corevector-relational
if [ ! -d "$rel_root" ]; then
  echo "skipped — $rel_root not checked out"
else
  clojure -M:relational || fail=1
  bb relational || fail=1
  # Script mode, not `clz test`: the latter ignores -L and resolves from
  # the CWD only (art/clz#328), so it cannot see the sibling checkout.
  clz_rel_out=$(clz -L src -L test -L "$rel_root/src" script/clz-relational.clj 2>&1) || fail=1
  echo "$clz_rel_out" | tail -3
  if ! echo "$clz_rel_out" | grep -Eq '^Ran [1-9][0-9]* tests\.$' ||
     ! echo "$clz_rel_out" | grep -q ' 0 failures, 0 errors'; then
    fail=1
  fi
fi

echo
echo "── dirspec (optional dep) ─────────────────"
# Same shape as the fs/relation leg above, over corevector-parsers.
ds_root=../corevector-parsers
if [ ! -d "$ds_root" ]; then
  echo "skipped — $ds_root not checked out"
else
  clojure -M:dirspec || fail=1
  bb dirspec || fail=1
  clz_ds_out=$(clz -L src -L test -L "$ds_root/src" script/clz-dirspec.clj 2>&1) || fail=1
  echo "$clz_ds_out" | tail -3
  if ! echo "$clz_ds_out" | grep -Eq '^Ran [1-9][0-9]* tests\.$' ||
     ! echo "$clz_ds_out" | grep -q ' 0 failures, 0 errors'; then
    fail=1
  fi
fi

echo
if [ "$fail" -eq 0 ]; then
  echo "all runtimes green"
else
  echo "FAILURES — see above"
fi
exit "$fail"
