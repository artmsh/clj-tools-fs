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
# No tools.fs.host.jvm-test (needs java.nio.file), no
# tools.fs.host.digest-test (needs tools.fs.host.digest, not
# .cljc — clz's runtime has no int-array yet, see that ns's docstring),
# no tools.fs.watch.driver-test (needs a real thread — clz has none,
# art/clj-tools-fs#7), and no oracle-runner (test.check is JVM-only).
# replay-test, hash-test and watch-test run here: none of them needs
# anything host-specific (watch-test drives a fake in-memory Host).
#
# tools.fs.host.clz-test — the real-Host leg, art/clj-tools-fs#28 — is
# added below only when this runner's clz actually carries the art/clz#341
# primitives (clz v49+). Gated rather than unconditional because deploying
# a new clz to all three CI runners is a separate step from merging this
# repo, and a stale binary should skip that one namespace, not redden a
# leg that is otherwise genuinely green. Same skip-don't-fail shape as the
# two optional-dependency legs further down.
# A plain string, not an array: macOS still ships bash 3.2, where
# "${arr[@]}" on an *empty* array trips `set -u`. These paths never contain
# spaces, so word-splitting an unquoted variable is the portable spelling.
clz_host_test=""
if clz -e '(fs/lstat "/")' >/dev/null 2>&1; then
  clz_host_test=test/tools/fs/host/clz_test.clj
else
  echo "   host.clz-test skipped — this clz predates art/clz#341 (needs v49+)"
fi
# shellcheck disable=SC2086  # deliberate split: empty means "no extra file"
clz_out=$(clz -L src -L test test \
  $clz_host_test \
  test/tools/fs/fs_test.cljc \
  test/tools/fs/selector_test.cljc \
  test/tools/fs/plan_test.cljc \
  test/tools/fs/editor_test.cljc \
  test/tools/fs/differ_test.cljc \
  test/tools/fs/reconcile_test.cljc \
  test/tools/fs/journal_test.cljc \
  test/tools/fs/replay_test.cljc \
  test/tools/fs/hash_test.cljc \
  test/tools/fs/watch_test.cljc \
  test/tools/fs/folding_test.cljc 2>&1) || fail=1
echo "$clz_out" | tail -4
if ! echo "$clz_out" | grep -Eq '^Ran [1-9][0-9]* tests[ .]' ||
   ! echo "$clz_out" | grep -q ' 0 failures, 0 errors'; then
  fail=1
fi

echo
echo "── fs/relation (optional dep) ─────────────"
# tools.fs.relational is the one namespace with a dependency, and it
# is optional (art/clj-tools-fs#7): it has its own alias, its own test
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
  if ! echo "$clz_rel_out" | grep -Eq '^Ran [1-9][0-9]* tests[ .]' ||
     ! echo "$clz_rel_out" | grep -q ' 0 failures, 0 errors'; then
    fail=1
  fi
fi

echo
echo "── dirspec (optional dep) ─────────────────"
# Same shape as the fs/relation leg above, over clj-tools-parsers.
ds_root=../clj-tools-parsers
if [ ! -d "$ds_root" ]; then
  echo "skipped — $ds_root not checked out"
else
  clojure -M:dirspec || fail=1
  bb dirspec || fail=1
  clz_ds_out=$(clz -L src -L test -L "$ds_root/src" script/clz-dirspec.clj 2>&1) || fail=1
  echo "$clz_ds_out" | tail -3
  if ! echo "$clz_ds_out" | grep -Eq '^Ran [1-9][0-9]* tests[ .]' ||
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
