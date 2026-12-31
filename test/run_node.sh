#!/usr/bin/env bash

# Deterministic QCheck runs by default so random-draw findings don't
# red the suite mid-work; hunt new counterexamples explicitly with
# QCHECK_SEED=<n> sweeps (see Test_RoundtripFuzz header).
export QCHECK_SEED="${QCHECK_SEED:-42}"
# Shared wrapper for running the test JS with the correct node flags.
# Extra arguments are forwarded to the test runner.
#
# When IDB_STUB and TEST_JS env vars are set (by dune), uses those paths.
# Otherwise resolves paths from _build/default/test/. Dune's `test/dune`
# uses `(copy_files idb_stub.js)` so the stub is always mirrored to the
# build directory alongside the compiled JS.
#
# Node.js flags:
#  --require idb_stub.js: provide minimal IndexedDB globals for Node.js
#    (Ezjs_idb captures IDBKeyRange at module init time), and make writes to
#    a full pipe wait

if [ -z "$IDB_STUB" ] || [ -z "$TEST_JS" ]; then
  BUILD_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")/../_build/default/test" && pwd)"
  : "${IDB_STUB:=$BUILD_DIR/idb_stub.js}"
  : "${TEST_JS:=$BUILD_DIR/haz3ltest.bc.js}"
fi

# Even a single named test traverses the skipped cases in Alcotest. The
# full list now exceeds an 8 MiB stack. Allow up to 60000 KiB for V8,
# leaving a quarter of the native stack for Node and its callers.
stack=80000
hard=$(ulimit -Hs)
soft=$(ulimit -Ss)
if [[ "$hard" != unlimited ]] && (( hard < stack )); then
  stack=$hard
fi
if [[ "$soft" != unlimited ]] && (( soft < stack )); then
  ulimit -Ss "$stack" || stack=$soft
fi
TEST_CMD=(node --stack-size=$((stack * 3 / 4)) --require "$IDB_STUB" "$TEST_JS")

# Node keeps the bundle's compiled code, which saves each process about a second
# of its start (Node 22.1 on; older ones ignore this). Kept in _build but outside
# _build/default, where dune deletes unknown files. Set NODE_COMPILE_CACHE to
# put it elsewhere, or to nothing to do without.
if [ -z "${NODE_COMPILE_CACHE+set}" ]; then
  case "$INSIDE_DUNE" in
    /*) NODE_COMPILE_CACHE="$(dirname "$INSIDE_DUNE")/node-compile-cache" ;;
    *) NODE_COMPILE_CACHE="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)/_build/node-compile-cache" ;;
  esac
  export NODE_COMPILE_CACHE
fi

# The suite is split between processes, one per core up to 16. Each builds the
# whole list of tests and runs its share (HAZEL_TEST_SHARD, see SuiteShard.rei).
#
# HAZEL_TEST_SHARDS sets the number of processes; 1 runs the suite in one
# process with its usual output. DUNE_JOBS is next, as machines hosting several
# CI runners set it to each one's share of the cores. Unless HAZEL_TEST_SHARDS
# is set, memory limits the number too.
is_count() {
  [[ "$1" =~ ^[1-9][0-9]*$ ]]
}

# The memory macOS can give out now, in KiB, or nothing if vm_stat's output is
# not as expected: its free, inactive and speculative pages, which are separate
# lists. Its purgeable pages are left out, as they are also counted as active or
# inactive ("overlapping subtotals" in meminfo(1)).
macos_available_kib() {
  vm_stat 2>/dev/null | awk '
    match($0, /page size of [0-9]+ bytes/) {
      size = substr($0, RSTART + length("page size of ")) + 0
    }
    /^Pages (free|inactive|speculative): +[0-9]+\.$/ { pages += $3; found++ }
    END { if (size > 0 && found == 3) printf "%.0f\n", pages * (size / 1024) }'
}

# How many shards fit in the memory available now: each peaks at about 2.8 GB,
# so one per 3 GiB, or 4 if the system does not say. HAZEL_TEST_MEMINFO is for
# this script's own tests; if it names no file, vm_stat is asked.
memory_shards() {
  local meminfo="${HAZEL_TEST_MEMINFO:-/proc/meminfo}" kib fit
  if [ -r "$meminfo" ]; then
    kib="$(awk '/^MemAvailable:/ { print $2 }' "$meminfo")"
  else
    kib="$(macos_available_kib)"
  fi
  if ! [[ "$kib" =~ ^[0-9]+$ ]]; then
    echo 4
    return
  fi
  fit=$((kib / (3 * 1024 * 1024)))
  echo $((fit > 1 ? fit : 1))
}

shard_count() {
  if [ -n "$HAZEL_TEST_SHARDS" ]; then
    echo "$HAZEL_TEST_SHARDS"
    return
  fi
  local wanted cores fit
  if is_count "$DUNE_JOBS"; then
    wanted="$DUNE_JOBS"
  else
    cores="$(nproc 2>/dev/null || sysctl -n hw.ncpu 2>/dev/null)"
    is_count "$cores" || cores=1
    wanted=$((cores < 16 ? cores : 16))
  fi
  fit="$(memory_shards)"
  echo $((wanted < fit ? wanted : fit))
}

run_in_one_process() {
  exec "${TEST_CMD[@]}" "$@"
}

# With four machines and 16 shards, machine 1 runs shards 1, 5, 9 and 13.
# Keep the global indices on disk. Only the job with all the reports can
# judge a law's minimum, or tell whether the whole run started any tests.
first=0
stride=1
if [ "$1" = --ci-part ]; then
  if [ "$#" -ne 3 ] || ! [[ $2 =~ ^(0|[1-9][0-9]*)/([1-9][0-9]*)$ ]]; then
    echo 'usage: HAZEL_TEST_SHARDS=N bash run_node.sh --ci-part i/M DIR' >&2
    exit 2
  fi
  first=${BASH_REMATCH[1]}
  stride=${BASH_REMATCH[2]}
  if ! is_count "$HAZEL_TEST_SHARDS" ||
    ((stride < 2 || first >= stride || HAZEL_TEST_SHARDS % stride != 0)); then
    echo 'each CI part needs an equal, positive share of the shards' >&2
    exit 2
  fi
  SHARD_DIR=$3
  mkdir "$SHARD_DIR" || exit 1
  SHARDS=$HAZEL_TEST_SHARDS
  shift 3
else
  # A caller naming tests or asking for other output wants Alcotest's own output,
  # and one setting HAZEL_TEST_SHARD is doing the splitting. -q and --quick-tests
  # are Alcotest's only spellings of its quick filter (--help): an option it
  # rejects must not be split. This comes before the number of processes is read,
  # as these runs do not use it.
  [ -z "$HAZEL_TEST_SHARD" ] || run_in_one_process "$@"
  for arg in "$@"; do
    case "$arg" in
      -q | --quick-tests) ;;
      *) run_in_one_process "$@" ;;
    esac
  done

  SHARDS="$(shard_count)"
  [ "$SHARDS" != 1 ] || run_in_one_process "$@"

  # A run that is refused or interrupted must not leave an earlier run's report to
  # be read as its own.
  JUNIT_OUT="${HAZEL_JUNIT_PATH:-junit_tests.xml}"
  rm -f -- "$JUNIT_OUT" || exit 1

  if ! is_count "$SHARDS"; then
    echo "HAZEL_TEST_SHARDS must be a positive integer, not '$SHARDS'" >&2
    exit 2
  fi

  # Each run keeps its shards' logs and JUnit reports in a directory of its own,
  # as Alcotest does. Dune deletes unknown files from its build context
  # (_build/default), so under dune that is next to it.
  case "$INSIDE_DUNE" in
    /*) LOG_ROOT="$(dirname "$INSIDE_DUNE")/haz3ltest-shards" ;;
    *) LOG_ROOT=_build/haz3ltest-shards ;;
  esac
  mkdir -p "$LOG_ROOT" || exit 1
  SHARD_DIR="$(mktemp -d "$LOG_ROOT/XXXXXX")" || exit 1
fi

# Coverage needs no path per shard: under js_of_ocaml bisect_ppx ignores
# BISECT_FILE and writes bisect<random>.coverage to the current directory,
# retrying if the file exists, and bisect-ppx-report adds up all it finds.

# run_tests --show-skips sets this; the same values as there turn it off.
case "${SHOW_SKIPS:-0}" in
  0 | false | FALSE | no | NO) show_skips=0 ;;
  *) show_skips=1 ;;
esac

# Alcotest's last line, "Test Successful in 12.3s. 456 tests run.", which under
# GitHub Actions is followed by ::endgroup::, and in a slow run by the laws' lines.
summary_line() {
  awk '{ gsub(/::endgroup::/, "") } NF && !/^Law: / { last = $0 } END { print last }' "$1"
}

skip_lines() {
  awk '{
    line = $0
    gsub(/\033\[[0-9;]*m/, "", line)
    if (line ~ /^[[:space:]]*\[SKIP\]([[:space:]]|$)/) print
  }' "$1"
}

pids=()
# However this script ends, a hangup or a closed output included, no shard is to
# outlive it.
trap 'kill "${pids[@]}" 2>/dev/null' EXIT
trap 'exit 130' INT
trap 'exit 143' TERM

echo "Running the tests in $((SHARDS / stride)) processes (HAZEL_TEST_SHARDS=1 for one)"
echo "Logs: $SHARD_DIR"
for ((i = first; i < SHARDS; i += stride)); do
  # CI sets this where perf works, for bench/test_times.py.
  count=()
  [ "$HAZEL_TEST_COUNT_INSTRUCTIONS" != 1 ] ||
    count=(perf stat -x, -e instructions:u -o "$SHARD_DIR/$i.perf" --)
  HAZEL_LAW_REPORT="$SHARD_DIR/$i.laws" \
  HAZEL_TEST_SHARD="$i/$SHARDS" HAZEL_JUNIT_PATH="$SHARD_DIR/$i.xml" \
    "${count[@]}" "${TEST_CMD[@]}" "$@" >"$SHARD_DIR/$i.log" 2>&1 &
  pids[i]=$!
done

failed=()
codes=()
for ((i = first; i < SHARDS; i += stride)); do
  wait "${pids[i]}"
  code=$?
  # The system may now give its id to another process, which the trap must spare.
  unset "pids[i]"
  codes[i]=$code
  if ((stride > 1)); then
    echo "$code" >"$SHARD_DIR/$i.exit" || exit 1
  fi
  # perf exits with 0 also when a signal killed the tests, which then left no
  # complete report.
  if [ "$code" -eq 0 ] && [ -f "$SHARD_DIR/$i.xml" ] &&
    grep -Fq '</testsuites>' "$SHARD_DIR/$i.xml"; then
    [ "$show_skips" -eq 0 ] || skip_lines "$SHARD_DIR/$i.log"
    echo "shard $i/$SHARDS: $(summary_line "$SHARD_DIR/$i.log")"
  else
    failed+=("$i")
    echo "shard $i/$SHARDS: FAILED (exit $code), log below"
  fi
done

for i in "${failed[@]}"; do
  echo
  echo "===== shard $i/$SHARDS ====="
  cat "$SHARD_DIR/$i.log"
done

echo
status=0
if ((stride == 1)); then
  node "$(dirname "${BASH_SOURCE[0]}")/merge_junit.js" \
    "$JUNIT_OUT" "$SHARD_DIR" "${codes[@]}" || status=1
fi
if [ "${#failed[@]}" -gt 0 ]; then
  echo "${#failed[@]} of $((SHARDS / stride)) shards failed: ${failed[*]}"
  status=1
fi
exit "$status"
