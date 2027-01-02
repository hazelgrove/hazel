#!/usr/bin/env bash
# The performance report, locally or in CI (.github/workflows/perf-report.yml):
# build this checkout's measurements against a base and against this
# checkout, run both, and compare. How the comparison is built, and how to run
# it: docs/performance.md.
#
#   bench/perf-compare.sh [--time] [--rounds N] [--reps N] [--incr-rounds N]
#                         [--incr-reps N] [--timeout SECONDS] [--out DIR] BASE
#
# BASE is a git ref, checked out as a worktree under _perf/base (removed
# again on exit), or an existing checkout directory, whose own bench/ files
# are put back as they were on exit. Options not given take
# bench/perf_report.py's defaults. Run from anywhere, with the opam switch
# Hazel builds with: loaded (dune on PATH), or else found by `opam exec`.
# Leaves the report in OUT (default _perf/report): report.md, report.json,
# significant, and the build logs. Fails, after writing them, if something
# could not be measured (perf_report.py's `failures`).
set -euo pipefail

OUT=""
REPORT_OPTS=()
TARGETS=(perf_work perf_incr hazel_bench)
CREATED_WORKTREE=false
HEAD="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)"
TIME=false
while [ $# -gt 0 ]; do
  case "$1" in
    --time) REPORT_OPTS+=("$1"); TIME=true; shift ;;
    --out|--rounds|--reps|--incr-rounds|--incr-reps|--timeout)
      if [ $# -lt 2 ]; then echo "$1 requires a value" >&2; exit 2; fi
      if [ "$1" = --out ]; then OUT="$2"; else REPORT_OPTS+=("$1" "$2"); fi
      shift 2 ;;
    -*) echo "unknown option $1" >&2; exit 2 ;;
    *) break ;;
  esac
done
if [ $# -ne 1 ]; then
  echo "usage: $0 [--time] [--rounds N] [--reps N] [--incr-rounds N] [--incr-reps N] [--timeout SECONDS] [--out DIR] BASE" >&2
  exit 2
fi
if [ "$1" -ef "$HEAD" ]; then
  echo "$0: BASE is this checkout; give the base as a ref or another directory" >&2
  exit 2
fi
if $TIME; then
  # Check the ref and report options before refusing a busy host.
  if [ ! -d "$1" ]; then git -C "$HEAD" rev-parse --verify "$1^{commit}" >/dev/null || exit 2; fi
  (cd "$HEAD/bench" && python3 -c 'import argparse, perf_report as p
p.parse_options(argparse.ArgumentParser())
p.quiet_machine()' "${REPORT_OPTS[@]}")
  TARGETS=(hazel_bench)
  OUT="${OUT:-$HEAD/_perf/timing}"
fi
OUT="${OUT:-$HEAD/_perf/report}"
mkdir -p "$OUT"
OUT="$(cd "$OUT" && pwd)"

if [ -d "$1" ]; then
  BASE="$(cd "$1" && pwd)"
else
  BASE="$HEAD/_perf/base"
  if [ -e "$BASE" ]; then
    git -C "$HEAD" worktree remove --force "$BASE" 2>/dev/null || rm -rf "$BASE"
  fi
  git -C "$HEAD" worktree add --detach "$BASE" "$1"
  CREATED_WORKTREE=true
fi

# Labels for the report, taken before the head's harness is copied into the
# base. Locally, a checkout with uncommitted changes is not the commit it
# names. (Not in CI, whose checkouts are of exact commits, and where the
# toolchain setup can touch tracked files such as package-lock.json.)
label() {
  local sha
  sha="$(git -C "$1" rev-parse --short HEAD 2>/dev/null)" || { basename "$1"; return; }
  if [ -z "${CI:-}" ] && [ -n "$(git -C "$1" status --porcelain 2>/dev/null)" ]; then
    sha="$sha-dirty"
  fi
  echo "$sha"
}
BASE_LABEL="$(label "$BASE")"
HEAD_LABEL="$(label "$HEAD")"

HARNESS="bench/dune bench/editorWork.re bench/editorWork.rei bench/sameResults.re bench/sameResults.rei
  bench/perf_work.re bench/perf_incr.re bench/hazel_bench.re
  src/hzt/dune src/hzt/HztText.re src/hzt/HztText.rei src/hzt/TutorialSections.re src/hzt/TutorialSections.rei"

# The base's own harness, if it has one (none before this report existed):
# kept to fall back on, and to put back on exit.
OWN="$OUT/base-own-harness"
rm -rf "$OWN"
CREATED_DIRS=()
for d in bench src/hzt; do
  mkdir -p "$OWN/$d"
  if [ ! -d "$BASE/$d" ]; then
    # A base from before the directory existed: the head's harness still goes in.
    mkdir -p "$BASE/$d"
    CREATED_DIRS+=("$d")
  fi
done
for f in $HARNESS; do
  if [ -f "$BASE/$f" ]; then cp -p "$BASE/$f" "$OWN/$f"; fi
done
own_harness() { [ -f "$OWN/bench/dune" ] && [ -f "$OWN/bench/$1.re" ]; }
use_own_harness() {
  for f in $HARNESS; do
    if [ -f "$OWN/$f" ]; then cp -p "$OWN/$f" "$BASE/$f"; else rm -f "$BASE/$f"; fi
  done
}
restore_base() {
  # A worktree made here goes again; it keeps nothing worth having (the
  # next run would replace it anyway).
  if $CREATED_WORKTREE; then
    git -C "$HEAD" worktree remove --force "$BASE" || true
    return
  fi
  use_own_harness
  for d in ${CREATED_DIRS[@]+"${CREATED_DIRS[@]}"}; do
    rmdir "$BASE/$d" 2>/dev/null || true
  done
}
trap restore_base EXIT

# dune directly where the switch is already loaded, as in CI, whose toolchain
# setup puts no opam on PATH (setup-hazel-toolchain's fast path). A checkout
# with a switch of its own is loaded only if that switch is. Otherwise opam
# finds the switch, from the head checkout.
switch_loaded() {
  local prefix="${OPAM_SWITCH_PREFIX:-}"
  [ -n "$prefix" ] && [ -x "$prefix/bin/dune" ] &&
    case ":$PATH:" in *":$prefix/bin:"*) true ;; *) false ;; esac &&
    { [ ! -d "$HEAD/_opam" ] || [ "$prefix" -ef "$HEAD/_opam" ]; }
}
if switch_loaded; then
  DUNE=(dune)
elif command -v opam >/dev/null; then
  DUNE=(opam exec -- dune)
else
  echo "$0: no opam on PATH, and no opam switch with dune loaded" >&2
  exit 1
fi

# Each bundle on its own, so one that does not compile leaves the other, and
# copied out of _build as soon as it is built, so a later build in the same
# checkout (the base's own harness) cannot replace or remove it. OUT's old
# bundles are removed first, and one is copied only after its build succeeds,
# so a failed build cannot report an old one. _build's are left alone: dune
# does not make a deleted .bc.js again (dune 3.25, with or without the shared
# cache): it ends with 0 and no file, which counts as a failed build here.
# The build runs from the head checkout (see above); --root keeps dune from
# climbing out of the base checkout into an enclosing workspace.
rm -rf "$OUT/bundles"
mkdir -p "$OUT/bundles/base" "$OUT/bundles/head"
build() {
  local side="$1" dir="$2" target="$3" log_name="$4"
  local log="$OUT/build-$log_name-$target.log"
  local bundle="$dir/_build/default/bench/$target.bc.js"
  if (cd "$HEAD" && "${DUNE[@]}" build --root "$dir" --profile release \
      "./bench/$target.bc.js" >"$log" 2>&1) && [ -f "$bundle" ]; then
    cp "$bundle" "$OUT/bundles/$side/"
  else
    echo "bench/$target.bc.js did not build on the $log_name:" >&2
    tail -40 "$log" >&2
    return 1
  fi
}

# Whose harness each base bundle is: head, base (its own) or none.
WORK_HARNESS=none
INCR_HARNESS=none
TIME_HARNESS=none
set_harness() {
  case "$1" in
    perf_work) WORK_HARNESS="$2" ;;
    perf_incr) INCR_HARNESS="$2" ;;
    hazel_bench) TIME_HARNESS="$2" ;;
  esac
}

# A head from before a file existed has a bench/dune that does not need it.
for f in $HARNESS; do
  if [ -f "$HEAD/$f" ]; then cp "$HEAD/$f" "$BASE/$f"; fi
done
FAILED=""
for target in "${TARGETS[@]}"; do
  if build base "$BASE" "$target" base; then
    set_harness "$target" head
  else
    FAILED="$FAILED $target"
  fi
  build head "$HEAD" "$target" head ||
    echo "::warning::bench/$target did not build on the head; the report says so"
done

if [ -n "$FAILED" ]; then
  use_own_harness
  for target in $FAILED; do
    if own_harness "$target" && build base "$BASE" "$target" base-own; then
      echo "::notice::the head's bench/$target.re does not build on the base; measured the base with its own"
      set_harness "$target" base
    else
      echo "::warning::bench/$target could not be built for the base; the report says so"
    fi
  done
fi

# Programs as paths relative to the head checkout, so they read the same in
# both sides' results.
cd "$HEAD"
own_flags=()
for target in "${TARGETS[@]}"; do
  if own_harness "$target"; then own_flags+=(--base-own-harness "$target"); fi
done
python3 bench/perf_report.py \
  --base-bundles "$OUT/bundles/base" --head-bundles "$OUT/bundles/head" \
  --base-work-harness "$WORK_HARNESS" --base-incr-harness "$INCR_HARNESS" \
  --base-time-harness "$TIME_HARNESS" \
  ${own_flags[@]+"${own_flags[@]}"} \
  --programs hazel-programs bench/eval-bench.hz \
  --eval-bench bench/eval-bench.hz \
  ${REPORT_OPTS[@]+"${REPORT_OPTS[@]}"} \
  --base-label "$BASE_LABEL" --head-label "$HEAD_LABEL" \
  --out "$OUT"
