#!/usr/bin/env bash
# Run from b590397463's repository root, with the project's opam switch.
# Set OUT to an absolute scratch directory. Only archived benchmarks are edited.
# With the release bench/hazel_bench.bc.js built at the tip:
#   bash bench/cold-syntax.sh self
#   bash bench/cold-syntax.sh build 7ef5811721 b590397463 98e73c6581 4b13b786ec 3f07f9ce1c
# For each of count, warm (ROUNDS=5), trace and order, pass the same revisions
# after the mode. Each round cycles through them in separate Node processes.
# "order" repeats the report sequence. "trace" isolates cold syntax after
# five warmups. Both trace GC only for attribution, never for timing results.
set -euo pipefail
out=${OUT:?set OUT}
tip=b590397463
bundle=_build/default/bench/hazel_bench.bc.js
mkdir -p "$out"
case "$1" in
self)
  PYTHONPATH=bench python3 - "$bundle" "$out" <<'PY'
import perf_report as report, statistics, sys
for i in range(3):
    sides = report.measure_timings(dict.fromkeys(('base','head'), sys.argv[1]),
                                    5, 1, 'bench/eval-bench.hz', sys.argv[2], 300)
    for side, data in sides.items():
        samples = data['samples']['let500/cold/syntax']
        print(i, side, samples, statistics.median(samples), flush=True)
PY
  ;;
build)
  shift
  for rev in "$@"; do
    dir="$out/$rev"
    mkdir "$dir"
    git archive "$rev" | tar -x -C "$dir"
    for f in editorWork.re editorWork.rei hazel_bench.re; do
      git show "$tip:bench/$f" > "$dir/bench/$f"
    done
    # The printing row's older replace returns only the pieces.
    if grep -q 'let replace: Piece.segment => t;' "$dir/src/haz3lcore/tiles/Segment.rei"; then
      sed -i 's/fst(Segment.IDs.replace(\[p\]))/[Segment.IDs.replace_piece(p)]/' "$dir/bench/editorWork.re"
    fi
    python3 - "$dir/bench/hazel_bench.re" <<'PY'
from pathlib import Path
import sys
path = Path(sys.argv[1])
src = path.read_text().replace('  ignore(b.run());', '''
  for (_ in 1 to int_of_string(Sys.getenv("WARM"))) {
    ignore(b.run());
  };''')
src = src.replace('  let t1 = now();', '''
  if (Sys.getenv("COUNT") == "yes") {
    let calls = function_calls(() => ignore(syntax(z, st)));
    Printf.printf("syntax %d repeat %d\\n%!", calls, function_calls(() => ignore(syntax(z, st))));
    let z2 = fresh_copy(z);
    let st2 = statics(z2);
    let go = () => ignore(MakeTerm.go(Zipper.unselect_and_zip(z2)));
    let first = function_calls(go);
    let hit = function_calls(go);
    let primed = function_calls(() => ignore(syntax(z2, st2)));
    Printf.printf("go %d hit %d primed %d\\n%!", first, hit, primed);
    exit(0);
  };
  let t1 = now();''')
src = src.replace('  let t1 = now();', """
  let trace = Sys.getenv("TRACE") == "yes";
  if (trace) {Printf.eprintf("BEGIN_SYNTAX\\n%!");};
  let t1 = now();""").replace("  let t2 = now();", """
  let t2 = now();
  if (trace) {Printf.eprintf("END_SYNTAX %.3f\\n%!", t2 -. t1);};""")
path.write_text(src)
PY
    dune build --root "$dir" --profile release bench/hazel_bench.bc.js
    cp "$dir/$bundle" "$out/$rev.js"
  done
  ;;
count|warm|trace|order)
  mode=$1
  shift
  export COUNT=no TRACE=no WARM=0
  options=(--expose-gc --stack-size=8192)
  args=(--filter let500/cold --reps 1)
  case "$mode" in
    count) COUNT=yes ;;
    warm) WARM=5; args=(--filter let500/cold --reps 5) ;;
    order) TRACE=yes; options+=(--trace-gc); WARM=1
           args=(--reps 1 --eval-bench bench/eval-bench.hz) ;;
    trace) TRACE=yes; options+=(--trace-gc); WARM=5 ;;
  esac
  for ((i=1; i<=${ROUNDS:-1}; ++i)); do
    for rev in "$@"; do
      file="$out/$mode-$i-$rev"
      node "${options[@]}" "$out/$rev.js" "${args[@]}" --out "$file.json" > "$file.log" 2>&1
      echo "$rev round $i"
      case "$mode" in
        count) cat "$file.log" ;;
        warm) grep 'let500/cold/syntax' "$file.json" ;;
        trace|order) awk '/^(let[0-9]+|rich)\//{name=$0}
          /BEGIN_SYNTAX/{active=1;n=0}
          active && /Scavenge|Mark-Compact|Mark-sweep|Minor Mark/{n++}
          /END_SYNTAX/{print name,$2,n;active=0}' "$file.log" ;;
      esac
    done
  done
  ;;
*) exit 2 ;;
esac
