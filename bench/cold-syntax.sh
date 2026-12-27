#!/usr/bin/env bash
# Run from b590397463's repository root, with the project's opam switch.
# Use a fresh directory for OUT. Only archived benchmark sources are edited.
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
path.write_text(src)
PY
    dune build --root "$dir" --profile release bench/hazel_bench.bc.js
    cp "$dir/$bundle" "$out/$rev.js"
  done
  ;;
esac
