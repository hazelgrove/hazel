#!/usr/bin/env bash
# TRIAL. The suites with module programs, the long ones in shards, four
# processes at a time: count_tests.sh OUTDIR
out=$1; mkdir -p "$out"; export out
one() {
  suite=$1 i=$2 n=$3; f="$out/$suite.$i"
  : > "$f.jsonl"
  HAZEL_TEST_SHARD="$i/$n" HAZEL_TWO_NAMES="$f.jsonl" HAZEL_JUNIT_PATH="$f.xml" bash test/run_node.sh test "$suite" > "$f.log" 2>&1
  echo "$suite $i/$n exit $?: $(grep -aoE 'Test Successful.*run|[0-9]+ failures?.*' "$f.log" | tail -1)"
}
export -f one
{ for i in 0 1 2 3; do echo Statics.ModuleDesign $i 4; done
  for i in 0 1 2; do echo Statics.LivelitsList $i 3; done
  echo Evaluator.Modules 0 1; echo Statics.Modules 0 1; } |
  xargs -P 4 -L 1 bash -c 'one "$@"' _
