#!/usr/bin/env bash
# TRIAL. Each kind of program in a process of its own: count_programs.sh OUTDIR
out=$1; mkdir -p "$out"
run() { : > "$out/$1.jsonl"; node --stack-size=8192 -r ./src/CLI/polyfill.js _build/default/trial/two_names.bc.js "$out/$1.jsonl" "${@:2}" > "$out/$1.log" 2>&1; echo "$1 exit $?"; }
run own files trial/cases/*.hz trial/programs/*.hz trial/advice/*.hz &
run exercises exercises &
run slides slides &
run tutorials tutorials &
run corpus files $(find hazel-programs -name '*.hz') bench/eval-bench.hz &
wait
