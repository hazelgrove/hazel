#!/usr/bin/env bash
# TRIAL. Each suite with module programs in a process of its own.
out=$1; mkdir -p "$out"
for suite in Statics.ModuleDesign Statics.Modules Evaluator.Modules Statics.LivelitsList; do
  ( : > "$out/$suite.jsonl"
    HAZEL_TWO_NAMES="$out/$suite.jsonl" HAZEL_JUNIT_PATH="$out/$suite.xml" bash test/run_node.sh test "$suite" > "$out/$suite.log" 2>&1
    echo "$suite exit $?: $(grep -aE 'tests? run|failure' "$out/$suite.log" | tail -1)" ) &
done
wait
