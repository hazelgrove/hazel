#!/bin/bash
set -eu
export LEVEL=0 FAST_FAIL=1 SHAPES="$3" MODES=Ordinary TRIALS=1 REPEATS="${4:-6}"
bash cross/replay37.sh "$1" "$2"
