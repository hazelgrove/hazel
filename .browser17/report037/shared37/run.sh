#!/bin/bash
set -eu
export LEVEL=0 FAST_FAIL=1 SHAPES="$3" MODES="${4:-Cold,Ordinary,SharedWasm}" TRIALS="${5:-0,1,2}"
bash cross/shared37.sh "$1" "$2"
