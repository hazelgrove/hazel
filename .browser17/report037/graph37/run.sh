#!/bin/bash
set -eu
python3 graph37/build.py
export LEVEL=0 FAST_FAIL=1 TRIALS=0 SHAPES="renameMissing renameMany rename99" MODES=Ordinary
bash cross/graph37.sh 400 "${1:-graph1}"
