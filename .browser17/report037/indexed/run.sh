#!/bin/bash
set -eu
python3 indexed/build.py
export LEVEL=0 FAST_FAIL=1 TRIALS=0 MODES=StandingWasmRoot
SHAPES="rename99 renameMany" bash cross/indexed37.sh 400 direct1
SHAPES=rename799 bash cross/indexed37.sh 1600 direct1
