#!/bin/bash
set -eu
python3 scope/build.py
export LEVEL=0 FAST_FAIL=1 TRIALS=0 SHAPES="rename99 rename199" MODES=StandingWasmRoot
bash cross/view37.sh 400 view3
SHAPES=rename799 bash cross/view37.sh 1600 view4
