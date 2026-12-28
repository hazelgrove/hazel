#!/bin/bash
set -eu
export LEVEL=0 FAST_FAIL=1 TRIALS=0 SHAPES=end MODES=StandingWasmRoot
python3 compact/build.py
bash cross/compact.sh 400 compact2
bash cross/dropuse.sh 400 drop2
bash cross/compact.sh 1600 compact2
