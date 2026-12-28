#!/bin/bash
set -eu
python3 ordered/build.py
export LEVEL=0 FAST_FAIL=1 TRIALS=0 SHORT=1 CYCLES=0 MODES=StandingWasmRoot
SHAPES='fan double two' bash cross/order37.sh 400 owner3
SHAPES=fan bash cross/order37.sh 1600 owner3
