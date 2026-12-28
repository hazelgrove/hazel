#!/bin/bash
set -eu
python3 reverse/build.py
export LEVEL=0 FAST_FAIL=1 TRIALS=0 MODES=StandingWasmRoot
SHAPES=rename99 bash cross/refs37.sh 400 refs1
SHAPES=renameMany bash cross/refs37.sh 400 many1
SHAPES=rename799 bash cross/refs37.sh 1600 refs1
