#!/bin/bash
set -eu
python3 wire/build.py
export LEVEL=0 FAST_FAIL=1 TRIALS=0 SHAPES=end MODES=StandingWasmRoot
for n in 400 1600;do bash cross/send37.sh "$n" send2;done
