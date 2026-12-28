#!/bin/bash
set -eu
python3 readers/build.py
export LEVEL=0 FAST_FAIL=1 TRIALS=0 MODES=Ordinary,StandingWasmRoot
SHAPES=rename99 bash cross/reads37.sh 400 reads1
