#!/bin/bash
set -eu
python3 replay37/mutate.py
LEVEL=0 FAST_FAIL=1 SHAPES=two MODES=Ordinary TRIALS=1 REPEATS=0 bash cross/mutate37.sh 400 omit2
