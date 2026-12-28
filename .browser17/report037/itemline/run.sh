#!/bin/bash
set -eu
python3 itemline/build.py
export LEVEL=0 FAST_FAIL=1 TRIALS=0 SHAPES="rename99 renameMany" MODES=Ordinary
bash cross/item37.sh 400 dsctx3
