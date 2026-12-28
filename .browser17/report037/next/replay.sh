#!/bin/bash
set -eu
cd "$(dirname "$0")/.."
python3 first/prepare.py
python3 breadth/diagnose.py
python3 next/scale.py
python3 next/prepare.py
export LEVEL=0 FAST_FAIL=1
SHAPES=two TRIALS=0 MODES=Ordinary,StandingWasm,PrefixWasm bash cross/diagnostic.sh 1600 sizeprobe
SHAPES=two TRIALS=0 MODES=StandingWasmSplit bash cross/wire37.sh 400 wire3
SHAPES=two TRIALS=1,2,0 MODES=Ordinary,StandingWasm,StandingWasmSplit bash cross/split37.sh 400 split-pair
SHAPES="rename99 rename199" TRIALS=1,2,0 MODES=Ordinary,PrefixWasm,StandingWasm bash cross/edited37.sh 400 scoped-pair
bash next/measure.sh
python3 next/analyze.py
