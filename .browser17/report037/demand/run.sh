#!/bin/bash
set -eu
python3 demand/build.py
export LEVEL=0 FAST_FAIL=1 SHORT=1 CYCLES=0 TRIALS=0 MODES=Ordinary,StandingWasm,StandingWasmRoot
for n in 400 1600;do SHAPES=two bash cross/auditroot.sh "$n" rootcheck;done
export MODES=StandingWasmRoot
SHAPES=fan bash cross/auditroot.sh 400 rootfan
SHAPES=end bash cross/auditroot.sh 400 rootend
SHAPES="rename99 rename199" bash cross/scoperoot.sh 400 rootnames
