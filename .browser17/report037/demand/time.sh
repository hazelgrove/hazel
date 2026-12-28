#!/bin/bash
set -eu
export LEVEL=0 FAST_FAIL=1 SHORT=1 CYCLES=0 TRIALS=1,2,0 SHAPES=two MODES=Ordinary,StandingWasm,StandingWasmRoot
bash cross/timeroot.sh 400 roottime
