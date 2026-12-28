#!/bin/bash
set -eu
cd "$(dirname "$0")/.."
export LEVEL=0 FAST_FAIL=1
measure(){
 echo "SERIES $1 $2 $3 $4 $(date -Is)"
 SHAPES="$3" TRIALS="$4" MODES="$5" bash "cross/$1.sh" "$2" "$6" || { echo "INSPECT $6"; tail -4 "chain$2-$6/browser.log"|cut -c1-130;return 1; }
}
graph=Ordinary,StandingWasm
all=Cold,Ordinary,StandingWasm
measure fold37 400 end 1,2,0 Ordinary,StandingWasm,StandingWasmFold fold-pair || true
measure negative37 400 end 0 StandingWasmFold negative || true
export SHORT=1 CYCLES=0
measure count37 400 fan 0 "$graph" fancheck || exit 1
measure count37 1600 fan 0 "$graph" fancheck || exit 1
measure scale37 400 fan 1,2,0 "$all" fan || true
measure scale37 1600 'two fan' 1,2,0 "$all" scaled || true
measure count37 6400 two 0 "$graph" longsize && measure count37 6400 fan 0 "$graph" fancheck || true
