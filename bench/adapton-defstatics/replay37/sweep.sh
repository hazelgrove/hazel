#!/bin/bash
set -eu
python3 first/prepare.py
python3 shared37/build.py
python3 replay37/build.py
for n in 1600 400 6400; do
  for fixture in two bodies fan end rename$((n/2-1)) renameMissing; do
    if [ "$n" = 6400 ] && [ "$fixture" != two ] && [ "$fixture" != bodies ]; then continue; fi
    echo "Starting $n $fixture"
    bash replay37/run.sh "$n" "shared-$fixture" "$fixture" || echo "Check chain$n-shared-$fixture/browser.log"
  done
done
