#!/usr/bin/env bash
set -eu
d=native-core-study
bash "$d/build.sh"
python3 "$d/run.py" bench > "$TMPDIR/bench.log" 2>&1
python3 "$d/data.py" 20000
export SWEEP=1
python3 "$d/run.py" compare > "$TMPDIR/runs.log" 2>&1
python3 "$d/run.py" depth > "$TMPDIR/outbox/depth.txt" 2>&1
python3 "$d/count.py" > "$TMPDIR/outbox/counts.txt"
{
  uname -ms
  ulimit -s
  ocamlopt -version
  node -p 'JSON.stringify(process.versions)'
  opam list --switch=hazel-js-upgrade --installed --short --columns=name,version core bignum zarith zarith_stubs_js js_of_ocaml re uuseg uucp
  for report in "$TMPDIR"/observed/*.bench.*[0-9]; do
    printf '%s ' "${report##*/}"
    cat "$report"
  done
} > "$TMPDIR/outbox/times.txt"
