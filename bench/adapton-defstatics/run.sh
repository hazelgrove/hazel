#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")"
work=$(mktemp -d)
echo "Experiment files in $work/experiments-037"
archive=${REPORT_ARCHIVE:-$work/base.tar.gz}
if [[ -z ${REPORT_ARCHIVE:-} ]]; then
  curl -fsSL https://raw.githubusercontent.com/Adapton/adapton-reports/da55f794ec356870736c22d7f6790f60d63dedf1/reports/037/experiments-037.tar.gz -o "$archive"
fi
echo "0a8d9a8fd1e8028d3196aa8d6e290ba9ed4ede957a60421b06dddfd055b1dd2c  $archive" | sha256sum -c -
tar xzf "$archive" -C "$work"
cp -r first shared37 replay37 check.py "$work/experiments-037/"
cd "$work/experiments-037"
python3 reproduce.py verify
if [[ -z ${REPORT_PYTHON:-} ]]; then python3 reproduce.py setup; fi
python3 first/prepare.py
python3 shared37/build.py
python3 replay37/build.py
bash replay37/run.sh 400 smoke two 6
bash replay37/mutation.sh
python3 check.py
