#!/bin/bash
set -eu
for phase in compact ordered wire scope readers reverse itemline;do
  python3 "$phase/check.py"
done
