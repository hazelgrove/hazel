#!/bin/bash
set -eu
for phase in compact ordered wire scope readers reverse itemline position37 graph37 discover37;do
  python3 "$phase/check.py"
done
