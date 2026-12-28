#!/bin/bash
set -eu
bash demand/prepare.sh
for phase in compact ordered wire scope readers reverse indexed itemline position37 graph37 discover37;do
  bash "$phase/run.sh"
done
bash compact/check.sh
