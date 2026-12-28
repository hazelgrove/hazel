#!/bin/bash
set -eu
bash demand/prepare.sh
for phase in compact ordered wire scope readers reverse indexed itemline;do
  bash "$phase/run.sh"
done
bash compact/check.sh
