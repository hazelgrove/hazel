#!/bin/bash
set -eu
python3 first/prepare.py
python3 breadth/diagnose.py
python3 next/scale.py
python3 next/prepare.py
python3 next/folds.py
python3 demand/build.py
