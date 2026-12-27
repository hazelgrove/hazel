"""PR 3585 diagnostic. Run from repo root, inside steve build.
self uses the checkout's release bundle. build creates disposable git archives
under TMPDIR. count, warm and trace use those archives' release bundles.
"""
import os
from pathlib import Path
import subprocess as sp
import sys

import perf_report

tmp = Path(os.environ["TMPDIR"])
refs = ["252532b6fd", "e03630ad49", "48f82004c4", "976ca5ec48", "0c8bb44ad1"]
target = "bench/hazel_bench.bc.js"
program = "bench/eval-bench.hz"


def control():
    bundles = dict.fromkeys(["base", "head"], "_build/default/" + target)
    for i in range(3):
        folder = tmp / f"self-{i}"
        folder.mkdir(exist_ok=True)
        sides = perf_report.measure_timings(bundles, 5, 1, program, folder, 180)
        for side, data in sides.items():
            assert data["status"] == "ok", data
            print(i, side, data["samples"]["eval-bench/plain"], flush=True)


if __name__ == "__main__" and sys.argv[1] == "self":
    control()
