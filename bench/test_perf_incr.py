"""Smoke tests for the incremental harness. Build bench/perf_incr.bc.js first.

The report workflow runs Python discovery before building any bundles,
so these tests run only when the local bundle is present.
"""

import json
from pathlib import Path
import subprocess
import tempfile
import unittest

HARNESS = Path(__file__).resolve().parents[1] / "_build/default/bench/perf_incr.bc.js"
COMMAND = ["node", "--expose-gc", "--stack-size=8192", str(HARNESS)]


@unittest.skipUnless(HARNESS.is_file(), "build bench/perf_incr.bc.js first")
class PerfIncr(unittest.TestCase):
    def test_reps_must_be_positive(self):
        for n in ("0", "-1"):
            with self.subTest(reps=n):
                run = subprocess.run(COMMAND + ["--reps", n], capture_output=True, text=True)
                self.assertEqual(run.returncode, 2)
                self.assertIn("--reps must be a positive integer", run.stderr)

    def test_edits_and_outcomes(self):
        programs = {
            "last.hz": "let x = 2 + 3 in x + 41",
            "branch.hz": "if true then 4 else 8",
            "string.hz": 'let x = 4 in (x, "last")',
            "tests.hz": "let f = fun x -> test x > 0 end in f(1); f(2); 3",
            "failed.hz": "test 2 + 2 == 4 end",
            "unfinished.hz": "test 2 + 2 == ? end",
            "error.hz": "let zero = 0 in 9 / zero",
            "none.hz": "true",
        }
        with tempfile.TemporaryDirectory() as tmp:
            for name, source in programs.items():
                (Path(tmp) / name).write_text(source)
            subprocess.run(COMMAND + ["--reps", "2", "--budget-ms", "60000",
                                      "--out", "results.json", "."],
                           cwd=tmp, check=True, capture_output=True)
            data = json.loads((Path(tmp) / "results.json").read_text())
        results = {Path(p["program"]).name: p for p in data["programs"]}
        self.assertEqual(results["last.hz"]["literal"], "41 -> 42")
        self.assertEqual(results["branch.hz"]["literal"], "8 -> 9")
        self.assertEqual(results["string.hz"]["literal"], '"last" -> "last!"')
        for name in ("last.hz", "branch.hz", "string.hz", "tests.hz"):
            p = results[name]
            self.assertEqual(p["status"], "ok", name)
            for field in ("scratch_ms", "incr_ms", "pass_ms"):
                self.assertEqual(len(p[field]), 2)
            for prepass, total in zip(p["pass_ms"], p["incr_ms"]):
                self.assertLessEqual(prepass, total)
        for name, status in (("failed.hz", "failed-test"), ("unfinished.hz", "indet"),
                             ("error.hz", "indet"), ("none.hz", "no-literal")):
            self.assertEqual(results[name]["status"], status, name)
            self.assertNotIn("incr_ms", results[name])


if __name__ == "__main__":
    unittest.main()
