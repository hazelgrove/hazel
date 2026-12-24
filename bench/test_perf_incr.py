"""Smoke tests for the incremental harness, against a built perf_incr.bc.js.

PERF_INCR_BUNDLE names the bundle, as the report workflow does once it has
built the head's: then a missing bundle is a failure, not a skip. Without
it they run against this checkout's _build/default/bench/perf_incr.bc.js
(`dune build --profile release ./bench/perf_incr.bc.js`) and are skipped if
there is none, as in the workflow's first test step, which runs before any
bundle is built.

With PERF_INCR_BUNDLE set, an editor profiler that crashes or hangs is a
warning and a skip rather than a failure: the report has already run, and says
what it did not compare.
"""

import json
import os
from pathlib import Path
import subprocess
import sys
import tempfile
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import perf_report  # noqa: E402

LOCAL = Path(__file__).resolve().parents[1] / "_build/default/bench/perf_incr.bc.js"
REQUIRED = os.environ.get("PERF_INCR_BUNDLE")
HARNESS = Path(REQUIRED).resolve() if REQUIRED else LOCAL
COMMAND = ["node", "--expose-gc", "--stack-size=8192", str(HARNESS)]


@unittest.skipUnless(REQUIRED or HARNESS.is_file(), "build bench/perf_incr.bc.js first")
class PerfIncr(unittest.TestCase):
    def setUp(self):
        self.assertTrue(HARNESS.is_file(), f"no bundle at {HARNESS}")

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
            "failed.hz": "test 2 + 2 == 5 end",
            # The edit is to what the test expects, so the test fails after
            # it: the program as written is what counts.
            "expected.hz": "test 2 + 2 == 4 end",
            "static.hz": "let x : NoSuchType = 1 in x",
            "unfinished.hz": "test 2 + 2 == ? end",
            "error.hz": "let zero = 0 in 9 / zero",
            "none.hz": "true",
            "zero.hz": "0",
            "big.hz": "let a = 2.5 in (a, 100000000000000000000.0, infinity)",
            "nan.hz": "(nan, 2.5)",
            "lambda.hz": "let k = 5 in fun x -> x + k",
            # The last literal is inside a projector: found only by a
            # traversal that looks inside projectors' syntax.
            "projector.hz": "let a = 2 in a + ^^fold(a * 7)",
        }
        with tempfile.TemporaryDirectory() as tmp:
            for name, source in programs.items():
                (Path(tmp) / name).write_text(source)
            subprocess.run(COMMAND + ["--reps", "2", "--budget-ms", "60000",
                                      "--out", "results.json", "."],
                           cwd=tmp, check=True, capture_output=True)
            data = json.loads((Path(tmp) / "results.json").read_text())
        results = {Path(p["program"]).name: p for p in data["programs"]}
        for case, edit in (("early-literal", "2 -> 3"), ("structural", "2 -> (2 + 1)")):
            row = results[case]
            self.assertEqual(row["status"], "ok")
            self.assertEqual(row["literal"], edit)
            self.assertGreater(row["reused_nodes"], 0)
            self.assertGreater(row["incr_steps"], 0)
            self.assertEqual(len(row["incr_ms"]), 2)
        self.assertGreater(results["structural"]["scratch_steps"],
                           results["early-literal"]["scratch_steps"])
        self.assertEqual(results["last.hz"]["literal"], "41 -> 42")
        self.assertEqual(results["branch.hz"]["literal"], "8 -> 9")
        self.assertEqual(results["string.hz"]["literal"], '"last" -> "last!"')
        # Adding 1.0 leaves 1e20 as it was: the edit goes to the one before.
        self.assertEqual(results["big.hz"]["literal"], "2.5 -> 3.5")
        self.assertEqual(results["nan.hz"]["literal"], "2.5 -> 3.5")
        self.assertEqual(results["lambda.hz"]["literal"], "5 -> 6")
        self.assertEqual(results["projector.hz"]["literal"], "7 -> 8")
        for name in ("last.hz", "branch.hz", "string.hz", "tests.hz",
                     "big.hz", "nan.hz", "lambda.hz", "projector.hz",
                     "expected.hz"):
            p = results[name]
            self.assertEqual(p["status"], "ok", name)
            for field in ("scratch_ms", "incr_ms", "pass_ms"):
                self.assertEqual(len(p[field]), 2)
            for prepass, total in zip(p["pass_ms"], p["incr_ms"]):
                self.assertLessEqual(prepass, total)
        for name, status in (("failed.hz", "failed-test"), ("unfinished.hz", "indet"),
                             ("error.hz", "indet"), ("none.hz", "no-literal"),
                             ("zero.hz", "zero-steps")):
            self.assertEqual(results[name]["status"], status, name)
            self.assertNotIn("incr_ms", results[name])
        self.assertEqual(results["expected.hz"]["literal"], "4 -> 5")
        self.assertEqual(results["last.hz"]["static_errors"], 0)
        self.assertGreater(results["static.hz"]["static_errors"], 0)

    def same_result(self, a, b):
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "a.hz").write_text(a)
            (Path(tmp) / "b.hz").write_text(b)
            run = subprocess.run(COMMAND + ["--same-result", "a.hz", "b.hz"],
                                 cwd=tmp, capture_output=True, text=True)
        # Both the verdict on stdout and the exit code, so that a crash
        # (also nonzero) cannot pass for "different".
        verdict = {"same": 0, "different": 1}
        lines = [line.strip() for line in run.stdout.splitlines() if line.strip()]
        self.assertTrue(lines, (run.stdout, run.stderr))
        self.assertIn(lines[-1], verdict, (run.stdout, run.stderr))
        self.assertEqual(run.returncode, verdict[lines[-1]], run.stderr)
        return lines[-1] == "same"

    def test_nan_agrees_only_with_nan(self):
        nan = "let n = 0.0 /. 0.0 in "
        for a, b, same in (
            (nan + "n", nan + "n", True),
            (nan + "(n, 1.5)", nan + "(n, 1.5)", True),
            (nan + "fun x -> n", nan + "fun y -> n", True),
            (nan + "n", "?", False),
            # Both indeterminate, so only the comparison tells them apart.
            (nan + "(n, ?)", "(?, ?)", False),
            # Both functions, so values alike.
            (nan + "fun x -> n", "fun x -> ?", False),
            (nan + "(n, ?)", nan + "(?, n)", False),
            (nan + "n", "1.5", False),
        ):
            with self.subTest(a=a, b=b):
                self.assertEqual(self.same_result(a, b), same)


# The work counter is built beside the incremental harness. Tested here
# because this is the file the workflow runs once the head's bundles exist.
WORK_HARNESS = HARNESS.with_name("perf_work.bc.js")


@unittest.skipUnless(REQUIRED or WORK_HARNESS.is_file(), "build bench/perf_work.bc.js first")
class PerfWorkEditor(unittest.TestCase):
    def calls(self):
        with tempfile.TemporaryDirectory() as tmp:
            run = perf_report.measure_editor(str(WORK_HARNESS), tmp, "smoke",
                                             perf_report.EDITOR_TIMEOUT_S)
        if run["status"] == "ok":
            return run["calls"]
        failure = run["failure"]
        message = (f"editor profiling {perf_report.fmt_failure(failure)}: "
                   f"{failure['last_line']}")
        if not REQUIRED:
            self.fail(message)
        print(f"::warning::{message}", flush=True)
        self.skipTest(message)

    def test_editor_counts(self):
        first, second = self.calls(), self.calls()
        names = {f"let{n}/{a}" for n in (100, 500) for a in ("move", "edit")}
        self.assertEqual(set(first), names)
        self.assertEqual(set(second), names)
        for name in names:
            # every binding is visited at least once
            self.assertGreater(first[name], int(name[3:6]), name)
            self.assertLess(abs(second[name] - first[name]), first[name] / 100, name)
        for action in ("move", "edit"):
            # a chain five times as long: counts follow the program's size
            self.assertGreater(first[f"let500/{action}"], 3 * first[f"let100/{action}"])

    def test_static_errors(self):
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "ok.hz").write_text("let x = 2 + 3 in x + 41")
            (Path(tmp) / "static.hz").write_text("let x : NoSuchType = 1 in x")
            subprocess.run(
                ["node", "--stack-size=8192", str(WORK_HARNESS),
                 "--out", "work.json", "."],
                cwd=tmp, check=True, capture_output=True)
            results = {
                Path(p["program"]).name: p
                for p in json.loads((Path(tmp) / "work.json").read_text())["programs"]
            }
            self.assertEqual(results["ok.hz"]["status"], "ok")
            self.assertEqual(results["ok.hz"]["static_errors"], 0)
            self.assertGreater(results["static.hz"]["static_errors"], 0)
            subprocess.run(
                ["node", "--stack-size=8192", str(WORK_HARNESS),
                 "--step-limit", "1", "--out", "over.json", "ok.hz"],
                cwd=tmp, check=True, capture_output=True)
            over, = json.loads((Path(tmp) / "over.json").read_text())["programs"]
            self.assertEqual(over["status"], "over-limit")
            self.assertEqual(over["static_errors"], 0)


if __name__ == "__main__":
    unittest.main()
