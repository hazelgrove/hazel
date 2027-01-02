"""Smoke tests for the incremental harness, against a built perf_incr.bc.js.

PERF_INCR_BUNDLE names the bundle, as the report workflow does once it has
built the head's: then a missing bundle is a failure, not a skip. Without
it they run against this checkout's _build/default/bench/perf_incr.bc.js
(`dune build --profile release ./bench/perf_incr.bc.js`) and are skipped if
there is none, as in the workflow's first test step, which runs before any
bundle is built.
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
NODE = ["node", "--expose-gc", "--stack-size=8192"]
COMMAND = NODE + [str(HARNESS)]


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
            # The harness may stop sampling when its time budget expires.
            # Freeze its clock so --reps alone controls the sample count.
            clock = Path(tmp) / "clock.cjs"
            clock.write_text('Object.defineProperty(performance, "now", {value: () => 0});')
            subprocess.run(NODE + ["--require", str(clock), str(HARNESS),
                                   "--reps", "2", "--out", "results.json", "."],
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
            for field in ("scratch_ms", "incr_ms"):
                self.assertEqual(len(p[field]), 2)
        for name, status in (("failed.hz", "failed-test"), ("unfinished.hz", "indet"),
                             ("error.hz", "indet"), ("none.hz", "no-literal"),
                             ("zero.hz", "zero-steps")):
            self.assertEqual(results[name]["status"], status, name)
            self.assertNotIn("incr_ms", results[name])
        self.assertEqual(results["expected.hz"]["literal"], "4 -> 5")
        self.assertEqual(results["last.hz"]["static_errors"], 0)
        self.assertGreater(results["static.hz"]["static_errors"], 0)

    def compare(self, *args, **programs):
        with tempfile.TemporaryDirectory() as tmp:
            for name, source in programs.items():
                (Path(tmp) / f"{name}.hz").write_text(source)
            return subprocess.run(COMMAND + ["--compare", *args, "."], cwd=tmp,
                                  capture_output=True, text=True)

    def test_compare_passes_whatever_a_program_ends_as(self):
        run = self.compare(ok="let x = 2 in x + 41", failed="test 2 + 2 == 4 end",
                           indet="test 2 + 2 == ? end", none="true", zero="0")
        self.assertEqual(run.returncode, 0, run.stdout + run.stderr)
        # All but the one without a literal, and the two generated ones
        self.assertIn("6 programs give the same", run.stdout)

    def test_compare_fails_for_what_it_could_not_compare(self):
        run = self.compare("--step-limit", "1", sums="1 + 2 + 3 + 4")
        self.assertEqual(run.returncode, 1, run.stdout + run.stderr)
        self.assertIn("sums.hz: not compared: before any edit, it goes over the step limit",
                      run.stdout)

    def test_compare_says_that_only_the_edited_program_did_not_end(self):
        run = self.compare("--step-limit", "5000",
                           loop="let f = fun n -> if n == 2 then f(n) else 7 in f(1 + 0)")
        self.assertEqual(run.returncode, 1, run.stdout + run.stderr)
        self.assertIn("loop.hz, after the edit 0 -> 1 of its last number or string literal: "
                      "not compared: from scratch, it goes over the step limit", run.stdout)

    def test_a_run_with_the_cache_that_does_not_end_is_a_wrong_result(self):
        run = self.compare("--cached-step-limit", "1", sums="let x = 1 in x + 2 + 3")
        self.assertEqual(run.returncode, 1, run.stdout + run.stderr)
        self.assertIn("sums.hz, after the edit 3 -> 4 of its last number or string literal, "
                      "in the run with the cache: it goes over the step limit, "
                      "unlike the run from scratch", run.stdout)
        self.assertNotIn("not compared", run.stdout)
        # What the report reads as a wrong result
        self.assertIn("sums.hz: mismatch: run with the cache", run.stderr)

    def test_the_edit_of_a_long_string_shows_what_it_adds(self):
        run = self.compare("--stale", long=f'"{"a" * 100}{"z" * 30}"', short='"last"')
        self.assertIn(f'after the edit "...{"a" * 10}{"z" * 30}" -> '
                      f'"...{"a" * 10}{"z" * 30}!" of', run.stdout)
        self.assertIn('after the edit "last" -> "last!" of', run.stdout)

    def test_says_what_differs(self):
        for a, b, said in (
            ("(1, 2)", "(1, 3)", "final result: `(1, 2)` from scratch, `(1, 3)` with the cache"),
            ("test 1 == 1 end; 0", "test 1 == 2 end; 0",
             "test results: test 1 in the text, `test 1 == 1 end`: run 1 is Pass from scratch, Fail with the cache"),
            ("let f = fun x -> test x > 0 end in f(1); f(2); 3",
             "let f = fun x -> test x > 0 end in f(1); f(0); 3",
             "test results: test 1 in the text, `test x > 0 end`: run 2 is Pass from scratch, Fail with the cache"),
            ("let f = fun x -> test x > 0 end in f(1); f(2); 3",
             "let f = fun x -> test x > 0 end in f(1); 2; 3",
             "test results: test 1 in the text, `test x > 0 end`: runs: 2 from scratch, 1 with the cache"),
            ("test true end; 3", "3",
             "test results: test 1 in the text, `test true end`: evaluated only from scratch"),
            # Numbered as in the text, not as they ran
            ("let f = fun x -> test x > 0 end in test 1 == 1 end; f(1); 3",
             "let f = fun x -> test x > 0 end in test 1 == 1 end; f(0); 3",
             "test results: test 1 in the text, `test x > 0 end`: run 1 is Pass"),
            ("(1, ?)", "(1, 2)", "final result: unfinished from scratch, finished with the cache"),
            # Far into a long text, and between characters of several bytes
            (f'"{"é" * 300}a{"é" * 300}"', f'"{"é" * 300}b{"é" * 300}"', "éa"),
        ):
            with self.subTest(a=a, b=b):
                self.assertIn(said, self.verdict(a, b)[0])

    def same_result(self, a, b):
        return self.verdict(a, b)[1]

    def verdict(self, a, b):
        """What --same-result printed, and whether it found them the same."""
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
        return run.stdout, lines[-1] == "same"

    def test_which_results_are_the_same(self):
        nan = "let n = 0.0 /. 0.0 in "
        for a, b, same in (
            (nan + "n", nan + "n", True),
            (nan + "(n, 1.5)", nan + "(n, 1.5)", True),
            (nan + "fun x -> n", nan + "fun y -> n", True),
            (nan + "n", "?", False),
            # Both indeterminate, so only the comparison tells them apart.
            (nan + "(n, ?)", "(?, ?)", False),
            # What is inside a hole counts, and which hole it is.
            ("(5, 1 => 2)", "(5, 1 => 2)", True),
            ("(5, 1 => 2)", "(5, 1 => 3)", False),
            ("(1, ?)", "(1, $)", False),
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
STAGE_HARNESS = HARNESS.with_name("hazel_bench.bc.js")


class PerfWork(unittest.TestCase):
    @unittest.skipUnless(REQUIRED or STAGE_HARNESS.is_file(), "build bench/hazel_bench.bc.js first")
    def test_stage_counts(self):
        js = str(STAGE_HARNESS)
        timeout = perf_report.BLOCK_TIMEOUT_S
        program = str(Path(__file__).with_name("eval-bench.hz"))
        with tempfile.TemporaryDirectory() as tmp:
            all_families = perf_report.measure_blocks(js, tmp, "base", timeout, program)
            self.assertEqual(all_families["status"], "ok", all_families)
            self.assertFalse(all_families["skipped"], all_families["skipped"])
            first = all_families["blocks"]
            self.assertEqual(first.keys(), all_families["heap"].keys())
            # Count each occurrence before merging, to catch overlapping filters.
            names = [name for path in Path(tmp).glob("blocks-base-*.json")
                     for name in json.loads(path.read_text())["blocks"]]
            out = str(Path(tmp) / "all.json")
            cmd = perf_report.NODE + ["--expose-gc", "-r", perf_report.COUNTER, js,
                                      "--eval-bench", program, "--out", out]
            data, error = perf_report.run_json(cmd, out, timeout)
            self.assertIsNone(error)
            self.assertFalse(data["skipped"])
            self.assertCountEqual(names, data["blocks"])
            # Each benchmark pays for its own work, whatever ran before it. Only
            # the ids differ, which moves the small counts by up to 3.5%.
            for name, n in first.items():
                with self.subTest(name=name):
                    self.assertAlmostEqual(n, data["blocks"][name], delta=n * 0.05)
            # A filtered-out eval-bench must not consume ids or change counts.
            for name in ("rich/cold", "rich/tydi"):
                with self.subTest(filtered=name):
                    part, error = perf_report.run_json(cmd + ["--filter", name], out, timeout)
                    self.assertIsNone(error)
                    self.assertEqual(
                        part["blocks"],
                        {k: v for k, v in first.items() if k.startswith(name + "/")},
                    )
            # Isolated type-name/int and type-name/bool start on the same id
            # counter and memo tables, so their single-letter O/completion
            # stages match exactly.
            self.assertEqual(
                first["type-name/int/O/completion"],
                first["type-name/bool/O/completion"],
            )
        for name in ["rich/cold/statics", "rich/tydi/completion"]:
            self.assertGreater(first[name], 100, name)

        # Each editor example must exercise the full pipeline and both actions.
        for label in ("let100", "let500", "labeled-records", "module", "sum-type", "nested-functions"):
            for stage in ("cold/read", "cold/makeTerm", "cold/statics", "cold/syntax",
                          "move/action", "move/statics", "move/syntax",
                          "edit/delete", "edit/insert", "edit/statics", "edit/syntax",
                          "edit/eval", "edit/re-eval"):
                with self.subTest(label=label, stage=stage):
                    self.assertGreater(first[f"{label}/{stage}"], 100)

    @unittest.skipUnless(REQUIRED or WORK_HARNESS.is_file(), "build bench/perf_work.bc.js first")
    def test_static_errors_and_is_value(self):
        with tempfile.TemporaryDirectory() as tmp:
            (Path(tmp) / "ok.hz").write_text("let x = 2 + 3 in x + 41")
            (Path(tmp) / "static.hz").write_text("let x : NoSuchType = 1 in x")
            (Path(tmp) / "no_value.hz").write_text("let x = 2 + 3 in ?")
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
            self.assertIs(results["ok.hz"]["is_value"], True)
            self.assertGreater(results["static.hz"]["static_errors"], 0)
            self.assertEqual(results["no_value.hz"]["status"], "ok")
            self.assertEqual(results["no_value.hz"]["static_errors"], 0)
            self.assertIs(results["no_value.hz"]["is_value"], False)
            subprocess.run(
                ["node", "--stack-size=8192", str(WORK_HARNESS),
                 "--step-limit", "1", "--out", "over.json", "ok.hz"],
                cwd=tmp, check=True, capture_output=True)
            over, = json.loads((Path(tmp) / "over.json").read_text())["programs"]
            self.assertEqual(over["status"], "over-limit")
            self.assertEqual(over["static_errors"], 0)
            self.assertNotIn("is_value", over)


if __name__ == "__main__":
    unittest.main()
