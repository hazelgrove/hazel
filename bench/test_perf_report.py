#!/usr/bin/env python3
"""Tests for bench/perf_report.py's comparisons and rendering. Standard
library only:

  python3 -m unittest discover -s bench -p 'test_*.py'

Run by the performance report's workflow before it measures anything.
"""

import argparse
import contextlib
import io
import json
import os
from pathlib import Path
import re
import subprocess
import sys
import tempfile
import unittest
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import perf_report as pr  # noqa: E402
import test_perf_incr as smoke  # noqa: E402


def work_side(**programs):
    """A work-count side: program name -> step count, or a status string."""
    return {"status": "ok", "programs": {
        name: ({"program": name, "status": "ok", "steps": v} if isinstance(v, int)
               else {"program": name, "status": v, "steps": None})
        for name, v in programs.items()}}


def time_side(samples, skipped=None, rounds=None):
    """A timings side: benchmark -> round medians, and skipped benchmark ->
    (reason, rounds skipped)."""
    n = rounds if rounds is not None else max(
        [len(v) for v in samples.values()] + [0])
    return {"status": "ok", "samples": samples, "rounds": n,
            "skipped": {k: {"reason": r, "rounds": c}
                        for k, (r, c) in (skipped or {}).items()}}


def failed(kind="crash"):
    f = ({"kind": "crash", "exit": 3, "last_line": "let500/edit"} if kind == "crash"
         else {"kind": kind, "timeout": 900, "last_line": ""})
    return {"status": "failed", "failure": f}


def incr_program(name, scratch_ms, incr_ms, incr_steps=100, reused=50,
                 scratch_steps=1000):
    """A measured program, as bench/perf_incr.re writes it."""
    return {"program": name, "status": "ok", "literal": "1 -> 2",
            "statics": 10, "prev_steps": scratch_steps,
            "scratch_steps": scratch_steps, "incr_steps": incr_steps,
            "reused_entries": 3, "reused_nodes": reused,
            "scratch_ms": list(scratch_ms), "incr_ms": list(incr_ms)}


def incr_side(*rounds_of_programs):
    """An incremental side, pooled as incr_sides pools it, from each
    round's programs."""
    side = {"status": "ok", "programs": {}, "rounds": 0}
    for programs in rounds_of_programs:
        pr.add_incr_round(side, programs)
    return side


def editor_side(**calls):
    return {"status": "ok", "calls": calls}


UNBUILT, NOT_RUN = {"status": "unbuilt"}, {"status": "not-run"}


def report(editor=None, work=None, incr=None, time=None, own=True):
    """A report on the given comparisons; the others were made and found
    nothing."""
    quiet_incr = incr_side([incr_program("a.hz", [10.0], [5.0])])
    quiet_time = time_side({"x/statics": [10.0]})
    return {"base_label": "abc1234", "head_label": "def5678",
            "harness": {key: {"key": key, "used": "head", "own": own}
                        for key in pr.NAME},
            "editor": editor or pr.compare_editor(editor_side(m=100), editor_side(m=100)),
            "work": work or pr.compare_work(work_side(a=1), work_side(a=1)),
            "incr": incr or pr.compare_incr(quiet_incr, quiet_incr),
            "time": time or pr.compare_timings(quiet_time, quiet_time, 5, 5)}


def opening(rep):
    return pr.render(rep).splitlines()[2]


SCRIPT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "perf_report.py")

# Stand-ins for the three bundles; CRASH is replaced before writing them.
WORK_STAND_IN = """
    const fs = require('fs');
    const args = process.argv.slice(2);
    const out = args[args.indexOf('--out') + 1];
    if (args[0] === '--editor-calls') {
      if (CRASH) throw new Error('boom');
      fs.writeFileSync(out, JSON.stringify({editor_calls: {m: 100}}));
    } else {
      fs.writeFileSync(out, JSON.stringify({editor_calls_supported: true,
        programs: [{program: 'a.hz', status: 'ok', steps: 5}]}));
    }"""
WRITE_STAND_IN = """
    const args = process.argv.slice(2);
    if (CRASH) throw new Error('boom');
    require('fs').writeFileSync(args[args.indexOf('--out') + 1], '%s');"""
WITH_CRASH = {
    "perf_work": WORK_STAND_IN,
    "perf_incr": WRITE_STAND_IN % json.dumps(
        {"programs": [incr_program("a.hz", [10.0], [5.0])]}),
    "hazel_bench": WRITE_STAND_IN % json.dumps({"results": {"x": 1.0}})}
STAND_INS = {t: js.replace("CRASH", "false") for t, js in WITH_CRASH.items()}


class Verdict(unittest.TestCase):
    """The verdict follows from what each comparison says of itself."""
    COMPARE = {
        "editor": pr.compare_editor, "work": pr.compare_work,
        "incr": pr.compare_incr,
        "time": lambda base, head: pr.compare_timings(base, head, 5, 5)}
    RAN = {"editor": editor_side(m=100), "work": work_side(a=1000),
           "incr": incr_side([incr_program("a.hz", [10.0], [5.0])]),
           "time": time_side({"x/statics": [10.0]})}
    # The base ran, and shares no result with RAN.
    APART = {"editor": editor_side(), "work": work_side(a="unparsed"),
             "incr": incr_side([{"program": "a.hz", "status": "no-literal"}]),
             "time": time_side({"y/statics": [10.0]})}

    def of(self, key, base, head, **kwargs):
        return report(**{key: self.COMPARE[key](base, head)}, **kwargs)

    def test_everything_compared(self):
        rep = report()
        self.assertEqual(pr.verdict(rep), "false")
        self.assertTrue(opening(rep).startswith("No significant change. Advisory"))
        self.assertNotIn("Not compared", pr.render(rep))

    def test_not_compared_is_incomplete_and_says_why(self):
        for key, name in pr.NAME.items():
            ran = self.RAN[key]
            for base, head, own, why in (
                    (failed(), NOT_RUN, True, "crashed (exit code 3) on the base"),
                    (failed("timeout"), ran, True, "timed out after 15 min on the base"),
                    (ran, UNBUILT, True, "did not build"),
                    (UNBUILT, ran, True, "nor the base's own builds"),
                    (UNBUILT, ran, False, "no harness of its own"),
                    (self.APART[key], ran, True, "no result in common")):
                with self.subTest(key=key, why=why):
                    rep = self.of(key, base, head, own=own)
                    self.assertEqual(pr.verdict(rep), f"incomplete: {name}")
                    self.assertTrue(opening(rep).startswith(
                        f"**⚠️ Incomplete. Not compared: {name}.** No significant "
                        "change in the rest."))
                    line, = [l for l in pr.render(rep, full=False).splitlines()
                             if l.startswith("**⚠️ Not compared:**")]
                    self.assertIn(why, line)

    def test_head_failing_where_base_ran_is_significant(self):
        for key in pr.NAME:
            for kind, how in (("crash", "crashed"), ("timeout", "timed out")):
                with self.subTest(key=key, how=how):
                    rep = self.of(key, self.RAN[key], failed(kind))
                    self.assertEqual(pr.verdict(rep), "true")
                    self.assertEqual(pr.summary(rep), [
                        f"the head's {pr.NOUN[key]} {how} where the base's ran"])
                    self.assertEqual(pr.not_compared(rep), [])

    def test_significant_report_names_what_was_not_compared(self):
        rep = report(work=pr.compare_work(work_side(a=1000), failed()),
                     editor=pr.compare_editor(NOT_RUN, NOT_RUN))
        self.assertEqual(pr.verdict(rep), "true")
        self.assertIn("ran.** Not compared: editor work. Advisory", opening(rep))

    def test_nothing_compared(self):
        rep = report(**{key: compare(UNBUILT, UNBUILT)
                        for key, compare in self.COMPARE.items()})
        self.assertEqual(pr.verdict(rep), "unmeasured")
        self.assertTrue(pr.render(rep).startswith("**⚠️ Nothing was measured.**"))
        self.assertNotIn("No significant change", pr.render(rep))


class Failures(unittest.TestCase):
    """The whole script, on stand-in bundles that run and compare: which
    missing ones make it fail."""
    ALL = list(pr.TARGETS)

    def run_script(self, head, base, own, logs=()):
        with tempfile.TemporaryDirectory() as tmp:
            for side, built in (("head", head), ("base", base)):
                os.mkdir(os.path.join(tmp, side))
                for target in built:
                    Path(tmp, side, f"{target}.bc.js").write_text(STAND_INS[target])
            os.mkdir(os.path.join(tmp, "out"))
            for name in logs:
                Path(tmp, "out", f"build-{name}.log").write_text(
                    "".join(f"{name} line {i}\n" for i in range(100)))
            flags = [x for t in own for x in ("--base-own-harness", t)]
            run = subprocess.run(
                [sys.executable, SCRIPT, "--base-bundles", "base",
                 "--head-bundles", "head", "--programs", ".", "--rounds", "1",
                 "--out", "out"] + flags, cwd=tmp, capture_output=True, text=True)
            return (run, Path(tmp, "out/significant").read_text().strip(),
                    Path(tmp, "out/comment.md").read_text())

    def test_everything_built(self):
        run, verdict, comment = self.run_script(self.ALL, self.ALL, self.ALL)
        self.assertEqual((run.returncode, verdict), (0, "false"), run.stderr)
        self.assertIn("No significant change", comment)

    def test_failures(self):
        rest = ["perf_incr", "hazel_bench"]
        for case, head, base, logs, which, why in (
                ("head", rest, self.ALL, ["head-perf_work"],
                 " for editor work, evaluator work",
                 "`bench/perf_work.re` did not build on the head"),
                ("base", self.ALL, rest, ["base-perf_work", "base-own-perf_work"],
                 " for editor work, evaluator work",
                 "`bench/perf_work.re` did not build on the base, neither"),
                ("nothing", [], self.ALL, ["head-" + t for t in self.ALL], "",
                 "`bench/hazel_bench.re` did not build on the head")):
            with self.subTest(case):
                run, verdict, comment = self.run_script(head, base, self.ALL, logs)
                self.assertEqual((run.returncode, verdict), (1, "unmeasured"), run.stderr)
                first = comment.splitlines()[0]
                self.assertIn(f"Nothing was measured{which}.**", first)
                self.assertIn(why, first)
                self.assertNotIn("No significant change", comment)
                self.assertIn(f"::error::Not measured: `bench/", run.stdout)
                for name in logs:
                    for text in (run.stdout, comment):
                        self.assertIn(f"{name} line 99", text)
                        self.assertNotIn(f"{name} line 0\n", text)

    def test_failure_with_a_finding_in_the_rest_is_the_finding(self):
        rep = report(work=pr.compare_work(work_side(a=1000), work_side(a=2000)))
        rep["failures"] = [{"message": "x did not build", "targets": [], "logs": []}]
        self.assertEqual(pr.verdict(rep), "true")
        self.assertTrue(pr.render(rep).startswith("**⚠️ Nothing was measured"))

    def test_base_from_before_the_harness(self):
        for base, expected in ((self.ALL, "false"), ([], "unmeasured"),
                               (["perf_incr"], "incomplete: editor work, "
                                               "evaluator work, timings")):
            with self.subTest(base=base):
                run, verdict, comment = self.run_script(self.ALL, base, [])
                self.assertEqual((run.returncode, verdict), (0, expected), run.stderr)
                self.assertEqual("Nothing was measured." in comment.splitlines()[0],
                                 expected == "unmeasured")

    def test_nothing_compared_without_a_build_failure(self):
        # everything built, and every run of the base crashes
        with mock.patch.dict(STAND_INS, {t: "process.exit(3);" for t in self.ALL}):
            run, verdict, comment = self.run_script(self.ALL, self.ALL, self.ALL)
        self.assertEqual((run.returncode, verdict), (1, "unmeasured"), run.stderr)
        self.assertIn("No comparison could be made", comment.splitlines()[0])

    def test_wrong_result_fails_the_run(self):
        wrong = {"programs": [{"program": "a.hz", "status": "mismatch: final result"}]}
        with mock.patch.dict(STAND_INS, {
                "perf_incr": WRITE_STAND_IN.replace("CRASH", "false") % json.dumps(wrong)}):
            run, verdict, comment = self.run_script(self.ALL, self.ALL, self.ALL)
        self.assertEqual((run.returncode, verdict), (1, "true"), run.stderr)
        self.assertIn("::error::Wrong result with the evaluator's cache after an edit: a.hz",
                      run.stdout)
        self.assertIn("❌ wrong results in 1 program", comment.splitlines()[2])

    def test_nothing_compared_has_no_rest(self):
        # every head harness crashes where the base's runs
        with tempfile.TemporaryDirectory() as tmp:
            for side in ("base", "head"):
                os.mkdir(os.path.join(tmp, side))
                for target in self.ALL:
                    Path(tmp, side, f"{target}.bc.js").write_text(
                        "process.exit(3);" if side == "head" else STAND_INS[target])
            subprocess.run([sys.executable, SCRIPT, "--base-bundles", "base",
                            "--head-bundles", "head", "--programs", ".",
                            "--rounds", "1", "--out", "out"],
                           cwd=tmp, capture_output=True)
            first = Path(tmp, "out/comment.md").read_text().splitlines()[0]
        self.assertIn("Significant change: the head's", first)
        self.assertNotIn("in the rest", first)


class EditorFailure(unittest.TestCase):
    OK = editor_side(**{"let100/move": 100})
    SUPPORTED = dict(work_side(a=1), editor_supported=True)

    def sides(self, outcomes, head=SUPPORTED, base=SUPPORTED):
        ran = []

        def measure(side):
            ran.append(side)
            return outcomes[side]

        return pr.editor_sides(base, head, measure), ran

    def test_head_not_run_when_base_failed(self):
        (_, head), ran = self.sides({"base": failed()})
        self.assertEqual((ran, head["status"]), (["base"], "not-run"))

    def test_nothing_to_compare(self):
        for why, kwargs in (
                ("the base's harness has no call counters", {"base": work_side(a=1)}),
                ("only once the work counter has run", {"head": failed()}),
                ("only once the work counter has run", {"base": failed(), "head": NOT_RUN}),
                ("the head's `bench/perf_work.re` did not build", {"head": UNBUILT})):
            with self.subTest(why=why):
                sides, ran = self.sides({}, **kwargs)
                self.assertEqual(ran, [])
                rep = report(editor=pr.compare_editor(*sides))
                self.assertEqual(pr.verdict(rep), "incomplete: editor work")
                self.assertIn(why, pr.render(rep))

    def test_head_without_counters_is_flagged(self):
        sides, ran = self.sides({"base": self.OK}, head=work_side(a=1))
        self.assertEqual(ran, ["base"])
        self.assertTrue(pr.compare_editor(*sides)["significant"])

    def test_failure_keeps_evaluator_results(self):
        work = pr.compare_work(work_side(a=1000), work_side(a=2000))
        for sides in ((failed(), NOT_RUN), (self.OK, failed())):
            text = pr.render(report(editor=pr.compare_editor(*sides), work=work))
            self.assertIn("editor profiling crashed", text)
            self.assertIn("evaluator work (1 program)", text)
            self.assertIn("| **Total** | 1,000 | 2,000 |", text)

    def test_end_to_end(self):
        """The whole script, with stand-in harnesses, of which one crashes or
        is missing on one side."""
        for broken, how, side, expected in (
                (None, None, None, "false"),
                ("perf_work", "crash", "base", "incomplete: editor work"),
                ("perf_work", "crash", "head", "true"),
                ("perf_work", "missing", "head", "unmeasured"),
                ("perf_incr", "crash", "base", "incomplete: incremental re-evaluation"),
                ("perf_incr", "crash", "head", "true"),
                ("hazel_bench", "missing", "base", "incomplete: timings")):
            with self.subTest(broken=broken, how=how, side=side), \
                    tempfile.TemporaryDirectory() as tmp:
                for s in ("base", "head"):
                    os.mkdir(os.path.join(tmp, s))
                    for name in STAND_INS:
                        hit = (name, s) == (broken, side)
                        if not (hit and how == "missing"):
                            Path(tmp, s, f"{name}.bc.js").write_text(
                                WITH_CRASH[name].replace("CRASH", "true" if hit else "false"))
                subprocess.run([sys.executable, SCRIPT, "--base-bundles", "base",
                                "--head-bundles", "head", "--programs", ".",
                                "--rounds", "1", "--out", "out"],
                               cwd=tmp, capture_output=True)
                self.assertEqual(Path(tmp, "out/significant").read_text(), expected + "\n")
                work = json.loads(Path(tmp, "out/report.json").read_text())["work"]
                if (broken, how) != ("perf_work", "missing"):
                    self.assertEqual((work["total_base"], work["total_head"]), (5, 5))


class CompareWork(unittest.TestCase):
    def test_editor_work_independent_of_timing(self):
        timings = pr.compare_timings(time_side({"move": [1, 3]}),
                                     time_side({"move": [2, 4]}), 2, 1)
        for name in ("let100/move", "let500/move", "let100/edit", "let500/edit"):
            def compare(head):
                return pr.compare_editor(editor_side(**{name: 10000}), editor_side(**head))

            result = report(editor=compare({name: 15000}), time=timings)
            self.assertEqual(pr.summary(result), ["editor work"])
            self.assertIn(name, pr.render(result, full=False))
            self.assertTrue(compare({})["significant"])
            self.assertFalse(compare({name: 10001})["significant"])

    def test_memo_hit_ast_walk(self):
        # Release builds with and without FloatLitBits.of_key on every hit.
        editor = pr.compare_editor(
            editor_side(**{"let100/move": 20782, "let500/move": 97317}),
            editor_side(**{"let100/move": 26966, "let500/move": 106706}))
        self.assertEqual([r["significant"] for r in editor["passes"]], [True, True])

    def test_editor_threshold_matches_display(self):
        for head, shown, flagged in ((10494, "+4.9%", False), (10499, "+5.0%", True),
                                     (10500, "+5.0%", True), (9501, "-5.0%", True)):
            row, = pr.compare_editor(editor_side(m=10000), editor_side(m=head))["passes"]
            self.assertEqual((pr.fmt_pct(row["pct"]), row["significant"]), (shown, flagged))

    def test_identical_counts(self):
        w = pr.compare_work(work_side(a=1000, b=5), work_side(a=1000, b=5))
        self.assertFalse(w["significant"])
        self.assertFalse(any(r["changed"] for r in w["programs"]))
        self.assertEqual(w["compared"], 2)

    def test_both_thresholds_needed(self):
        # 1% and 20 steps: significant
        w = pr.compare_work(work_side(a=2000), work_side(a=2020))
        self.assertTrue(w["significant"])
        # 1% but under 20 steps
        w = pr.compare_work(work_side(a=1000), work_side(a=1010))
        self.assertFalse(w["significant"])
        self.assertTrue(w["programs"][0]["changed"])
        # 20 steps but under 1%
        w = pr.compare_work(work_side(a=100000), work_side(a=100500))
        self.assertFalse(w["significant"])

    def test_finishing_on_base_only_is_significant(self):
        w = pr.compare_work(work_side(a=1000), work_side(a="over-limit"))
        self.assertTrue(w["significant"])

    def test_finishing_on_head_only_is_not(self):
        w = pr.compare_work(work_side(a="unparsed"), work_side(a=1000))
        self.assertFalse(w["significant"])
        self.assertTrue(w["programs"][0]["changed"])


class BaseReadsAnotherProgram(unittest.TestCase):
    """A base with more static errors than the head on the same program."""

    def side(self, steps, errors):
        side = work_side(a=steps)
        side["programs"]["a"]["static_errors"] = errors
        return side

    def test_work_is_not_compared(self):
        w = pr.compare_work(self.side(1640, 1), self.side(3251, 0))
        self.assertFalse(w["significant"])
        self.assertEqual(w["compared"], 0)
        self.assertEqual(w["programs"][0]["base_status"], "static-errors")

    def test_work_is_compared_otherwise(self):
        for base, head in ((1, 1), (0, 1)):
            w = pr.compare_work(self.side(1640, base), self.side(3251, head))
            self.assertTrue(w["significant"], (base, head))

    def test_incremental_is_not_compared(self):
        old, new = (incr_program("a.hz", [10.0], [5.0], incr_steps=steps)
                    for steps in (100, 900))
        old["static_errors"], new["static_errors"] = 1, 0
        i = pr.compare_incr(incr_side([old]), incr_side([new]))
        self.assertFalse(i["significant"])
        self.assertIsNone(i["programs"][0]["base"])
        self.assertEqual(i["programs"][0]["base_status"], "static-errors")

    def test_head_crash_or_mismatch_is_not_hidden(self):
        base_work = self.side(1640, 1)
        head_work = self.side("error: Failure", 0)
        w = pr.compare_work(base_work, head_work)
        self.assertTrue(w["significant"])
        self.assertEqual(w["programs"][0]["base_status"], "ok")

        old = dict(incr_program("a.hz", [10.0], [5.0]), static_errors=1)
        for status in ("mismatch: final result", "error: Failure"):
            with self.subTest(status=status):
                bad = {"program": "a.hz", "status": status, "static_errors": 0}
                i = pr.compare_incr(incr_side([old]), incr_side([bad]))
                self.assertTrue(i["significant"])
                self.assertEqual(i["skipped"], {})
                self.assertEqual(i["programs"][0]["head_status"], status)
        # Multi-round mismatch on head must not be hidden either.
        ok_new = dict(incr_program("a.hz", [10.0], [5.0]), static_errors=0)
        bad_r2 = {"program": "a.hz", "status": "mismatch: test results",
                  "static_errors": 0}
        i = pr.compare_incr(incr_side([old], [old]), incr_side([ok_new], [bad_r2]))
        self.assertTrue(i["significant"])
        self.assertEqual(i["skipped"], {})
        # Ordinary skipped head statuses (e.g. indet) stay masked.
        indet = {"program": "a.hz", "status": "indet", "static_errors": 0}
        i = pr.compare_incr(incr_side([old]), incr_side([indet]))
        self.assertFalse(i["significant"])
        self.assertIn("base static-errors, head indet", i["skipped"])

    def test_head_broken_matches_harness_and_round_statuses(self):
        bench = Path(__file__).resolve().parent
        for filename, header, broken, ordinary in (
            ("perf_work.re", r"let \(status, steps\) =",
             {"error: "}, {"ok", "over-limit", "unparsed"}),
            ("perf_incr.re", r"let status = outcome =>",
             {"mismatch: ", "error: "},
             {"ok", "no-literal", "zero-steps", "over-limit", "unparsed",
              "indet", "failed-test"}),
        ):
            text = (bench / filename).read_text()
            match = re.search(header + r"\s*switch\s*\(outcome\)\s*\{(.*?)\n\s*\};", text, re.S)
            self.assertIsNotNone(match, filename)
            body = match.group(1)
            statuses = re.findall(r"=>\s*\(?\s*\"([^\"]+)\"", body)
            self.assertEqual(len(statuses), body.count("=>"), filename)
            self.assertEqual(set(statuses), broken | ordinary, filename)
            for status in statuses:
                with self.subTest(file=filename, status=status):
                    sample = status + "x" if status in broken else status
                    self.assertEqual(pr.head_broken({"status": sample}),
                                     status in broken)

        good = incr_program("a.hz", [10.0], [5.0])
        for p, kept in (
            (dict(good, scratch_ms=[]), {}),
            (dict(good, incr_steps="bad"), {}),
            (dict(good, literal="2 -> 3"), good),
            (dict(good, incr_steps=good["incr_steps"] + 1), good),
        ):
            status = pr.incr_round_status(p, kept)
            with self.subTest(round_status=status):
                self.assertTrue(pr.head_broken({"status": status}))


class WorkSides(unittest.TestCase):
    def test_head_not_run_when_base_failed(self):
        ran = []

        def measure(side):
            ran.append(side)
            return failed() if side == "base" else work_side(a=1)

        base, head = pr.work_sides({"base": "b.js", "head": "h.js"}, measure)
        self.assertEqual(ran, ["base"])
        self.assertEqual(head["status"], "not-run")

    def test_both_run_when_base_ran(self):
        ran = []

        def measure(side):
            ran.append(side)
            return work_side(a=1)

        pr.work_sides({"base": "b.js", "head": "h.js"}, measure)
        self.assertEqual(ran, ["base", "head"])

    def test_neither_run_without_both_bundles(self):
        base, head = pr.work_sides({"base": None, "head": "h.js"},
                                   lambda side: self.fail("ran " + side))
        self.assertEqual((base["status"], head["status"]), ("unbuilt", "ok"))


class CompareTimings(unittest.TestCase):
    SLOWER = ({"x/statics": [10.0] * 5}, {"x/statics": [12.0] * 5})

    def test_significant_change(self):
        t = pr.compare_timings(time_side(self.SLOWER[0]), time_side(self.SLOWER[1]),
                               5, 5)
        self.assertTrue(t["significant"])

    def test_counted_pass_uses_calls_even_when_time_ranges_are_apart(self):
        name = "let100/cold/statics"
        base, head = time_side({name: [20] * 5}), time_side({name: [30] * 5})
        self.assertTrue(pr.compare_timings(base, head, 5, 1)["significant"])
        timing = pr.compare_timings(base, head, 5, 1, counted={name})
        self.assertFalse(timing["significant"])
        self.assertEqual(timing["benchmarks"][0]["pct"], 50)

    def test_few_rounds_never_flag(self):
        base, head = {"x/statics": [10.0] * 2}, {"x/statics": [12.0] * 2}
        t = pr.compare_timings(time_side(base), time_side(head), 2, 5)
        self.assertFalse(t["flaggable"])
        self.assertFalse(t["significant"])
        self.assertIn("no timing is flagged", pr.render(report(time=t)))

    def test_overlapping_ranges_not_flagged(self):
        base = {"x/statics": [10.0, 10.0, 10.0, 10.0, 13.0]}
        head = {"x/statics": [12.0, 12.0, 12.0, 12.0, 12.0]}
        t = pr.compare_timings(time_side(base), time_side(head), 5, 5)
        self.assertFalse(t["significant"])

    def test_under_min_ms_not_flagged(self):
        base, head = {"x/statics": [2.0] * 5}, {"x/statics": [2.5] * 5}
        t = pr.compare_timings(time_side(base), time_side(head), 5, 5)
        self.assertFalse(t["significant"])

    def test_total_never_flagged(self):
        base, head = {"x/total": [10.0] * 5}, {"x/total": [20.0] * 5}
        t = pr.compare_timings(time_side(base), time_side(head), 5, 5)
        self.assertFalse(t["significant"])

    def test_skipped_on_head_only(self):
        base = {"eval-bench/plain": [10.0] * 5, "eval-bench/incr": [5.0] * 5}
        t = pr.compare_timings(
            time_side(base),
            time_side({}, {"eval-bench": ("Failure", 5)}, rounds=5), 5, 5)
        self.assertTrue(t["significant"])
        # one row for the skipped benchmark, not one per result
        self.assertEqual(len(t["benchmarks"]), 1)
        self.assertEqual(t["benchmarks"][0]["results"], 2)

    def test_skipped_in_some_head_rounds(self):
        # Ran in 1 of 5 head rounds: compared on that round, and the four
        # skips are flagged and shown, not dropped.
        base = {"x/statics": [10.0] * 5}
        t = pr.compare_timings(
            time_side(base),
            time_side({"x/statics": [10.0]}, {"x": ("Failure", 4)}, rounds=5),
            5, 5)
        row = t["benchmarks"][0]
        self.assertEqual(row["head_skipped_rounds"], 4)
        self.assertTrue(row["significant"])
        text = pr.render(report(time=t))
        self.assertIn("skipped in 4 of 5 rounds", text)

    def test_skipped_in_some_base_rounds_only(self):
        t = pr.compare_timings(
            time_side({"x/statics": [10.0]}, {"x": ("Failure", 4)}, rounds=5),
            time_side({"x/statics": [10.0] * 5}), 5, 5)
        self.assertFalse(t["significant"])
        self.assertEqual(t["benchmarks"][0]["base_skipped_rounds"], 4)

    def test_skipped_on_both_sides(self):
        t = pr.compare_timings(
            time_side({}, {"eval-bench": ("A", 5)}, rounds=5),
            time_side({}, {"eval-bench": ("B", 5)}, rounds=5), 5, 5)
        self.assertEqual(t["skipped_both"],
                         [{"benchmark": "eval-bench", "base": "A", "head": "B"}])
        self.assertFalse(t["significant"])


class CompareIncr(unittest.TestCase):
    def test_same_counts_not_significant(self):
        base = incr_side([incr_program("a.hz", [10.0], [5.0])])
        head = incr_side([incr_program("a.hz", [10.0], [20.0])])
        i = pr.compare_incr(base, head)
        # a time alone, with fewer than TIME_MIN_ROUNDS rounds, is not
        self.assertFalse(i["significant"])
        row = i["programs"][0]
        self.assertTrue(row["newly_slower"])
        self.assertFalse(row["counts_changed"])

    def test_incremental_steps_up_significant(self):
        base = incr_side([incr_program("a.hz", [10.0], [5.0], incr_steps=100)])
        head = incr_side([incr_program("a.hz", [10.0], [5.0], incr_steps=900)])
        i = pr.compare_incr(base, head)
        self.assertTrue(i["significant"])
        rep = report(incr=i)
        self.assertEqual(pr.summary(rep),
                         ["incremental re-evaluation (1 program)"])

    def test_reuse_change_shown_not_flagged(self):
        base = incr_side([incr_program("a.hz", [10.0], [5.0], reused=50)])
        head = incr_side([incr_program("a.hz", [10.0], [5.0], reused=40)])
        i = pr.compare_incr(base, head)
        self.assertTrue(i["programs"][0]["counts_changed"])
        self.assertEqual(i["programs"][0]["reused_delta"], -10)
        self.assertFalse(i["significant"])

    def test_aggregates(self):
        progs = [incr_program("a.hz", [10.0], [5.0]),     # 0.5x
                 incr_program("b.hz", [10.0], [10.5]),    # 1.05x: not slower
                 incr_program("c.hz", [10.0], [30.0])]    # 3x: slower
        i = pr.compare_incr(incr_side(progs), incr_side(progs))
        agg = i["aggregate"]["head"]
        self.assertEqual(agg["programs"], 3)
        self.assertEqual(agg["slower"], 1)
        self.assertAlmostEqual(agg["ratio"], 1.05)
        self.assertAlmostEqual(agg["total_ratio"], 45.5 / 30)

    def test_samples_pooled_over_rounds(self):
        side = incr_side([incr_program("a.hz", [10.0], [5.0])],
                         [incr_program("a.hz", [12.0, 14.0], [7.0, 9.0])])
        self.assertEqual(side["programs"]["a.hz"]["incr_ms"], [5.0, 7.0, 9.0])
        stats = pr.incr_stats(side["programs"]["a.hz"])
        self.assertEqual((stats["scratch_ms"], stats["incr_ms"]), (12.0, 7.0))

    def test_failure_in_any_round_disqualifies_program(self):
        good = incr_program("a.hz", [10.0], [5.0])
        failed = {"program": "a.hz", "status": "mismatch: test results"}
        base = incr_side([good], [good], [good])
        for rounds in ([good, failed, good], [failed, good, good], [good, good, failed]):
            with self.subTest(rounds=rounds):
                head = incr_side(*[[p] for p in rounds])
                i = pr.compare_incr(base, head)
                self.assertEqual(i["round_statuses"]["head"]["a.hz"],
                                 [p["status"] for p in rounds])
                self.assertIsNone(i["programs"][0]["head"])
                self.assertTrue(i["significant"])
                self.assertEqual(i["round_medians"], {"base": [], "head": []})
                lines = []
                pr.render_incr(i, lines, False, {"key": "incr", "used": "head"})
                self.assertIn("mismatch: test results", "\n".join(lines))

    def stale(self, name="a.hz", **details):
        return dict({"program": name, "status": "mismatch: test results",
                     "literal": "1 -> 2",
                     "difference": "test 8, run 1 is Fail from scratch, "
                                   "Pass with the cache: `x`"}, **details)

    def test_wrong_result_on_the_head_leads_the_report(self):
        good = incr_program("a.hz", [10.0], [5.0])
        # The base's having it too does not make it quiet.
        for base, too in ((good, False), (self.stale(), True)):
            with self.subTest(base=base["status"]):
                other = incr_program("b.hz", [10.0], [5.0])
                i = pr.compare_incr(incr_side([base, other]),
                                    incr_side([self.stale(), other]))
                self.assertTrue(i["significant"])
                rep = report(incr=i)
                self.assertEqual(pr.verdict(rep), "true")
                # Once, though it is also missing from the head's measurements
                self.assertEqual(pr.summary(rep), [
                    "incremental re-evaluation (❌ wrong results in 1 program)"])
                text = pr.render(rep, full=False)
                self.assertIn("**❌ Wrong results on the head: after an edit, 1 program ", text)
                self.assertIn("- `a.hz`, after the edit `1 -> 2`, in the test results: "
                              "`` test 8, run 1 is Fail from scratch", text)
                self.assertEqual("(on the base too)" in text, too)

    def test_wrong_result_beside_another_change(self):
        a, b = (incr_program(f"{n}.hz", [10.0], [5.0], incr_steps=100) for n in "ab")
        i = pr.compare_incr(incr_side([a, b]),
                            incr_side([self.stale(), dict(b, incr_steps=900)]))
        self.assertEqual(pr.summary(report(incr=i)), [
            "incremental re-evaluation (❌ wrong results in 1 program, 1 other program)"])

    def test_wrong_result_outlives_a_later_round_that_stops(self):
        good = incr_program("a.hz", [10.0], [5.0])
        crash = {"status": "failed",
                 "failure": {"kind": "timeout", "timeout": 60, "last_line": "a.hz: "}}
        for stopped in ("base", "head"):
            with self.subTest(stopped=stopped):
                sides = {"base": incr_side([good]), "head": incr_side([self.stale()])}
                sides[stopped].update(crash)
                i = pr.compare_incr(sides["base"], sides["head"])
                self.assertFalse(i["available"])
                rep = report(incr=i)
                self.assertEqual(pr.verdict(rep), "true")
                found = pr.summary(rep)
                self.assertEqual(
                    found[0], "incremental re-evaluation (❌ wrong results in 1 program)")
                text = pr.render(rep, full=False)
                self.assertIn("- `a.hz`, after the edit `1 -> 2`, in the test results", text)
                # The failure stays visible beside it.
                self.assertIn("timed out", text)
                if stopped == "head":
                    self.assertIn("timed out where the base's ran", found[1])
                else:
                    self.assertEqual(pr.not_compared(rep), ["incremental re-evaluation"])

    def test_wrong_result_only_on_the_base(self):
        good = incr_program("a.hz", [10.0], [5.0])
        i = pr.compare_incr(incr_side([self.stale()]), incr_side([good]))
        self.assertFalse(i["significant"])
        text = pr.render(report(incr=i))
        self.assertNotIn("❌", text)
        self.assertIn("on the base, and not on the head: `a.hz`.", text)

    def test_wrong_result_from_a_harness_without_details(self):
        p = {"program": "a.hz", "status": "mismatch: final result"}
        i = pr.compare_incr(incr_side([p]), incr_side([p]))
        self.assertIn("- `a.hz`, in the final result (on the base too)",
                      pr.render(report(incr=i)))

    def test_inconsistent_counts_or_edit_never_pooled(self):
        p = incr_program("a.hz", [10.0], [5.0])
        base = incr_side([p], [p])
        for key in ("statics", "prev_steps", "scratch_steps", "incr_steps",
                    "reused_entries", "reused_nodes", "literal"):
            with self.subTest(key=key):
                change = "2 -> 3" if key == "literal" else p[key] + 1
                head = incr_side([p], [dict(p, **{key: change})])
                i = pr.compare_incr(base, head)
                row = i["programs"][0]
                self.assertTrue(row["significant"])
                self.assertIsNone(row["head"])
                self.assertIn("mismatch", row["head_status"])
                self.assertIn("round 2", row["head_status"])
                if key != "literal":
                    self.assertIn(key, row["head_status"])
                self.assertEqual(i["aggregate"]["head"]["programs"], 0)

    def test_absences_and_distinct_skip_reasons_on_both_sides(self):
        p = incr_program("a.hz", [10.0], [5.0])
        i = pr.compare_incr(incr_side([p], []), incr_side([], [p]))
        self.assertEqual(i["round_statuses"]["base"]["a.hz"], ["ok", "absent"])
        self.assertEqual(i["round_statuses"]["head"]["a.hz"], ["absent", "ok"])
        reason, = i["skipped"]
        self.assertIn("base round 1 ok, round 2 absent", reason)
        self.assertIn("head round 1 absent, round 2 ok", reason)

    def test_headline_uses_same_programs_in_every_round_on_both_sides(self):
        common = incr_program("both.hz", [10.0], [5.0])
        base_only = incr_program("base.hz", [10.0], [0.1])
        head_only = incr_program("head.hz", [10.0], [100.0])
        base = incr_side(*[[common, base_only]] * 5)
        head = incr_side(*[[common, head_only]] * 5)
        i = pr.compare_incr(base, head)
        self.assertEqual(i["round_statuses"]["head"]["base.hz"], ["absent"] * 5)
        self.assertEqual(i["round_medians"], {"base": [0.5] * 5, "head": [0.5] * 5})
        self.assertEqual(i["ratio_pct"], 0)
        self.assertFalse(i["ratio_significant"])

    def test_zero_scratch_time_removes_ratio_from_both_sides(self):
        common = incr_program("both.hz", [10.0], [5.0])
        other = incr_program("other.hz", [10.0], [100.0])
        base = incr_side([common, other], [common, other])
        head = incr_side([common, other], [common, dict(other, scratch_ms=[0.0])])
        i = pr.compare_incr(base, head)
        self.assertEqual(i["ratio_programs"], 1)
        self.assertEqual(i["round_medians"], {"base": [0.5, 0.5], "head": [0.5, 0.5]})

    def test_empty_or_unpaired_samples(self):
        p = incr_program("a.hz", [10.0], [5.0])
        for bad in (incr_program("a.hz", [], []), dict(p, incr_ms=[])):
            i = pr.compare_incr(incr_side([p]), incr_side([bad]))
            self.assertEqual(i["programs"][0]["head_status"], "invalid timing samples")

    def test_positive_repetitions(self):
        self.assertEqual(pr.positive_int("1"), 1)
        for text in ("0", "-1"):
            with self.assertRaises(argparse.ArgumentTypeError):
                pr.positive_int(text)

    def test_aggregate_ratio_flagged_with_enough_rounds(self):
        rounds = 5
        base = incr_side(*[[incr_program("a.hz", [10.0], [5.0])]] * rounds)
        head = incr_side(*[[incr_program("a.hz", [10.0], [8.0])]] * rounds)
        i = pr.compare_incr(base, head)
        self.assertTrue(i["ratio_significant"])
        self.assertTrue(i["significant"])
        few = pr.compare_incr(incr_side([incr_program("a.hz", [10.0], [5.0])]),
                              incr_side([incr_program("a.hz", [10.0], [8.0])]))
        self.assertFalse(few["ratio_significant"])

    def test_measured_on_base_only(self):
        base = incr_side([incr_program("a.hz", [10.0], [5.0])])
        head = incr_side([{"program": "a.hz", "status": "error: Failure"}])
        i = pr.compare_incr(base, head)
        self.assertTrue(i["significant"])

    def test_unmeasured_head_shows_no_head_work(self):
        base = incr_side([incr_program("a.hz", [10.0], [5.0])])
        head = incr_side([{"program": "a.hz", "status": "error: Failure"}])
        lines = []
        pr.render_incr(pr.compare_incr(base, head), lines, True,
                       {"key": "incr", "used": "head"})
        self.assertIn("| `a.hz` | `1 -> 2` | 5.00 / 10.0 | 0.50× "
                      "| error: Failure | error: Failure | – | – |", lines)

    def test_skipped_on_both(self):
        side = incr_side([incr_program("a.hz", [10.0], [5.0]),
                          {"program": "b.hz", "status": "no-literal"}])
        i = pr.compare_incr(side, side)
        self.assertEqual(i["skipped"], {"no-literal": ["b.hz"]})
        self.assertEqual(len(i["programs"]), 1)

    def test_render(self):
        base = incr_side([incr_program("a.hz", [10.0], [5.0]),
                          incr_program("b.hz", [10.0], [30.0], incr_steps=100)])
        head = incr_side([incr_program("a.hz", [10.0], [15.0]),
                          incr_program("b.hz", [10.0], [30.0], incr_steps=200)])
        rep = report(incr=pr.compare_incr(base, head))
        full, comment = pr.render(rep), pr.render(rep, full=False)
        self.assertIn("### Incremental re-evaluation", full)
        self.assertIn("| Programs where incremental is slower | 1 | 2 | +1 | |",
                      full)
        self.assertIn("| `b.hz` | 100; 50 | 200; 50 | +100 | +100.0% | +0 | ⚠️ |",
                      full)
        # crossing the line is in the job summary only
        self.assertIn("crossed the line", full)
        self.assertNotIn("crossed the line", comment)
        self.assertIn("<summary>All programs</summary>", full)

    def test_generated_edits_described_only_when_present(self):
        def text(*names):
            side = incr_side([incr_program(n, [10.0], [5.0]) for n in names])
            lines = []
            pr.render_incr(pr.compare_incr(side, side), lines, False,
                           {"key": "incr", "used": "head"})
            return "\n".join(lines)

        self.assertNotIn("generated", text("a.hz"))
        self.assertIn("generated early edit,", text("a.hz", "generated/early-literal"))
        self.assertIn("generated early and structural edits",
                      text("generated/early-literal", "generated/structural"))


class EditorSmokeCheck(unittest.TestCase):
    def test_profiler_failure_does_not_fail_the_report_job(self):
        harnesses = {
            "crashed": "process.exit(3);",
            "timed out": "setInterval(() => {}, 1000);",
            "exit code 0": "",  # no output file
        }
        for how, source in harnesses.items():
            with self.subTest(how=how), tempfile.TemporaryDirectory() as tmp:
                js = Path(tmp) / "perf_work.bc.js"
                js.write_text(source)
                case = smoke.PerfWorkEditor("test_editor_counts")
                out = io.StringIO()
                with mock.patch.object(smoke, "WORK_HARNESS", js), \
                        mock.patch.object(pr, "EDITOR_TIMEOUT_S", 2), \
                        contextlib.redirect_stdout(out), \
                        contextlib.redirect_stderr(io.StringIO()):
                    # in CI: reported, and skipped
                    with mock.patch.object(smoke, "REQUIRED", str(js)), \
                            self.assertRaises(unittest.SkipTest):
                        case.calls()
                    self.assertIn("::warning::editor profiling", out.getvalue())
                    self.assertIn(how, out.getvalue())
                    # run by hand: still a failure
                    with mock.patch.object(smoke, "REQUIRED", None), \
                            self.assertRaises(AssertionError):
                        case.calls()


class Rendering(unittest.TestCase):
    def test_every_section_says_the_base_used_its_own_harness(self):
        for key in pr.NAME:
            with self.subTest(key=key):
                rep = report()
                self.assertNotIn("measured with its own", pr.render(rep))
                rep["harness"][key]["used"] = "base"
                self.assertIn("The base was measured with its own "
                              f"`{pr.HARNESS_FILE[key]}`", pr.render(rep))

    def test_code_span(self):
        self.assertEqual(pr.code("a.hz"), "`a.hz`")
        self.assertEqual(pr.code("a`b"), "``a`b``")
        self.assertEqual(pr.code("`a"), "`` `a ``")
        self.assertEqual(pr.code("a|b"), "`a\\|b`")
        self.assertEqual(pr.code("a\\b <c>"), "`a\\b <c>`")

    def test_md(self):
        self.assertEqual(pr.md("a|b\n<!-- x -->"), "a\\|b &lt;!-- x --&gt;")

    def test_program_names_in_code_spans(self):
        w = pr.compare_work(work_side(**{"we`ird.hz": 1000}),
                            work_side(**{"we`ird.hz": 2000}))
        text = pr.render(report(work=w))
        self.assertIn("| ``we`ird.hz`` |", text)
        self.assertNotIn("\\`", text)

    def test_unknown_failure_kind(self):
        with self.assertRaises(ValueError):
            pr.fmt_failure({"kind": "oom"})


if __name__ == "__main__":
    unittest.main()
