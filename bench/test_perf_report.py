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
            "scratch_ms": list(scratch_ms), "incr_ms": list(incr_ms),
            "pass_ms": [x / 4 for x in incr_ms]}


def incr_side(*rounds_of_programs):
    """An incremental side, pooled as incr_sides pools it, from each
    round's programs."""
    side = {"status": "ok", "programs": {}, "rounds": 0}
    for programs in rounds_of_programs:
        pr.add_incr_round(side, programs)
    return side


NO_INCR = {"available": False, "significant": False,
           "base": {"status": "unbuilt"}, "head": {"status": "unbuilt"}}


def report(work, timings, incr=NO_INCR):
    harness = {"used": "head", "own": True}
    return {"base_label": "abc1234", "head_label": "def5678",
            "harness": {"work": dict(harness, key="work"),
                        "incr": dict(harness, key="incr"),
                        "time": dict(harness, key="time")},
            "work": work, "timings": timings, "incr": incr,
            "significant": (work["significant"] or timings["significant"]
                            or incr["significant"])}


def editor_side(calls, **programs):
    """A work-count side with editor call counts."""
    return dict(work_side(**programs), editor={"status": "ok", "calls": calls})


class EditorFailure(unittest.TestCase):
    OK = {"status": "ok", "calls": {"let100/move": 100}}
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
        for kwargs in ({"base": work_side(a=1)}, {"head": failed()}):
            self.assertEqual(self.sides({}, **kwargs), ((None, None), []))

    def test_head_without_counters_is_flagged(self):
        sides, ran = self.sides({"base": self.OK}, head=work_side(a=1))
        self.assertEqual(ran, ["base"])
        self.assertTrue(pr.compare_editor(*sides)["editor_calls"][0]["significant"])

    def test_failure_keeps_evaluator_results(self):
        timings = pr.compare_timings(time_side({}), time_side({}), 5, 5)
        for side, significant in (("base", False), ("head", True)):
            base = dict(work_side(a=1000), editor=self.OK)
            head = dict(work_side(a=2000), editor=self.OK)
            (base if side == "base" else head)["editor"] = failed()
            work = pr.compare_work(base, head)
            self.assertEqual(work["editor_failed"], side)
            self.assertTrue(work["available"])
            self.assertEqual(work["total_head"], 2000)
            text = pr.render(report(work, timings))
            self.assertIn("editor profiling", text)
            self.assertIn("evaluator work (1 program)", text)
            quiet = pr.compare_work(base, dict(head, programs=base["programs"]))
            self.assertEqual(quiet["significant"], significant)
            text = pr.render(report(quiet, timings))
            self.assertNotIn("No significant change. Advisory", text)

    def test_end_to_end(self):
        """The whole script, with a stand-in harness whose editor mode
        crashes on one side."""
        harness = """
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
        script = os.path.join(os.path.dirname(os.path.abspath(__file__)), "perf_report.py")
        for crashing, verdict in (("base", "incomplete"), ("head", "true"), (None, "false")):
            with self.subTest(crashing=crashing), tempfile.TemporaryDirectory() as tmp:
                for side in ("base", "head"):
                    os.mkdir(os.path.join(tmp, side))
                    Path(tmp, side, "perf_work.bc.js").write_text(
                        harness.replace("CRASH", "true" if side == crashing else "false"))
                subprocess.run([sys.executable, script, "--base-bundles", "base",
                                "--head-bundles", "head", "--programs", ".",
                                "--out", "out"], cwd=tmp, check=True, capture_output=True)
                self.assertEqual(Path(tmp, "out/significant").read_text().strip(), verdict)
                work = json.loads(Path(tmp, "out/report.json").read_text())["work"]
                self.assertEqual((work["total_base"], work["total_head"]), (5, 5))
                self.assertEqual(work["editor_failed"], crashing)


class CompareWork(unittest.TestCase):
    def test_editor_work_independent_of_timing(self):
        timings = pr.compare_timings(time_side({"move": [1, 3]}),
                                     time_side({"move": [2, 4]}), 2, 1)
        for name in ("let100/move", "let500/move", "let100/edit", "let500/edit"):
            base = editor_side({name: 10000}, a=42)
            head = editor_side({name: 15000}, a=42)
            result = report(pr.compare_work(base, head), timings)
            self.assertTrue(result["significant"])
            comment = pr.render(result, full=False)
            self.assertIn(name, comment)
            self.assertIn("editor work", comment)
            self.assertNotIn("0 programs)", comment)
            self.assertEqual(result["work"]["total_head"], 42)
            self.assertFalse(pr.compare_work(work_side(a=42), head)["significant"])
            self.assertTrue(pr.compare_work(base, editor_side({}, a=42))["significant"])
            head["editor"]["calls"][name] = 10001
            self.assertFalse(pr.compare_work(base, head)["significant"])

    def test_memo_hit_ast_walk(self):
        # Release builds with and without FloatLitBits.of_key on every hit.
        base = editor_side({"let100/move": 20782, "let500/move": 97317})
        head = editor_side({"let100/move": 26966, "let500/move": 106706})
        work = pr.compare_work(base, head)
        self.assertEqual([r["significant"] for r in work["editor_calls"]], [True, True])

    def test_editor_threshold_matches_display(self):
        for head, shown, flagged in ((10494, "+4.9%", False), (10499, "+5.0%", True),
                                     (10500, "+5.0%", True), (9501, "-5.0%", True)):
            row, = pr.compare_work(editor_side({"m": 10000}),
                                   editor_side({"m": head}))["editor_calls"]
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

    def test_head_harness_failing_is_significant(self):
        w = pr.compare_work(work_side(a=1), failed("timeout"))
        self.assertFalse(w["available"])
        self.assertTrue(w["significant"])

    def test_base_harness_failing_is_unavailable(self):
        w = pr.compare_work(failed(), {"status": "not-run"})
        self.assertFalse(w["available"])
        self.assertFalse(w["significant"])
        self.assertIn("unavailable for this base", pr.unavailable(
            w, {"key": "work", "used": "head", "own": True}))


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

    def test_few_rounds_never_flag(self):
        base, head = {"x/statics": [10.0] * 2}, {"x/statics": [12.0] * 2}
        t = pr.compare_timings(time_side(base), time_side(head), 2, 5)
        self.assertFalse(t["flaggable"])
        self.assertFalse(t["significant"])
        self.assertIn("no timing is flagged", pr.render(report(
            pr.compare_work(work_side(a=1), work_side(a=1)), t)))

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
        text = pr.render(report(pr.compare_work(work_side(a=1), work_side(a=1)), t))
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

    def test_head_timing_harness_failing(self):
        base = time_side({"x/statics": [10.0]})
        t = pr.compare_timings(base, failed("timeout"), 5, 5)
        self.assertTrue(t["significant"])
        rep = report(pr.compare_work(work_side(a=1), work_side(a=1)), t)
        self.assertEqual(pr.summary(rep),
                         ["the head's timing harness timed out where the base's ran"])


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
        rep = report(pr.compare_work(work_side(a=1), work_side(a=1)),
                     pr.compare_timings(time_side({}), time_side({}), 5, 5), i)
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
        self.assertAlmostEqual(agg["pass_share"], 0.25)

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
                      "| error: Failure | error: Failure | – | – | – |", lines)

    def test_skipped_on_both(self):
        side = incr_side([incr_program("a.hz", [10.0], [5.0]),
                          {"program": "b.hz", "status": "no-literal"}])
        i = pr.compare_incr(side, side)
        self.assertEqual(i["skipped"], {"no-literal": ["b.hz"]})
        self.assertEqual(len(i["programs"]), 1)

    def test_head_harness_failing(self):
        base = incr_side([incr_program("a.hz", [10.0], [5.0])])
        i = pr.compare_incr(base, failed())
        self.assertTrue(i["significant"])
        rep = report(pr.compare_work(work_side(a=1), work_side(a=1)),
                     pr.compare_timings(time_side({}), time_side({}), 5, 5), i)
        self.assertEqual(pr.summary(rep),
                         ["the head's incremental harness crashed where the base's ran"])

    def test_render(self):
        base = incr_side([incr_program("a.hz", [10.0], [5.0]),
                          incr_program("b.hz", [10.0], [30.0], incr_steps=100)])
        head = incr_side([incr_program("a.hz", [10.0], [15.0]),
                          incr_program("b.hz", [10.0], [30.0], incr_steps=200)])
        rep = report(pr.compare_work(work_side(a=1), work_side(a=1)),
                     pr.compare_timings(time_side({}), time_side({}), 5, 5),
                     pr.compare_incr(base, head))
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

    def test_unavailable(self):
        i = pr.compare_incr(incr_side([incr_program("a.hz", [1.0], [1.0])]),
                            {"status": "unbuilt"})
        rep = report(pr.compare_work(work_side(a=1), work_side(a=1)),
                     pr.compare_timings(time_side({}), time_side({}), 5, 5), i)
        self.assertIn("Incremental measurements unavailable: the harness did "
                      "not build on the head.", pr.render(rep))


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
        t = pr.compare_timings(time_side({}), time_side({}), 5, 5)
        text = pr.render(report(w, t))
        self.assertIn("| ``we`ird.hz`` |", text)
        self.assertNotIn("\\`", text)

    def test_unknown_failure_kind(self):
        with self.assertRaises(ValueError):
            pr.fmt_failure({"kind": "oom"})


if __name__ == "__main__":
    unittest.main()
