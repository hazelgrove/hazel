#!/usr/bin/env python3
"""Tests for bench/perf_report.py's comparisons and rendering. Standard
library only:

  python3 -m unittest discover -s bench -p 'test_*.py'

Run by the performance report's workflow before it measures anything.
"""

import os
import sys
import unittest

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import perf_report as pr  # noqa: E402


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


def report(work, timings):
    harness = {"used": "head", "own": True}
    return {"base_label": "abc1234", "head_label": "def5678",
            "harness": {"work": dict(harness, key="work"),
                        "time": dict(harness, key="time")},
            "work": work, "timings": timings,
            "significant": work["significant"] or timings["significant"]}


class CompareWork(unittest.TestCase):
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
