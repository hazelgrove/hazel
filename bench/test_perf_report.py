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


def block_side(**blocks):
    return {"status": "ok", "blocks": blocks}


UNBUILT, NOT_RUN = {"status": "unbuilt"}, {"status": "not-run"}


def report(blocks=None, work=None, incr=None, time=None, own=True):
    """A report on the given comparisons; the others were made and found
    nothing."""
    quiet_incr = incr_side([incr_program("a.hz", [10.0], [5.0])])
    quiet_time = time_side({"x/statics": [10.0]})
    return {"base_label": "abc1234", "head_label": "def5678",
            "harness": {key: {"key": key, "used": "head", "own": own}
                        for key in (*pr.NAME, "time")},
            "blocks": blocks or pr.compare_blocks(block_side(m=100), block_side(m=100)),
            "work": work or pr.compare_work(work_side(a=1), work_side(a=1)),
            "incr": incr or pr.compare_incr(quiet_incr, quiet_incr),
            "time": time or pr.compare_timings(quiet_time, quiet_time, 5, 5)}


def opening(rep):
    return pr.render(rep).splitlines()[2]


SCRIPT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "perf_report.py")

# Stand-ins for the three bundles; CRASH is replaced before writing them.
WRITE_STAND_IN = """
    const args = process.argv.slice(2);
    if (CRASH) throw new Error('boom');
    require('fs').writeFileSync(args[args.indexOf('--out') + 1], '%s');"""
WITH_CRASH = {
    "perf_work": WRITE_STAND_IN % json.dumps(
        {"programs": [{"program": "a.hz", "status": "ok", "steps": 5}]}),
    "perf_incr": WRITE_STAND_IN % json.dumps(
        {"programs": [incr_program("a.hz", [10.0], [5.0])]}),
    "hazel_bench": WRITE_STAND_IN % json.dumps({"results": {"x": 1.0}, "blocks": {"x": 50}})}
STAND_INS = {t: js.replace("CRASH", "false") for t, js in WITH_CRASH.items()}


class Verdict(unittest.TestCase):
    """The verdict follows from what each comparison says of itself."""
    COMPARE = {
        "blocks": pr.compare_blocks, "work": pr.compare_work,
        "incr": pr.compare_incr,
        "time": lambda base, head: pr.compare_timings(base, head, 5, 5)}
    RAN = {"blocks": block_side(m=100), "work": work_side(a=1000),
           "incr": incr_side([incr_program("a.hz", [10.0], [5.0])]),
           "time": time_side({"x/statics": [10.0]})}
    # The base ran, and shares no result with RAN.
    APART = {"blocks": block_side(), "work": work_side(a="unparsed"),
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
                    self.assertEqual(pr.summary(rep),
                                     f"⚠️ Worse: 1, better: 0 — the head's {pr.NOUN[key]} {how} "
                                     "where the base's ran")
                    self.assertEqual(pr.not_compared(rep), [])

    def test_significant_report_names_what_was_not_compared(self):
        rep = report(work=pr.compare_work(work_side(a=1000), failed()),
                     blocks=pr.compare_blocks({"status": "unsupported"}, NOT_RUN))
        self.assertEqual(pr.verdict(rep), "true")
        self.assertIn("ran.** Not compared: stage work. Advisory", opening(rep))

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
                ("stage", ["perf_work", "perf_incr"], self.ALL, [], " for stage work",
                 "`bench/hazel_bench.re` did not build on the head"),
                ("head", rest, self.ALL, ["head-perf_work"],
                 " for evaluator work",
                 "`bench/perf_work.re` did not build on the head"),
                ("base", self.ALL, rest, ["base-perf_work", "base-own-perf_work"],
                 " for evaluator work",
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
                               (["perf_incr"], "incomplete: stage work, "
                                               "evaluator work")):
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
        self.assertIn("Significant change. ⚠️ Worse: 3, better: 0 — the head's", first)
        self.assertNotIn("in the rest", first)


class BlockFailure(unittest.TestCase):
    OK = block_side(**{"let100/move": 100})

    def test_old_harness_has_no_counter(self):
        result = pr.compare_blocks({"status": "unsupported"}, NOT_RUN)
        rep = report(blocks=result)
        self.assertEqual(pr.verdict(rep), "incomplete: stage work")
        self.assertIn("no block counters", pr.render(rep))

    def test_programs_in_older_and_invalid_harnesses(self):
        data = {"blocks": {"x": 10}}
        with mock.patch.object(pr, "run_json", return_value=(data, None)) as run:
            self.assertEqual(pr.measure_blocks("a.js", "scratch", "base", 1)["status"], "ok")
            commands = [call.args[0] for call in run.call_args_list]
            self.assertCountEqual(
                [cmd[cmd.index("--filter") + 1] for cmd in commands],
                [
                    "rich/cold", "rich/tydi",
                    "let100/cold", "let100/move", "let100/edit",
                    "let500/cold", "let500/move", "let500/edit",
                    "type-name/alone", "type-name/int", "type-name/bool",
                    "paste/list64", "paste/list256", "paste/tuple64", "paste/tuple256",
                ],
            )
            for names in ([], "oops", [None], ["x", "x"], ["eval-bench"],
                          ["type-name"], ["paste"], ["paste-list"]):
                data["editor_programs"] = names
                self.assertEqual(pr.measure_blocks("a.js", "scratch", "head", 1)["status"], "failed")

    def test_what_counts_as_a_count(self):
        """measure_blocks on what a harness may write, on each side."""
        for case, data, base, head in (
                ("counts", {"blocks": {"x": 50.0}}, "ok", "ok"),
                ("no counter", {"results": {"x": 1.5}}, "unsupported", "failed"),
                ("none", {"blocks": {}}, "failed", "failed"),
                ("all skipped", {"blocks": {}, "skipped": {"f": "Failure"}}, "failed", "failed"),
                ("boolean", {"blocks": {"x": True}}, "failed", "failed"),
                ("missing on skip", {"skipped": {"x": "Failure"}}, "unsupported", "failed"),
                *((n, {"blocks": {"x": n}}, "failed", "failed")
                  for n in (0, -1, 1.5, 2**53, float("inf"))),
                ("a benchmark raised", {"blocks": {"x": 50}, "skipped": {"y": "Failure"}},
                 "ok", "ok")):
            for side, expected in (("base", base), ("head", head)):
                with self.subTest(case=case, side=side), \
                        mock.patch.object(pr, "run_json", return_value=(data, None)):
                    run = pr.measure_blocks("a.js", "scratch", side, 1, families=("f",))
                    self.assertEqual(run["status"], expected)
                    if expected == "failed":
                        self.assertEqual(run["failure"]["kind"], "invalid")
                        self.assertIn("f: ", run["failure"]["last_line"])

    def test_all_skipped_default_benchmarks_keep_error_in_rendered_line(self):
        data = {
            "blocks": {},
            "skipped": {"rich/cold": 'Failure("boom")'},
            "editor_programs": [
                "let100", "let500", "labeled-records",
                "module", "sum-type", "nested-functions",
            ],
        }
        with mock.patch.object(pr, "run_json", return_value=(data, None)):
            run = pr.measure_blocks("a.js", "scratch", "head", 1, eval_bench="e.hz")
        self.assertEqual(run["status"], "failed")
        rendered = pr.fmt_last_line(run["failure"])
        self.assertIn("missing or invalid block counts", rendered)
        self.assertIn('rich/cold: Failure("boom")', rendered)

    def test_absent_family_leaves_the_others_comparable(self):
        absent = {"blocks": {}, "skipped": {}}
        added = {"blocks": {"type-name/read": 20}}
        old = {"blocks": {"let100/read": 100}}
        changed = {"blocks": {"let100/read": 120}}
        for family in (added, absent):
            def measure(cmd, out, timeout):
                if "type-name" in cmd:
                    return (absent if "blocks-base" in out else family), None
                return (old if "blocks-base" in out else changed), None

            with self.subTest(head=family), mock.patch.object(pr, "run_json", measure):
                base, head = pr.work_sides({"base": "a", "head": "b"}, lambda side:
                    pr.measure_blocks("a.js", "scratch", side, 1, families=("type-name", "let100")))
                self.assertEqual((base["status"], head["status"]), ("ok", "ok"))
                self.assertEqual(base["blocks"], old["blocks"])
                self.assertEqual(head["blocks"], {**family["blocks"], **changed["blocks"]})
                result = pr.compare_blocks(base, head)
                self.assertTrue(result["available"])
                row, = result["passes"]
                self.assertEqual((row["name"], row["base"], row["head"]), ("let100/read", 100, 120))
                self.assertTrue(row["significant"])

    def test_exception_leaves_other_benchmarks_comparable(self):
        failed = {"blocks": {}, "skipped": {"rich/tydi": "Failure | bad"}}
        ran = {"blocks": {"rich/tydi/completion": 100}}
        good = {"blocks": {"let100/cold/read": 100}}
        changed = {"blocks": {"let100/cold/read": 110}}
        for base, head, other, verdict in (
                (failed, failed, good, "false"), (failed, ran, good, "false"),
                (ran, failed, good, "true"), (failed, failed, changed, "true")):
            def measure(cmd, out, timeout):
                result = (base, good) if "blocks-base" in out else (head, other)
                return result[0 if "rich" in cmd else 1], None

            with self.subTest(base=base, head=head, other=other), mock.patch.object(
                    pr, "run_json", measure):
                sides = pr.work_sides({"base": "a", "head": "b"}, lambda side:
                    pr.measure_blocks("a.js", "scratch", side, 1, families=("rich", "let100")))
                blocks = pr.compare_blocks(*sides)
                self.assertTrue(blocks["available"])
                rep = report(blocks=blocks)
                self.assertEqual(pr.verdict(rep), verdict)
                self.assertEqual(blocks["skipped"][0]["significant"], base == ran)
                self.assertEqual([r["name"] for r in blocks["passes"]], ["let100/cold/read"])
                text = pr.render(rep, full=False)
                self.assertEqual("let100/cold/read" in text, other == changed)
                self.assertIn("rich/tydi", text)
                self.assertIn(r"Failure \| bad", text)

    def test_no_base_counts_shows_why(self):
        skipped = {**block_side(), "skipped": {"rich": "failed to prepare"}}
        rep = report(blocks=pr.compare_blocks(skipped, skipped))
        self.assertEqual(pr.verdict(rep), "incomplete: stage work")
        self.assertIn("failed to prepare", pr.render(rep))

    def test_failure_keeps_evaluator_results(self):
        work = pr.compare_work(work_side(a=1000), work_side(a=2000))
        for sides in ((failed(), NOT_RUN), (self.OK, failed())):
            text = pr.render(report(blocks=pr.compare_blocks(*sides), work=work))
            self.assertIn("block counter crashed", text)
            self.assertIn("evaluator work (1 program)", text)
            self.assertIn("| **Total** | 1,000 | 2,000 |", text)

    def test_end_to_end(self):
        """Run the whole report with one harness missing, crashing or writing nothing."""
        for broken, how, side, expected in (
                (None, None, None, "false"),
                ("hazel_bench", "crash", "base", "incomplete: stage work"),
                ("hazel_bench", "crash", "head", "true"),
                ("hazel_bench", "no output", "head", "true"),
                ("hazel_bench", "stale output", "head", "true"),
                ("perf_work", "missing", "head", "unmeasured"),
                ("perf_incr", "crash", "base", "incomplete: incremental re-evaluation"),
                ("perf_incr", "crash", "head", "true"),
                ("hazel_bench", "missing", "base", "incomplete: stage work")):
            with self.subTest(broken=broken, how=how, side=side), \
                    tempfile.TemporaryDirectory() as tmp:
                for s in ("base", "head"):
                    os.mkdir(os.path.join(tmp, s))
                    for name in STAND_INS:
                        hit = (name, s) == (broken, side)
                        if hit and how == "missing":
                            continue
                        crash = hit and how == "crash"
                        Path(tmp, s, f"{name}.bc.js").write_text(
                            WITH_CRASH[name].replace("CRASH", "true" if crash else "false"))
                cmd = [sys.executable, SCRIPT, "--base-bundles", "base", "--head-bundles", "head",
                       "--programs", ".", "--rounds", "1", "--out", "out"]
                if how == "stale output":
                    # Leave real counts from a successful run in the same --out.
                    subprocess.run(cmd, cwd=tmp, capture_output=True, check=True)
                if how in ("no output", "stale output"):
                    Path(tmp, side, f"{broken}.bc.js").write_text("")
                subprocess.run(cmd, cwd=tmp, capture_output=True)
                self.assertEqual(Path(tmp, "out/significant").read_text(), expected + "\n")
                result = json.loads(Path(tmp, "out/report.json").read_text())
                if how in ("no output", "stale output"):
                    self.assertEqual(result["blocks"][side]["failure"]["kind"], "invalid")
                    self.assertIn("returned invalid output", Path(tmp, "out/comment.md").read_text())
                work = result["work"]
                if (broken, how) != ("perf_work", "missing"):
                    self.assertEqual((work["total_base"], work["total_head"]), (5, 5))


# Keep the number of function entries constant when only a loop bound or
# the size of each copy changes. The profiler must see both differences.
BLOCK_FIXTURE = """
const args = process.argv.slice(2);
const family = args[args.indexOf('--filter') + 1];
const change = process.argv[1].split('/').pop();
function statics(n) {
  let sum = 0;
  for (let i = 0; i < n; i++) sum += i;
  return sum;
}
const rich = family === 'rich' && change === 'rich.js';
const input = Array(change === 'copy.js' ? 50 : 5).fill(1);
takeWork();
statics(change === 'loop.js' || rich ? 10000 : 1000);
if (change === 'twice.js') statics(1000);
const check = takeWork();
function copyStep() {
  const copy = [];
  for (let i = 0; i < input.length; i++) copy.push(input[i]);
  return copy;
}
for (let step = 0; step < 100; step++) copyStep();
const blocks = {[family + '/statics']: check, [family + '/eval']: takeWork()};
require('fs').writeFileSync(args[args.indexOf('--out') + 1], JSON.stringify({blocks}));
"""


class BlockCoverage(unittest.TestCase):
    def test_one_change_at_a_time(self):
        with tempfile.TemporaryDirectory() as tmp:
            def measure(change):
                js = Path(tmp) / f"{change}.js"
                js.write_text(BLOCK_FIXTURE)
                result = pr.measure_blocks(str(js), tmp, change, 10, families=("rich", "let100"))
                self.assertEqual(result["status"], "ok")
                return result

            base = measure("base")
            for change, expected in [
                ("same", []),
                ("twice", ["let100/statics", "rich/statics"]),
                ("loop", ["let100/statics", "rich/statics"]),
                ("rich", ["rich/statics"]),
                ("copy", ["let100/eval", "rich/eval"]),
            ]:
                with self.subTest(change=change):
                    blocks = pr.compare_blocks(base, measure(change))
                    self.assertEqual([r["name"] for r in blocks["passes"] if r["significant"]],
                                     expected)
                    rep = report(blocks=blocks)
                    self.assertEqual(pr.verdict(rep), "true" if expected else "false")
                    if change == "same":
                        self.assertEqual(pr.summary(rep), "")
                        self.assertNotRegex(pr.render(rep), "Worse|Better|⚠️")

    def test_benchmarks_do_not_share_memo_tables(self):
        """A tighter bounded cache must not cause eviction work in a later
        benchmark of the same family (the #2628 / type-name/bool regression)."""
        fixture = """
const args = process.argv.slice(2);
const filter = args[args.indexOf('--filter') + 1];
const bound = Number(process.argv[1].endsWith('tight.js') ? 4 : 64);
const cache = [];
function runOne(name) {
  let work = 0;
  for (let i = 0; i < 3; i++) {
    takeWork();
    cache.push(name + i);
    if (cache.length > bound) {
      cache.shift();
      for (let j = 0; j < 200; j++) work += j;
    }
    work = takeWork();
  }
  return work;
}
const all = ['type-name/alone', 'type-name/int', 'type-name/bool'];
const selected = all.filter(n => n.includes(filter));
const blocks = {};
for (const name of selected) blocks[name + '/completion'] = runOne(name);
require('fs').writeFileSync(args[args.indexOf('--out') + 1],
  JSON.stringify({editor_programs: ['let100'], blocks}));
"""
        with tempfile.TemporaryDirectory() as tmp:
            loose = Path(tmp) / "loose.js"
            tight = Path(tmp) / "tight.js"
            loose.write_text(fixture)
            tight.write_text(fixture)
            # In one shared process (--filter type-name), the tighter bound
            # evicts earlier benchmarks' entries and flags type-name/bool.
            shared_b = pr.measure_blocks(str(loose), tmp, "sb", 10, families=("type-name",))
            shared_h = pr.measure_blocks(str(tight), tmp, "sh", 10, families=("type-name",))
            self.assertTrue(pr.compare_blocks(shared_b, shared_h)["significant"])
            # Separated per benchmark (the default), each starts empty.
            sep_b = pr.measure_blocks(str(loose), tmp, "b", 10)
            sep_h = pr.measure_blocks(str(tight), tmp, "h", 10)
            self.assertEqual(sep_b["status"], "ok")
            self.assertEqual(sep_h["status"], "ok")
            self.assertEqual(
                set(sep_b["blocks"]),
                {
                    "type-name/alone/completion",
                    "type-name/int/completion",
                    "type-name/bool/completion",
                },
            )
            self.assertFalse(pr.compare_blocks(sep_b, sep_h)["significant"])
            self.assertEqual(sep_b["blocks"], sep_h["blocks"])


class CompareWork(unittest.TestCase):
    def test_comment_keeps_changes_and_missing_stages(self):
        rep = report(blocks=pr.compare_blocks(block_side(move=100, read=500, edit=1000),
                                               block_side(read=500, edit=1001)))
        self.assertEqual(pr.verdict(rep), "true")
        comment = pr.render(rep, full=False)
        self.assertIn("`move`", comment)
        self.assertIn("`edit`", comment)
        self.assertNotIn("`read`", comment)
        self.assertIn("`read`", pr.render(rep))

    def test_threshold_uses_unrounded_counts(self):
        for head, flagged in ((10099, False), (10100, True), (9900, True)):
            row, = pr.compare_blocks(block_side(m=10000), block_side(m=head))["passes"]
            self.assertEqual(row["significant"], flagged)

    def test_heap_cannot_raise_or_clear_a_flag(self):
        base = dict(block_side(m=1000), heap={"m": 10000})
        for blocks in (1000, 2000):
            head = dict(block_side(m=blocks), heap={"m": 90000})
            rep = report(blocks=pr.compare_blocks(base, head))
            self.assertEqual(pr.verdict(rep), "true" if blocks == 2000 else "false")
            self.assertIn("90,000", pr.render(rep))
            self.assertNotIn("90,000", pr.render(rep, full=False))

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
    """A base with more static errors than the head, or without a value where
    the head gives one, on the same program."""

    def side(self, steps, errors=None, is_value=None):
        side = work_side(a=steps)
        if errors is not None:
            side["programs"]["a"]["static_errors"] = errors
        if is_value is not None:
            side["programs"]["a"]["is_value"] = is_value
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

    def test_no_value_on_base_is_not_compared_and_reason_is_shown(self):
        base = work_side(a=150, ok=100)
        head = work_side(a=3251, ok=100)
        base["programs"]["a"].update(static_errors=0, is_value=False)
        head["programs"]["a"].update(static_errors=0, is_value=True)
        w = pr.compare_work(base, head)
        self.assertFalse(w["significant"])
        self.assertEqual(w["compared"], 1)
        row = next(r for r in w["programs"] if r["program"] == "a")
        self.assertEqual(row["base_status"], "no-value")
        self.assertIsNone(row["base"])
        rep = report(work=w)
        self.assertEqual(pr.verdict(rep), "false")
        self.assertIn("| `a` | no-value | 3,251 | – | – |  |",
                      pr.render(rep, full=False))

    def test_no_value_other_direction_and_missing_field_stay_compared(self):
        # Base gives a value and head does not (a finding), both have the same
        # value status, or either side is from an older harness without is_value.
        for base_v, head_v in (
            (True, False),
            (False, False),
            (True, True),
            (None, True),
            (False, None),
            (None, None),
        ):
            with self.subTest(base=base_v, head=head_v):
                w = pr.compare_work(
                    self.side(1640, 0, is_value=base_v),
                    self.side(3251, 0, is_value=head_v),
                )
                self.assertTrue(w["significant"])
                self.assertEqual(w["compared"], 1)
                self.assertEqual(w["programs"][0]["base_status"], "ok")

    def test_no_value_does_not_hide_head_crash_or_limit(self):
        base = self.side(150, 0, is_value=False)
        for status in ("error: Failure", "over-limit"):
            with self.subTest(status=status):
                w = pr.compare_work(base, self.side(status, 0))
                self.assertTrue(w["significant"])
                self.assertEqual(w["programs"][0]["base_status"], "ok")

    def test_static_errors_precede_no_value(self):
        w = pr.compare_work(
            self.side(150, 1, is_value=False),
            self.side(3251, 0, is_value=True),
        )
        self.assertFalse(w["significant"])
        self.assertEqual(w["programs"][0]["base_status"], "static-errors")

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


class ManualTiming(unittest.TestCase):
    def test_refuses_load(self):
        args = argparse.Namespace(rounds=5, reps=1, timeout=1, eval_bench=None, base_time_harness="head")
        with tempfile.TemporaryDirectory() as tmp, mock.patch.object(pr, "run_json") as run, \
                mock.patch.object(os, "getloadavg", side_effect=[(0, 0, 0), (9, 0, 0)]):
            with self.assertRaisesRegex(SystemExit, f"exceeds {pr.MAX_LOAD:g}"):
                pr.manual_timing(args, {"base": "A", "head": "B"}, tmp)
            run.assert_not_called()

    def test_waits_for_the_load_of_the_builds(self):
        for loads, waits in (([9, 5, 1, 1], 2), ([1, 1], 0)):
            with self.subTest(loads=loads), mock.patch.object(pr.time, "sleep") as sleep, \
                    mock.patch.object(pr.time, "monotonic", return_value=0), \
                    mock.patch.object(os, "getloadavg",
                                      side_effect=[(load, 0, 0) for load in loads]):
                pr.settle()
                pr.quiet_machine()
                self.assertEqual(sleep.call_count, waits)

    def test_stops_waiting(self):
        with mock.patch.object(pr.time, "sleep"), \
                mock.patch.object(pr.time, "monotonic", side_effect=[0, 1, pr.SETTLE_S]), \
                mock.patch.object(os, "getloadavg", return_value=(9, 0, 0)):
            pr.settle()
            with self.assertRaises(SystemExit):
                pr.quiet_machine()

    def test_empty_control_stops_before_head(self):
        args = argparse.Namespace(rounds=5, reps=1, timeout=1, eval_bench=None,
                                  base_time_harness="head")
        with tempfile.TemporaryDirectory() as tmp, mock.patch.object(pr, "run_json",
                return_value=({"results": {}}, None)) as run, \
                mock.patch.object(os, "getloadavg", return_value=(0, 0, 0)):
            with self.assertRaisesRegex(SystemExit, "Missing benchmark"):
                pr.manual_timing(args, {"base": "A", "head": "B"}, tmp)
            self.assertEqual(run.call_count, 10)

    def test_two_experiments_in_order(self):
        args = argparse.Namespace(rounds=5, reps=1, timeout=1, eval_bench=None,
                                  base_time_harness="head")
        commands = []

        def run(cmd, *rest):
            commands.append(cmd[3])
            i = len(commands)
            # Noise in the same-build run is larger than the trial's
            # difference in x. Only y has a clear change.
            x = 13 if i <= 10 and i % 2 else 14 if cmd[3] == "B" else 10
            return {"results": {"x": x, "y": 20 if cmd[3] == "B" else 10}}, None

        with tempfile.TemporaryDirectory() as tmp, mock.patch.object(pr, "run_json", run), \
                mock.patch.object(os, "getloadavg", return_value=(0, 0, 0)), \
                contextlib.redirect_stdout(io.StringIO()) as out:
            pr.manual_timing(args, {"base": "A", "head": "B"}, tmp)
        self.assertEqual(commands, ["A"] * 10 + list("ABBAABBAAB"))
        self.assertRegex(out.getvalue(), r"x .*no difference seen")
        self.assertRegex(out.getvalue(), r"y .*\+100.0%")


class CompareTimings(unittest.TestCase):
    SLOWER = ({"x/statics": [10.0] * 5}, {"x/statics": [12.0] * 5})

    def test_times_cannot_change_the_verdict_or_comment(self):
        base = time_side(self.SLOWER[0])
        for head in (time_side(self.SLOWER[1]), failed(), failed("timeout"), UNBUILT):
            timing = pr.compare_timings(base, head, 5, 1)
            rep = report(time=timing)
            self.assertFalse(timing["significant"])
            self.assertEqual(pr.verdict(rep), "false")
            self.assertNotIn("⚠️", pr.render(rep))
            self.assertNotIn("### Timings", pr.render(rep, full=False))
        self.assertIn("+20.0%", pr.render(report(time=pr.compare_timings(
            base, time_side(self.SLOWER[1]), 5, 1))))

    def test_skipped_on_head_only(self):
        base = {"eval-bench/plain": [10.0] * 5, "eval-bench/incr": [5.0] * 5}
        t = pr.compare_timings(
            time_side(base),
            time_side({}, {"eval-bench": ("Failure", 5)}, rounds=5), 5, 5)
        self.assertFalse(t["significant"])
        # one row for the skipped benchmark, not one per result
        self.assertEqual(len(t["benchmarks"]), 1)
        self.assertEqual(t["benchmarks"][0]["results"], 2)

    def test_skipped_in_some_head_rounds(self):
        # Ran in 1 of 5 head rounds: compared on that round, and show the skips.
        base = {"x/statics": [10.0] * 5}
        t = pr.compare_timings(
            time_side(base),
            time_side({"x/statics": [10.0]}, {"x": ("Failure", 4)}, rounds=5),
            5, 5)
        row = t["benchmarks"][0]
        self.assertEqual(row["head_skipped_rounds"], 4)
        self.assertFalse(t["significant"])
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
        self.assertFalse(i["significant"])
        row = i["programs"][0]
        self.assertFalse(row["counts_changed"])

    def test_incremental_steps_up_significant(self):
        base = incr_side([incr_program("a.hz", [10.0], [5.0], incr_steps=100)])
        head = incr_side([incr_program("a.hz", [10.0], [5.0], incr_steps=900)])
        i = pr.compare_incr(base, head)
        self.assertTrue(i["significant"])
        rep = report(incr=i)
        self.assertEqual(pr.summary(rep),
                         "⚠️ Worse: 1, better: 0 — incremental re-evaluation (1 program)")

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
                self.assertIn("mismatch: test results", pr.render(report(incr=i), full=False))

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
                self.assertEqual(pr.summary(rep), "⚠️ Worse: 1, better: 0 — "
                                 "incremental re-evaluation (❌ wrong results in 1 program)")
                text = pr.render(rep, full=False)
                self.assertIn("**❌ Wrong results on the head: after an edit, 1 program gives ", text)
                self.assertIn("- `a.hz`, after the edit `1 -> 2`, in the test results: "
                              "`` test 8, run 1 is Fail from scratch", text)
                self.assertEqual("(on the base too)" in text, too)

    def test_wrong_result_beside_another_change(self):
        a, b = (incr_program(f"{n}.hz", [10.0], [5.0], incr_steps=100) for n in "ab")
        i = pr.compare_incr(incr_side([a, b]),
                            incr_side([self.stale(), dict(b, incr_steps=900)]))
        self.assertEqual(pr.summary(report(incr=i)), "⚠️ Worse: 2, better: 0 — "
                         "incremental re-evaluation (❌ wrong results in 1 program, 1 other program)")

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
                self.assertIn("incremental re-evaluation (❌ wrong results in 1 program)", found)
                self.assertIn(f"Worse: {2 if stopped == 'head' else 1}, better: 0", found)
                text = pr.render(rep, full=False)
                self.assertIn("- `a.hz`, after the edit `1 -> 2`, in the test results", text)
                # The failure stays visible beside it.
                self.assertIn("timed out", text)
                if stopped == "head":
                    self.assertIn("timed out where the base's ran", found)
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
        for bad in (incr_program("a.hz", [], []), dict(p, incr_ms=[]), dict(p, scratch_ms=[10., 12.])):
            i = pr.compare_incr(incr_side([p]), incr_side([bad]))
            self.assertIsNone(i["programs"][0]["head"]["ratio"])
            self.assertIn("– / –", pr.render(report(incr=i)))
            self.assertFalse(i["significant"])

    def test_positive_repetitions(self):
        self.assertEqual(pr.positive_int("1"), 1)
        for text in ("0", "-1"):
            with self.assertRaises(argparse.ArgumentTypeError):
                pr.positive_int(text)

    def test_incremental_time_alone_never_matters(self):
        base = incr_side(*[[incr_program("a.hz", [10.0], [5.0])]] * 5)
        head = incr_side(*[[incr_program("a.hz", [10.0], [80.0])]] * 5)
        rep = report(incr=pr.compare_incr(base, head))
        self.assertEqual(pr.verdict(rep), "false")
        self.assertIn("8.00×", pr.render(rep))
        self.assertEqual(pr.render(rep, full=False),
                         pr.render(report(incr=pr.compare_incr(base, base)), full=False))

    def test_measured_on_base_only(self):
        base = incr_side([incr_program("a.hz", [10.0], [5.0])])
        head = incr_side([{"program": "a.hz", "status": "error: Failure"}])
        i = pr.compare_incr(base, head)
        self.assertTrue(i["significant"])

    def test_unmeasured_head_shows_no_head_work(self):
        base = incr_side([incr_program("a.hz", [10.0], [5.0])])
        head = incr_side([{"program": "a.hz", "status": "error: Failure"}])
        lines = pr.render(report(incr=pr.compare_incr(base, head))).splitlines()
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
        self.assertIn("| `b.hz` | 100; 50 | 200; 50 | +100 | +100.0% | +0 | ⚠️ |",
                      full)
        self.assertIn("Median time ratio", full)
        self.assertNotIn("Median time ratio", comment)
        self.assertIn("<summary>All programs</summary>", full)

    def test_generated_edits_described_only_when_present(self):
        def text(*names):
            side = incr_side([incr_program(n, [10.0], [5.0]) for n in names])
            return pr.render(report(incr=pr.compare_incr(side, side)), full=False)

        self.assertNotIn("generated", text("a.hz"))
        self.assertIn("generated early edit,", text("a.hz", "generated/early-literal"))
        self.assertIn("generated early and structural edits",
                      text("generated/early-literal", "generated/structural"))


class Rendering(unittest.TestCase):
    # A single tenth more work must be the first data row in either report.
    def test_one_regression_leads(self):
        names = [f"sum-type/cold/{stage}" for stage in ("read", "statics", "syntax")]
        counts = dict.fromkeys(names + ["earlier", "unchanged"], 1000)
        for name in names:
            with self.subTest(stage=name):
                head = dict(counts, earlier=1001)
                head[name] = 1100
                rep = report(blocks=pr.compare_blocks(block_side(**counts), block_side(**head)))
                for full in (True, False):
                    text = pr.render(rep, full)
                    first = next(line for line in text.splitlines() if line.startswith("| `"))
                    self.assertIn(f"`{name}` | 1,000 | 1,100 | +10.0% | ⚠️", first)
                    self.assertIn("Worse: 1, better: 0", text)

    # Improvements never hide a regression or carry a warning.
    def test_directions_across_tables(self):
        blocks = pr.compare_blocks(block_side(a=100, b=100, c=1000),
                                   block_side(a=80, b=110, c=999))
        work = pr.compare_work(work_side(d=100, e=100), work_side(d=10, e="over-limit"))

        def side(f, g):
            return incr_side([incr_program(name, [5], [1], incr_steps=n)
                              for name, n in (("f", f), ("g", g))])

        rep = report(blocks=blocks, work=work, incr=pr.compare_incr(side(100, 100), side(80, 120)))
        for full in (True, False):
            text = pr.render(rep, full)
            self.assertIn("Worse: 3, better: 3", text)
            top, rest = text.split("<details><summary>Better", 1)
            folded, below = rest.split("</details>", 1)
            self.assertEqual(re.findall(r"^\| `(.)`", top, re.M), ["b", "e", "g"])
            self.assertEqual(re.findall(r"^\| `(.)`", folded, re.M), ["a", "d", "f"])
            self.assertNotIn("⚠️", folded)
            self.assertIn("`c`", below)

    def test_failure_leads_the_improvements(self):
        better = pr.compare_blocks(block_side(a=100), block_side(a=80))
        ok = {"blocks": block_side(a=100), "work": work_side(a=100),
              "incr": incr_side([incr_program("a.hz", [5], [1])])}
        compare = {"blocks": pr.compare_blocks, "work": pr.compare_work, "incr": pr.compare_incr}
        for key, noun in pr.NOUN.items():
            parts = {"blocks": better, key: compare[key](ok[key], failed())}
            if key == "blocks":
                parts["work"] = pr.compare_work(work_side(a=100), work_side(a=10))
            for full in (True, False):
                with self.subTest(key=key, full=full):
                    text = pr.render(report(**parts), full)
                    why = f"The head's {noun} "
                    self.assertEqual(text.count(why), 1)
                    self.assertLess(text.index(why), text.index("<summary>Better"))
            # What the base could not measure is no finding, and stays below.
            parts[key] = compare[key](failed(), NOT_RUN)
            text = pr.render(report(**parts))
            self.assertGreater(text.index(f"Not compared:** the {noun}"),
                               text.index("<summary>Better"))

    def test_only_improvements(self):
        rep = report(blocks=pr.compare_blocks(block_side(a=100), block_side(a=90)))
        self.assertEqual(pr.verdict(rep), "true")
        self.assertIn("Better: 1", opening(rep))
        self.assertNotIn("⚠️", pr.render(rep))

    def test_every_section_says_the_base_used_its_own_harness(self):
        for key in pr.HARNESS_FILE:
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
