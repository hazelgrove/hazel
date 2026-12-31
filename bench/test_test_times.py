#!/usr/bin/env python3
"""Tests for bench/test_times.py: reading the times and deciding. Standard
library only, run like bench/test_perf_report.py."""

import argparse
import contextlib
import io
import json
import os
import sys
import tempfile
import unittest
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import test_times as tt  # noqa: E402


def finish(args, seconds, targets=None, code=0):
    return json.dumps({"cat": "process", "name": "finish", "args": {
        "process_args": args, "exit": code, **({"target_files": targets} if targets else {}),
        "rusage": {"user_cpu_time": int(seconds * 8e8), "system_cpu_time": int(seconds * 2e8)}}})


def numbers(tests, run_secs, steps=None, rate=tt.REFERENCE_RATE):
    return {"version": 1, "head": "h", "kind": "k", "shards": 4,
            "build": {"secs": 1.0, "steps": steps or {}},
            "run": {"secs": run_secs, "passed": True, "tests": tests,
                    "instructions": rate and run_secs * rate}, "scripts": {"secs": 1.0}}


class ReadTimes(unittest.TestCase):
    def test_trace(self):
        root = os.path.abspath("_build/default")
        events = [
            "", json.dumps({"cat": "log", "name": "info"}),
            finish(["-config"], 9),
            # relative or absolute; a step is named by its .cmo
            finish(["-c"], 2, ["_build/default/test/A.cmi", "_build/default/test/A.cmo"]),
            finish(["compile"], 3, [f"{root}/test/A.cmo.js"]),
            finish(["-modules", "a.ml"], 9, ["_build/.actions/default/x"]),
            finish(["--test", "test_run_node.js"], 4, ["_build/.actions/default/z"]),
            finish(["./run_node.sh", "-q"], 200, ["_build/.actions/default/y"])]
        steps, run, passed, scripts, small = tt.read_trace(events, root)
        self.assertIsNone(small)
        self.assertEqual({n: round(s, 3) for n, s in steps.items()},
                         {"test/A.cmo": 2, "test/A.cmo.js": 3})
        self.assertAlmostEqual(run, 200)
        self.assertFalse(passed)  # No small-stack process in this trace.
        self.assertAlmostEqual(scripts, 4)

    def test_a_run_that_failed_or_was_not_reached(self):
        self.assertEqual(tt.read_trace([finish(["./run_node.sh", "-q"], 9, code=1)], "/r")[1:3],
                         (9, False))
        self.assertEqual(tt.read_trace([], "/r")[1:3], (None, False))
        # with its report as a target it is still the run, and no build step
        event = finish(["./run_node.sh", "-q"], 9, ["/r/test/junit_tests_quick.xml"])
        self.assertEqual(tt.read_trace([event], "/r"), ({}, 9, False, 0, None))

    def test_cached_steps_keep_the_time_of_the_run_that_did_them(self):
        with tempfile.TemporaryDirectory() as root:
            for name in ("Ran.cmo", "Known.cmo", "Unknown.cmo", "notes.txt"):
                with open(os.path.join(root, name), "w") as f:
                    f.write(name)
            key = tt.digest(os.path.join(root, "Known.cmo"))
            steps = tt.with_cached({"Ran.cmo": 1.5}, root,
                                   {f"Known.cmo {key}": 7, "Unknown.cmo other": 9})
        self.assertEqual({n: s for n, (_, s) in steps.items()},
                         {"Ran.cmo": 1.5, "Known.cmo": 7, "Unknown.cmo": None})

    def test_cached_step_is_scaled_with_the_speed_it_was_measured_at(self):
        with tempfile.TemporaryDirectory() as root:
            os.makedirs(f"{root}/default/test")
            os.makedirs(f"{root}/haz3ltest-shards/r")
            with open(f"{root}/default/test/M.cmo", "w") as f:
                f.write("m")
            open(f"{root}/haz3ltest-shards/r/0.log", "w").close()
            with open(f"{root}/haz3ltest-shards/r/0.times", "w") as f:
                f.write("S\tt\t1\n")

            def run_measure(trace_events, rate, out_name):
                with open(f"{root}/haz3ltest-shards/r/0.perf", "w") as f:
                    f.write(f"{int(100 * rate)},,instructions:u,1,100.00,,\n")
                args = argparse.Namespace(build_dir=root, out=f"{root}/{out_name}", head="h",
                                          history=f"{root}/history/steps.json", github_output=False)
                with mock.patch.object(tt.subprocess, "run",
                                       return_value=mock.Mock(stdout="\n".join(trace_events))):
                    tt.measure(args)
                with contextlib.redirect_stdout(io.StringIO()):
                    return tt.limits(argparse.Namespace(numbers=args.out))

            run_event = finish(["./run_node.sh", "-q"], 100)
            compile_event = finish(["-c"], 50, [f"{root}/default/test/M.cmo"])
            # 50 s at half speed is 25 reference seconds: passes here and when cached at full speed
            self.assertEqual(run_measure([compile_event, run_event], tt.REFERENCE_RATE / 2, "slow.json"), 0)
            self.assertEqual(run_measure([run_event], tt.REFERENCE_RATE, "fast.json"), 0)
            # 35 s at full speed is over the limit, also when cached at half speed
            with open(f"{root}/default/test/M.cmo", "w") as f:
                f.write("m2")
            self.assertEqual(run_measure([finish(["-c"], 35, [f"{root}/default/test/M.cmo"]), run_event],
                                         tt.REFERENCE_RATE, "over.json"), 1)
            self.assertEqual(run_measure([run_event], tt.REFERENCE_RATE / 2, "over-slow.json"), 1)
            # an old history file with plain seconds does not break a run
            key = tt.digest(f"{root}/default/test/M.cmo")
            with open(f"{root}/history/steps.json", "w") as f:
                json.dump({f"test/M.cmo {key}": 50.0}, f)
            self.assertEqual(run_measure([run_event], tt.REFERENCE_RATE, "old.json"), 0)

    def test_tests_of_the_latest_run(self):
        with tempfile.TemporaryDirectory() as build:
            for when, run, seconds in ((1, "old", 9), (2, "new", 1)):
                folder = f"{build}/haz3ltest-shards/{run}"
                os.makedirs(folder)
                for shard in "01":
                    open(f"{folder}/{shard}.log", "w").close()
                    with open(f"{folder}/{shard}.times", "w", encoding="utf-8") as f:
                        f.write(f"S\tt{shard}\t{seconds}\nS\ttwice\t0.5\n")
                    os.utime(f.name, (when, when))
                    with open(f"{folder}/{shard}.perf", "w") as f:
                        f.write("# started on\n\n700,,instructions:u,9,100.00,,\n")
            self.assertEqual(tt.read_tests(build),
                             ({"S › t0": 1, "S › t1": 1, "S › twice": 1}, 2, 1400))
            with open(f"{build}/haz3ltest-shards/new/1.perf", "w") as f:
                f.write("<not supported>,,instructions:u,0,100.00,,\n")
            self.assertIsNone(tt.read_tests(build)[2])

    def test_the_run_in_one_process(self):
        with tempfile.TemporaryDirectory() as build:
            os.makedirs(f"{build}/default/test")
            with open(f"{build}/default/test/junit_tests_quick.times", "w", encoding="utf-8") as f:
                f.write("S\tt\t2\n")
            self.assertEqual(tt.read_tests(build), ({"S › t": 2}, 1, None))
            # the shards of an earlier run are not this one's
            os.makedirs(f"{build}/haz3ltest-shards/old")
            with open(f"{build}/haz3ltest-shards/old/0.times", "w", encoding="utf-8") as f:
                f.write("S\tt\t99\n")
            os.utime(f.name, (1, 1))
            self.assertEqual(tt.read_tests(build), ({"S › t": 2}, 1, None))

    def test_small_stack_cases_join_the_run_only_when_executed(self):
        with tempfile.TemporaryDirectory() as root:
            folder = f"{root}/default/test"
            os.makedirs(folder)
            args = argparse.Namespace(build_dir=root, out=f"{root}/out.json", head="h",
                                      history=f"{root}/history/steps.json", github_output=False)
            for name in ("quick", "small_quick"):
                with open(f"{folder}/junit_tests_{name}.times", "w") as f:
                    f.write(f"S\t{name}\t1\n")
            with open(f"{folder}/junit_tests_quick.perf", "w") as f:
                f.write("700,,instructions:u,1,100.00,,\n")

            def measure(*events):
                with mock.patch.object(tt.subprocess, "run", return_value=mock.Mock(stdout="\n".join(events))):
                    tt.measure(args)
                with open(args.out) as f:
                    return json.load(f)

            main = finish(["./run_node.sh", "-q"], 7)
            small = finish(["./small_stack.bc.js", "test", "-q"], 2,
                           [f"{folder}/junit_tests_small_quick.xml", f"{folder}/junit_tests_small_quick.times"])
            both = measure(small, main)
            self.assertEqual(both["run"]["tests"], {"S › quick": 1, "S › small_quick": 1})
            self.assertEqual((both["run"]["secs"], both["build"]["secs"]), (9, 0))
            self.assertEqual(tt.rate(both["run"]), 100)
            self.assertTrue(both["run"]["passed"])
            for event, case in ((main, "quick"), (small, "small_quick")):
                partial = measure(event)["run"]
                self.assertEqual(partial["tests"], {f"S › {case}": 1})
                self.assertFalse(partial["passed"])

    def test_measure_when_dune_had_the_result(self):
        with tempfile.TemporaryDirectory() as root:
            # left by an earlier run
            os.makedirs(f"{root}/haz3ltest-shards/old")
            with open(f"{root}/haz3ltest-shards/old/0.times", "w", encoding="utf-8") as f:
                f.write("S\tt\t99\n")
            args = argparse.Namespace(build_dir=root, out=f"{root}/out.json", head="h",
                                      history=f"{root}/history/steps.json", github_output=False)
            out = io.StringIO()
            with mock.patch.object(tt.subprocess, "run", return_value=mock.Mock(stdout="")), \
                    contextlib.redirect_stdout(out):
                tt.measure(args)
            self.assertIn("did not run here", out.getvalue())
            with open(args.out) as f:
                run = json.load(f)["run"]
            self.assertEqual((run["secs"], run["passed"], run["tests"]), (None, False, {}))
            with contextlib.redirect_stdout(io.StringIO()):
                self.assertEqual(tt.limits(argparse.Namespace(numbers=args.out)), 0)

    def test_module_names(self):
        for step in ("test/.hazelTests.objs/byte/hazelTests__Test_Editing.cmo",
                     "test/Test_Editing.re.pp.ml"):
            self.assertEqual(tt.module_of(step), "Test_Editing")
        self.assertEqual(tt.module_of("test/haz3ltest.bc.js"), "haz3ltest.bc.js")


class Limits(unittest.TestCase):
    def run_limits(self, tests, steps=None, known=None, rate=tt.REFERENCE_RATE):
        with tempfile.NamedTemporaryFile("w", suffix=".json") as f:
            json.dump(numbers(tests, 100, steps, rate), f)
            f.flush()
            out = io.StringIO()
            with mock.patch.object(tt, "KNOWN_TESTS", known or {}), \
                    mock.patch.object(tt, "KNOWN_MODULES", {}), contextlib.redirect_stdout(out):
                return tt.limits(argparse.Namespace(numbers=f.name)), out.getvalue()

    def test_limits(self):
        self.assertEqual(self.run_limits({"S › a": 9.9})[0], 0)
        code, text = self.run_limits({"S › a": 10.1})
        self.assertEqual(code, 1)
        self.assertRegex(text, "^::error .*S › a: running it takes 10.1 s.*`Slow")
        # a machine half as fast, and one whose speed is not known
        for slow in (tt.REFERENCE_RATE / 2, None):
            self.assertEqual(self.run_limits({"S › a": 19}, rate=slow)[0], 0)
            self.assertEqual(self.run_limits({"S › a": 21}, rate=slow)[0], 1)
        # its own seconds and the limit they are held to
        self.assertIn("it takes 21.0 s of processor time, over the limit of 20 s",
                      self.run_limits({"S › a": 21}, rate=None)[1])
        # a module's steps count together
        code, text = self.run_limits({}, {"t/M.cmo": ["d", 11], "t/M.cmo.js": ["d", 20],
                                          "t/N.cmo": ["d", None]})
        self.assertEqual(code, 1)
        self.assertRegex(text, "^::error .*M: compiling it takes 31.0 s.*Split")
        # no module is over it for being compiled on a slow machine
        self.assertEqual(self.run_limits({}, {"t/M.cmo": ["d", 50]}, rate=tt.REFERENCE_RATE / 2)[0], 0)

    def test_exceptions(self):
        known = {"S › a": (12, "why")}
        self.assertEqual(self.run_limits({"S › a": 17}, known=known), (
            0, "No test and no module is over its limit.\n"))
        code, text = self.run_limits({"S › a": 19}, known=known)
        self.assertEqual(code, 1)
        self.assertRegex(text, "over the limit of 18 s.*raise the seconds of its entry")
        # the slack for an unknown speed makes no entry stale
        self.assertNotIn("::warning", self.run_limits({"S › a": 5}, known=known, rate=None)[1])
        for tests in ({"S › a": 2}, {"S › b": 2}):
            code, text = self.run_limits(tests, known=known)
            self.assertEqual(code, 0)
            self.assertRegex(text, "^::warning .*S › a no longer needs")


class Compare(unittest.TestCase):
    def test_new_tests_and_slower_ones(self):
        base = numbers({"a": 10, "b": 1, "gone": 2, "small": .1}, 200)
        head = numbers({"a": 16, "b": 1.1, "new": 9, "small": .3}, 220)
        run = tt.compare_numbers(base, head)[-1]
        self.assertEqual(run, {
            "label": "Running the quick tests", "baseSecs": 200, "headSecs": 220, "repeats": 1,
            "spreadPct": tt.SPREAD_PCT[tt.RUN], "newTestsSecs": 7,
            "slower": [{"name": "a", "baseSecs": 10, "headSecs": 16}]})
        self.assertTrue(tt.told(run))
        self.assertIn("10.0% more than on dev (200.0 s), +7.0 s from what is new or gone",
                      tt.sentence([run]))

    def test_slow_tests_that_are_new_or_got_slower(self):
        base = numbers({"slower": .3, "noise": .5, "was slow": 2, "small": .1, "gone": 3}, 100)
        head = numbers({"slower": .9, "noise": .7, "was slow": 2.9, "small": .4,
                        "new": 1.2, "new and small": .5, "new, just over": .7}, 100)
        self.assertEqual(tt.slow_tests([base], head), [
            {"name": "new", "secs": 1.2}, {"name": "slower", "secs": .9, "baseSecs": .3}])
        text = tt.summary(head, base, tt.compare_numbers(base, head), [base])
        self.assertIn("at most 0.5 s (test/README.md). New or slower ones clearly over that: "
                      "new 1.2 s (new); slower 0.9 s (dev 0.3 s)", text)
        self.assertIn("clearly over that: none", tt.summary(base, base, [], [base]))
        # at the speed of dev's machine, which is twice as fast
        slow = numbers({"new": .9, "slower": .9}, 200, rate=tt.REFERENCE_RATE / 2)
        self.assertEqual(tt.slow_tests([numbers({"slower": .3}, 100)], slow), [])
        # as slow as in some recent run of dev
        self.assertEqual(tt.slow_tests([base, numbers({"slower": .7, "new": .9}, 100)], head), [])
        # nothing to say what is new, and no more names than a finding can hold
        self.assertEqual(tt.slow_tests([], head), [])
        many = tt.slow_tests([base], numbers({f"t{i}": 1 + i for i in range(40)}, 100))
        self.assertEqual((len(many), many[0]["name"]), (tt.SLOW_TESTS_NAMED, "t39"))

    def test_the_check_run_names_the_slow_tests(self):
        base, head = numbers({"a": .3}, 100), numbers({"a": .3, "new": 1.2}, 101)
        sent = []

        def gh(path, *_, stdin=None):
            if stdin:
                sent.append(json.loads(stdin))
            return {"artifacts": [{"name": "test-times-k-h", "created_at": "1"}]}
        with mock.patch.object(tt, "gh", gh), mock.patch.object(tt, "download", lambda *_: head), \
                mock.patch.object(tt, "dev_commits", lambda *_: []), \
                mock.patch.object(tt, "stored", lambda *_: [base]), \
                mock.patch.dict(os.environ), contextlib.redirect_stdout(io.StringIO()):
            os.environ.pop("GITHUB_STEP_SUMMARY", None)
            tt.compare(argparse.Namespace(repo="r", run_id="1", dev="dev", check=True))
        data = json.loads(sent[0]["output"]["text"])
        self.assertEqual((data["version"], data["slowTestSecs"], data["slowTests"]),
                         (1, .5, [{"name": "new", "secs": 1.2}]))

    def test_a_slower_machine_is_no_difference(self):
        base, head = numbers({"a": 10}, 200, rate=4e9), numbers({"a": 15}, 300, rate=8e9 / 3)
        run = tt.compare_numbers(base, head)[-1]
        self.assertEqual((run["headSecs"], run["slower"]), (200, []))
        head["run"]["instructions"] = None
        run = tt.compare_numbers(base, head)[-1]
        self.assertEqual((run["headSecs"], run["spreadPct"]), (300, tt.UNCOUNTED_SPREAD_PCT))

    def test_unchanged_steps_tell_the_machine_s_speed(self):
        base = numbers({}, 1, {"A.cmo": ["1", 10], "B.cmo": ["1", 10], "C.cmo": ["1", 5],
                               "D.cmo": ["1", None]})
        head = numbers({}, 1, {"A.cmo": ["1", 20], "B.cmo": ["2", 34], "C.cmo": ["2", None],
                               "D.cmo": ["1", 8], "New.cmo": ["1", 2]})
        build = tt.compare_numbers(base, head)[0]
        self.assertEqual((build["baseSecs"], build["headSecs"], build["newTestsSecs"]), (29, 37, 1))
        self.assertEqual([(s["name"], s["headSecs"]) for s in build["slower"]], [("B", 17)])

    def test_a_base_whose_build_nobody_timed(self):
        base = numbers({}, 100, {"A.cmo": ["1", None]})
        head = numbers({}, 100, {"A.cmo": ["1", None], "New.cmo": ["1", 3]})
        parts = tt.compare_numbers(base, head)
        self.assertEqual([p["label"] for p in parts], [tt.RUN])
        self.assertIn("| Building the test program | 3.0 | 0.0 | | |", tt.summary(head, base, parts, [base]))

    def test_told_needs_twice_the_spread(self):
        p = {"baseSecs": 100, "headSecs": 106, "spreadPct": 1}
        self.assertTrue(tt.told(p))
        self.assertFalse(tt.told({**p, "headSecs": 105}))
        self.assertFalse(tt.told({**p, "spreadPct": 4}))

    def test_dev_commits_follow_first_parents(self):
        commits = [("m", ["d2", "side"]), ("side", ["d1"]), ("d2", ["d1"]), ("d1", [])]
        listed = [{"sha": c, "parents": [{"sha": p} for p in ps]} for c, ps in commits]
        for head, found in (("pr", ["m", "d2", "d1"]), ("m", ["d2", "d1"])):
            with mock.patch.object(tt, "gh", lambda path, *_: (
                    {"merge_base_commit": {"sha": "m"}} if "/compare/" in path else listed)):
                self.assertEqual(list(tt.dev_commits("r", "dev", head)), found)

    def test_dev_commits_go_on_past_a_page(self):
        def gh(path, *_):
            if "/compare/" in path:
                return {"merge_base_commit": {"sha": "99"}}
            first = int(path.split("sha=")[1].split("&")[0])
            return [{"sha": str(n), "parents": [{"sha": str(n - 1)}]} for n in range(first, first - 4, -1)]
        with mock.patch.object(tt, "gh", gh):
            self.assertEqual(list(tt.dev_commits("r", "dev", "pr")),
                             [str(99 - n) for n in range(tt.LOOK_BACK)])

    def test_stored_numbers_of_the_nearest_commit_that_fits(self):
        def artifact(sha, repo=1):
            return {"expired": False, "name": sha, "workflow_run": {
                "id": 1, "head_sha": sha, "repository_id": 1, "head_repository_id": repo}}
        by_sha = {"fork": [artifact("fork", repo=2)], "none": [], "failed": [artifact("failed")],
                  "good": [artifact("good")], "older": [artifact("older")]}
        data = {"failed": {**numbers({}, 4), "run": {"passed": False}}, "good": numbers({}, 5), "older": numbers({}, 6)}
        with mock.patch.object(tt, "gh", lambda path, *_: {
                "artifacts": by_sha[path.rsplit("-", 1)[1]]}), \
                mock.patch.object(tt, "download", lambda _, a: data[a["name"]]):
            found = tt.stored("r", by_sha, numbers({}, 5))
        self.assertEqual([d["run"]["secs"] for d in found], [5, 6])

    def test_summary(self):
        base, head = numbers({"S › a|b": 3}, 100), numbers({"S › a|b": 4}, 102)
        text = tt.summary(head, base, [tt.compare_numbers(base, head)[-1]], [base])
        self.assertIn("| Running the quick tests | 102.0 | 100.0 | +2.0% | +0.0 | 100.0 to 100.0 (1) |", text)
        self.assertIn(r"| S › a\|b | 4.0 | 3.0 |", text)
        self.assertNotIn("slower than on dev", text)
        self.assertIn("Not compared", tt.summary(head, None, [], []))

    def test_summary_lists_slower_tests_and_modules_first(self):
        ten = {f"S › slow{i}": 5.0 for i in range(10)}
        base = numbers({**ten, "S › grow": 1.0, "S › slight": 1.0}, 100,
                       {"A.cmo": ["1", 10.0], "M.cmo": ["1", 1.0]})
        head = numbers({**ten, "S › grow": 3.0, "S › slight": 1.4}, 102,
                       {"A.cmo": ["1", 10.0], "M.cmo": ["2", 3.0]})
        text = tt.summary(head, base, tt.compare_numbers(base, head), [base])
        self.assertIn("Tests slower than on dev: S › grow 1.0 s -> 3.0 s", text)
        self.assertIn("Modules to compile slower than on dev: M 1.0 s -> 3.0 s", text)
        self.assertLess(text.index("Tests slower than on dev:"), text.index("The slowest tests:"))
        self.assertLess(text.index("Modules to compile slower than on dev:"), text.index("The slowest tests:"))
        self.assertNotIn("S › slight", text)


if __name__ == "__main__":
    unittest.main()
