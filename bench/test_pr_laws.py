"""Offline tests of the random law check and its hand-off to Extended Tests."""

import contextlib
import io
from pathlib import Path
import shlex
import sys
import tempfile
import unittest
from unittest.mock import Mock, patch

sys.path.insert(0, str(Path(__file__).resolve().parent))
import pr_laws as laws  # noqa: E402


LAW = ("HazelTests.A", "a law's name")
OTHER = ("HazelTests.B", LAW[1])
FAIL = {LAW: "let x = 1 in x"}
PASS = {LAW: None}


class Check(unittest.TestCase):
    def run_check(self, head, replies, stacked=False, build=None):
        build = build or Mock(side_effect=lambda sha: sha)
        replay = Mock(side_effect=replies)
        with tempfile.TemporaryDirectory() as tmp, contextlib.chdir(tmp):
            with contextlib.redirect_stdout(io.StringIO()), patch.dict(
                    "os.environ", GITHUB_STEP_SUMMARY="summary", GITHUB_OUTPUT="output"):
                ok = laws.compare(123, head, "parent" if stacked else "dev", "dev", build, replay)
            xml = Path("old-laws.xml")
            self.old = xml.read_text() if xml.exists() else ""
            self.summary = Path("summary").read_text()
        self.calls = [call.args for call in replay.call_args_list]
        return ok

    def test_no_rebuild_after_a_pass(self):
        build = Mock()
        self.assertTrue(self.run_check(PASS, [], build=build))
        build.assert_not_called()
        self.assertIn("seed 123", self.summary)

    def test_new_regression_and_new_law(self):
        for base, reason in [(PASS, "passes on"), ({}, "new to")]:
            self.assertFalse(self.run_check(FAIL, [base]))
            self.assertIn(reason, self.summary)
            self.assertIn(FAIL[LAW], self.summary)
            self.assertEqual(self.old, "")
            self.assertEqual(self.calls, [("dev", 123, LAW)])
            line = next(s for s in self.summary.splitlines() if s.startswith("QCHECK_SEED"))
            self.assertEqual(shlex.split(line), ["QCHECK_SEED=123",
                             "HAZEL_TEST_LAWS=HazelTests.A :: a law's name", "./run_tests", "test"])

    def test_mixed_failures_only_file_the_dev_result(self):
        build = Mock(return_value="dev")
        self.assertFalse(self.run_check({**FAIL, OTHER: "new"}, [{LAW: "old"}, {}], build=build))
        build.assert_called_once_with("dev")
        self.assertIn("old", self.old)
        self.assertNotIn("new", self.old)
        self.assertIn("old fault", self.summary)

    def test_old_fault_including_on_a_stack(self):
        self.assertTrue(self.run_check(FAIL, [FAIL]))
        self.assertTrue(self.run_check(FAIL, [FAIL, FAIL], stacked=True))
        self.assertEqual(self.calls, [("parent", 123, LAW), ("dev", 123, LAW)])
        self.assertIn(FAIL[LAW], self.old)

    def test_inherited_from_parent_only(self):
        for dev in [PASS, {}]:
            self.assertTrue(self.run_check(FAIL, [FAIL, dev], stacked=True))
            self.assertIn("base branch already fails", self.summary)
            self.assertEqual(self.old, "")

    def test_stack_failure_on_head_alone_stops_at_parent(self):
        for parent in [PASS, {}]:
            self.assertFalse(self.run_check(FAIL, [parent], stacked=True))
            self.assertEqual(self.calls, [("parent", 123, LAW)])

    def test_infrastructure_failure_is_explained(self):
        for message in ["the build failed", "the merge base is missing"]:
            self.assertFalse(self.run_check(FAIL, [], build=Mock(side_effect=laws.Incomplete(message))))
            self.assertIn(message, self.summary)
            self.assertEqual(self.old, "")
        self.assertFalse(self.run_check(FAIL, [FAIL, laws.Incomplete("timed out")], stacked=True))
        self.assertIn("compare with dev because timed out", self.summary)

    def test_use_event_shas_before_dev_moves(self):
        with patch("test_times.merge_base", side_effect=["fork", "parent", "common"]) as base:
            self.assertEqual(laws.plan("repo", "tip", "event", False), ("fork", "fork"))
            base.assert_called_once_with("repo", "event", "tip")
            self.assertEqual(laws.plan("repo", "tip", "stack", True), ("parent", "common"))
            base.assert_called_with("repo", "dev", "parent")


class Reports(unittest.TestCase):
    def read(self, body, status=1):
        with tempfile.TemporaryDirectory() as tmp:
            path = Path(tmp) / "report.xml"
            path.write_text('<testsuites><testsuite tests="1" errors="1" failures="0">'
                            + body + '</testsuite></testsuites>')
            return laws.report(path, status)

    def test_error_body_is_the_counterexample(self):
        cases = self.read('<testcase classname="HazelTests.A" name="a law&amp;b">'
                          '<error message="test crashed">x &lt; y\n(after 3 shrink steps)</error>'
                          '</testcase>')
        self.assertEqual(cases[("HazelTests.A", "a law&b")], "x < y\n(after 3 shrink steps)")

    def test_bad_reports_are_never_old_faults(self):
        for case in ["", "<testcase>", '<testcase name="x" classname="run_node.sh"/>',
                     '<testcase name="x" classname="group"><skipped/></testcase>',
                     '<testcase name="x" classname="group"/>']:
            with self.assertRaises(laws.Incomplete):
                self.read(case)

    def test_only_an_explicit_absence_means_a_new_law(self):
        def missing(args, *, env, stdout, **kwargs):
            self.assertEqual(env["QCHECK_SEED"], "123")
            self.assertEqual(env["HAZEL_TEST_LAWS"], " :: ".join(LAW))
            stdout.write("No such law: " + env["HAZEL_TEST_LAWS"] + "\n")
            return Mock(returncode=3)

        with contextlib.redirect_stdout(io.StringIO()), patch("subprocess.run", side_effect=missing):
            self.assertEqual(laws.run_laws(Path("."), 123, LAW), {})
        with patch("subprocess.run", return_value=Mock(returncode=3)):
            with self.assertRaisesRegex(laws.Incomplete, "no complete report"):
                laws.run_laws(Path("."), 123, LAW)

    def test_timeout_cannot_be_a_pass_or_a_missing_law(self):
        with patch("subprocess.run", return_value=Mock(returncode=124)):
            with self.assertRaisesRegex(laws.Incomplete, "timed out"):
                laws.run_laws(Path("."), 7, LAW)
