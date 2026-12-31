"""Run with python3 scripts/test_changed_lines.py. No Hazel build needed."""

import io
from pathlib import Path
import subprocess
import tempfile
import unittest
from unittest.mock import patch

import changed_lines as review
import coverage_diff


class Review(unittest.TestCase):
    # Lines in the unchanged gap or removed from the file cannot be targets.
    def test_only_new_side_spans(self):
        diff = """diff --git a/src/Old.re b/src/New.re
rename from src/Old.re
rename to src/New.re
--- a/src/Old.re
+++ b/src/New.re
@@ -2 +2 @@
-old
+++ b/not-a-header
@@ -5,0 +6,2 @@
+new
+new
@@ -9 +10,0 @@
-gone
"""
        with patch.object(subprocess, "check_output", return_value=diff):
            self.assertEqual(coverage_diff.changed_hunks("base", "head"),
                             {"src/New.re": [(2, 1), (6, 2)]})
            self.assertEqual(coverage_diff.changed_lines("base"), {"src/New.re": {2, 6, 7}})

    def test_only_direct_ppx_inputs(self):
        regular = "src/util/JsUtil.re"
        paths = [regular, "src/web/util/CoverageHook.enabled.re",
                 "src/ppx_fuse_fun/ppx_fuse_fun.ml"]
        hunks = {path: [(1, 1)] for path in paths}
        with patch.object(review, "changed_hunks", return_value=hunks), \
             patch("sys.stderr", new_callable=io.StringIO) as log:
            self.assertEqual(review.changes("base", "head", []), {regular: [(1, 1)]})
            for path in paths[1:]:
                self.assertIn(path, log.getvalue())

    # A larger budget keeps earlier picks and reaches each file before revisiting one.
    def test_balanced_sample(self):
        edits = [dict(file=f, hunk=h, id=i)
                 for f in "abc" for h in range(2) for i in range(3)]
        for seed in range(10):
            picks = review.sample(edits, 6, seed)
            self.assertEqual(review.sample(edits, 3, seed), picks[:3])
            self.assertEqual({e["file"] for e in picks[:3]}, set("abc"))
            self.assertEqual(len({(e["file"], e["hunk"]) for e in picks}), 6)

    # A timeout before the selected edit ran proves nothing about the tests.
    def test_timeout_requires_activation(self):
        with patch.object(review, "Path") as path, patch.object(subprocess, "run") as run:
            run.side_effect = subprocess.TimeoutExpired("node", 1)
            path.return_value.exists.return_value = False
            path.return_value.read_text.return_value = ""
            with self.assertRaisesRegex(RuntimeError, "never activated"):
                review.invoke("edit", mutant="m", timeout=1)

    # A failure may end a replay early, but only at the next scheduled case.
    def test_failure_preserves_case_order(self):
        plan = (7, 2, 4)
        review.check_plan(plan, [("ok", "7"), ("fail", "2")], "correct")
        for rows in [[("ok", "7")], [("fail", "2")], [("skip", "7"), ("fail", "2")]]:
            with self.assertRaises(ValueError):
                review.check_plan(plan, rows, "incomplete")

    def test_activated_outcomes(self):
        with tempfile.TemporaryDirectory() as folder:
            hits = Path(folder) / "edit.hits"
            log = Path(folder) / "edit.log"
            hits.with_suffix(".hits.active").write_text("m")

            def status(code, rows="", output=""):
                hits.write_text(rows)
                log.write_text(output)
                return review.score("edit", "m", code, log, hits, 1)[0]

            self.assertEqual(status(None), "hung")
            self.assertEqual(status(0, "ok\t7\tm\n"), "unnoticed")
            self.assertEqual(status(1, "fail\t7\n"), "noticed")
            for prefix in ("Fatal error: exception", "Uncaught exception:"):
                self.assertEqual(status(2, output=prefix + " Exit\n"), "startup")
            with self.assertRaisesRegex(RuntimeError, "invalid run"):
                status(1, "ok\t7\tm\n")

    # Only a failing quick case earns a catch, even if other edits stop the process.
    def test_only_quick_failures_count(self):
        edits = [dict(id=s, status=s, file="f", line=1, cases=[], before="x", after="y")
                 for s in ("noticed", "startup", "hung", "not_reached")]
        report = dict(edits=edits, generated=5, wall_minutes=1)
        with patch("sys.stdout", new_callable=io.StringIO):
            review.summarize(report)
        self.assertEqual(report["counts"]["noticed"], 1)
        self.assertEqual(report["counts"]["left_out"], 1)
        self.assertEqual(report["counts"]["tried"], 3)


if __name__ == "__main__":
    unittest.main()
