"""Run with python3 scripts/test_changed_lines.py. No Hazel build needed."""

import argparse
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
        skipped = {}
        with patch.object(review, "changed_hunks", return_value=hunks):
            self.assertEqual(review.changes("base", "head", [], skipped), {regular: [(1, 1)]})
            self.assertEqual(set(skipped), set(paths[1:]))

    # A commented example cannot select a file or hide a real PPX list.
    def test_comment_only_dune_is_reported_and_review_continues(self):
        with tempfile.TemporaryDirectory() as folder:
            root = Path(folder)
            example = '; (preprocess (pps example))\n'
            (root / "dune").write_text(example + '(library (name plugin))\n')
            lib = root / "lib"
            lib.mkdir()
            dune = lib / "dune"
            dune.write_text(example + '(library (name lib) (preprocess (pps real)))\n')
            plugin, source = str(root / "plugin.ml"), str(lib / "lib.ml")
            Path(source).write_text("let x = 1\n")
            args = argparse.Namespace(base="a", head="b", only=[], cap=4, seed=42)
            hunks = {path: [(1, 1)] for path in (plugin, source)}
            with patch.object(review, "changed_hunks", return_value=hunks), \
                 patch.object(review, "git", return_value="a\0b\0unspecified"), \
                 patch.object(review, "run"), patch.object(review, "build") as build:
                report = review.review(args, Path.cwd())
            build.assert_called_once_with({source: [(1, 1)]}, args.seed)
            self.assertIn(plugin, report["skipped_files"])
            self.assertIn(source, report["skipped_files"])  # No manifest after the build.
            with patch("sys.stdout", new_callable=io.StringIO) as out:
                review.summarize(dict(report, wall_minutes=0))
            self.assertIn(plugin, out.getvalue())
            review.instrument_dune(dune, args.seed)
            self.assertTrue(dune.read_text().startswith(example))
            self.assertIn("(pps real mutaml", dune.read_text())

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

    # An abort belongs to the edit only when its activation was recorded.
    def test_aborted_edit(self):
        with tempfile.TemporaryDirectory() as folder:
            hits = Path(folder) / "edit.hits"
            log = Path(folder) / "edit.log"
            log.write_text("Fatal error: exception Exit\n")
            active = hits.with_suffix(".hits.active")
            for code, rows in [(134, ""), (-6, ""), (2, "ok\t7\tm\n")]:
                with self.subTest(code=code):
                    hits.write_text(rows)
                    active.write_text("other")
                    with self.assertRaisesRegex(RuntimeError, "never activated"):
                        review.score("edit", "m", code, log, hits, 1)
                    with self.assertRaisesRegex(RuntimeError, "invalid run"):
                        review.score("control", None, code, log, hits, 1)
                    active.write_text("m")
                    status, exit_code, _ = review.score("edit", "m", code, log, hits, 1)
                    self.assertEqual((status, exit_code), ("aborted", code))

    # The startup marker alone cannot make a passing replay a survivor.
    def test_survival_requires_a_hit_in_a_replayed_case(self):
        with tempfile.TemporaryDirectory() as folder:
            hits = Path(folder) / "edit.hits"
            hits.with_suffix(".hits.active").write_text("m")
            log = Path(folder) / "edit.log"
            log.write_text("")
            for ids, expected in [("", "not_reached"), ("\tmm", "not_reached"),
                                  ("\tother\tm", "unnoticed")]:
                hits.write_text(f"ok\t7\nok\t2{ids}\n")
                status, rows, _ = review.score("edit", "m", 0, log, hits, 1)
                self.assertEqual(status, expected)
                review.check_plan([7, 2], rows, "m")

    # Only a failing quick case earns a catch, even if other edits stop the process.
    def test_only_quick_failures_count(self):
        edits = [dict(id=s, status=s, file="f", line=1, cases=[], before="x", after="y")
                 for s in ("noticed", "startup", "hung", "aborted", "not_reached")]
        report = dict(edits=edits, generated=6, wall_minutes=1, skipped_files={})
        with patch("sys.stdout", new_callable=io.StringIO):
            review.summarize(report)
        self.assertEqual(report["counts"]["noticed"], 1)
        self.assertEqual(report["counts"]["left_out"], 1)
        self.assertEqual(report["counts"]["aborted"], 1)
        self.assertEqual(report["counts"]["tried"], 4)


if __name__ == "__main__":
    unittest.main()
