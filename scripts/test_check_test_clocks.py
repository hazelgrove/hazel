#!/usr/bin/env python3
"""Run with python3 scripts/test_check_test_clocks.py. No build required."""

import contextlib
import io
import os
import sys
import tempfile
import unittest
from pathlib import Path

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import check_test_clocks as checker  # noqa: E402


class CheckTestClocks(unittest.TestCase):
    def run_on_tree(self, files: dict[str, str]) -> tuple[int, str]:
        with tempfile.TemporaryDirectory() as tmp:
            root = Path(tmp)
            test_dir = root / "test"
            test_dir.mkdir()
            for rel, content in files.items():
                path = root / rel
                path.parent.mkdir(parents=True, exist_ok=True)
                path.write_text(content, encoding="utf-8")
            stderr = io.StringIO()
            with contextlib.redirect_stderr(stderr):
                code = checker.main([str(test_dir)])
            return code, stderr.getvalue()

    def test_rejects_direct_clocks(self):
        cases = [
            ("test/Probe.re", "let t = Stdlib.Sys.time();"),
            ("test/Probe.re", "let t = Unix.gettimeofday();"),
            ("test/Probe.re", "let t = TimeUtil.timed(() => 1);"),
            ("test/Probe.re", "let t = JsUtil.precise_timestamp();"),
            ("test/Probe.js", "const t = performance.now();"),
            ("test/Probe.js", "const t = process.hrtime.bigint();"),
        ]
        for rel, src in cases:
            with self.subTest(rel=rel, src=src):
                code, err = self.run_on_tree({rel: src})
                self.assertEqual(code, 1, err)
                self.assertIn(f"{rel}:1:", err)

    def test_rejects_date_construction(self):
        cases = [
            ("test/Probe.js", "const t = new Date().getTime();"),
            ("test/Probe.js", "const t = new Date();"),
            ("test/Probe.js", "const t = Date.now();"),
            ("test/Probe.re", "let d = new%js Js.date_now;"),
        ]
        for rel, src in cases:
            with self.subTest(rel=rel, src=src):
                code, err = self.run_on_tree({rel: src})
                self.assertEqual(code, 1, err)
                self.assertIn(f"{rel}:1:", err)

    def test_rejects_cpu_usage(self):
        cases = [
            ("test/Probe.js", "const u = process.cpuUsage();"),
            ("test/Probe.js", "const u = process.resourceUsage();"),
            (
                "test/Probe.re",
                'let u = Unsafe.meth_call(Unsafe.pure_js_expr("process"), "cpuUsage", [||]);',
            ),
        ]
        for rel, src in cases:
            with self.subTest(rel=rel, src=src):
                code, err = self.run_on_tree({rel: src})
                self.assertEqual(code, 1, err)
                self.assertIn(f"{rel}:1:", err)

    def test_rejects_timed_waits(self):
        cases = [
            ("test/Probe.js", "setTimeout(expire, 1000);"),
            ("test/Probe.js", "setInterval(poll, 50);"),
            ("test/Probe.js", "Atomics.wait(a, 0, 0, 10);"),
            ("test/Probe.js", "Atomics.waitAsync(a, 0, 0, 10);"),
            ("test/Probe.re", "Unix.sleep(1);"),
            ("test/Probe.re", "Unix.sleepf(0.05);"),
            ("test/Probe.ml", "let () = Core_unix.sleep 1"),
            ("test/Probe.re", "Time_ns.pause(span);"),
            ("test/Probe.ml", "let () = Thread.delay 0.1"),
        ]
        for rel, src in cases:
            with self.subTest(rel=rel, src=src):
                code, err = self.run_on_tree({rel: src})
                self.assertEqual(code, 1, err)
                self.assertIn(f"{rel}:1:", err)

    def test_ignores_comments_and_preserves_line_numbers(self):
        accepted = [
            ("test/Probe.js", "/* performance.now() */"),
            ("test/Probe.js", "// new Date().getTime()\nconst x = 1;"),
            ("test/Probe.re", "/* outer /* Sys.time() */ setTimeout(f, 1) */"),
            ("test/Probe.ml", "(* outer (* Unix.gettimeofday () *) Sys.time () *)"),
            ("test/Probe.re", "let q = '\"'; /* performance.now() */"),
        ]
        for rel, src in accepted:
            with self.subTest(accepted=rel, src=src):
                code, err = self.run_on_tree({rel: src})
                self.assertEqual(code, 0, err)

        # A comment before a real call must not shift its reported line number,
        # and // inside a string must not hide code after the string.
        code, err = self.run_on_tree({
            "test/Probe.js": (
                "/* line 1\n"
                "   performance.now()\n"
                "*/\n"
                "const u = 'http://example.com'; const t = new Date().getTime();\n"
            )
        })
        self.assertEqual(code, 1)
        self.assertIn("test/Probe.js:4:", err)

    def test_scoped_exceptions_for_diagnostics_and_fakes(self):
        # Allowed diagnostic/fake lines pass.
        code, err = self.run_on_tree({
            "test/SuiteRunner.re": (
                'let u = Unsafe.meth_call(Unsafe.pure_js_expr("process"), "cpuUsage", [||]);\n'
            ),
            "test/merge_junit.js": (
                'const a = ` timestamp="${new Date().toISOString().slice(0, 19)}"`;\n'
            ),
            "test/Test_LoadTimeline.re": (
                "let page = {|\n"
                "  var setInterval = function (f) { ticks.push(f); };\n"
                "  var setTimeout = function (f) { timeouts.push(f); };\n"
                "|};\n"
            ),
        })
        self.assertEqual(code, 0, err)

        # Other clock/wait uses in those exact same files are still rejected.
        rejected_in_excepted = [
            ("test/SuiteRunner.re", "let t = Stdlib.Sys.time();\n"),
            ("test/merge_junit.js", "const t = new Date().getTime();\n"),
            ("test/Test_LoadTimeline.re", "let s = {| setTimeout(expire, 1000); |};\n"),
        ]
        for rel, src in rejected_in_excepted:
            with self.subTest(rel=rel, src=src):
                code, err = self.run_on_tree({rel: src})
                self.assertEqual(code, 1, err)
                self.assertIn(f"{rel}:1:", err)

    def test_repo_test_tree_passes(self):
        repo_test = Path(__file__).resolve().parent.parent / "test"
        self.assertEqual(checker.check_tree(repo_test), [])


if __name__ == "__main__":
    unittest.main()
