#!/usr/bin/env python3
"""Tests for bench/perf-compare.sh's builds, with stand-ins for dune, opam and
the report, so that nothing is compiled or measured. Standard library only:

  python3 -m unittest discover -s bench -p 'test_*.py'
"""

import os
from pathlib import Path
import shutil
import subprocess
import tempfile
import unittest

SCRIPT = Path(__file__).resolve().parent / "perf-compare.sh"
TARGETS = ["perf_work", "perf_incr", "hazel_bench"]

# Like dune 3.25, this one never remakes a bundle that _build/.db records as
# built, even if the file is gone.
FAKE_DUNE = """#!/usr/bin/env bash
set -eu
root="$3" target="${6#./}"
mkdir -p "$root/_build/default/bench"
if ! grep -qx "$target" "$root/_build/.db" 2>/dev/null; then
  echo built >"$root/_build/default/$target"
  echo "$target" >>"$root/_build/.db"
fi
"""

# `opam exec` could pick another switch than the active one.
FAKE_OPAM = """#!/bin/sh
echo "opam was called: $*" >&2
exit 1
"""


def executable(path, text):
    path.write_text(text)
    path.chmod(0o755)


class PerfCompare(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        root = Path(tmp.name)
        self.head, base = root / "head", root / "base"
        self.base = base
        (self.head / "bench").mkdir(parents=True)
        (self.head / "src/hzt").mkdir(parents=True)
        base.mkdir()
        shutil.copy(SCRIPT, self.head / "bench")
        for name in ["dune", "editorWork.re", "editorWork.rei", "sameResults.re",
                     "sameResults.rei", "perf_work.re", "perf_incr.re", "hazel_bench.re"]:
            (self.head / "bench" / name).write_text("")
        for name in ["dune", "HztText.re", "HztText.rei", "TutorialSections.re",
                     "TutorialSections.rei"]:
            (self.head / "src/hzt" / name).write_text("head")
        prefix, tools = root / "switch", root / "tools"
        (prefix / "bin").mkdir(parents=True)
        tools.mkdir()
        executable(prefix / "bin" / "dune", FAKE_DUNE)
        executable(tools / "opam", FAKE_OPAM)
        executable(tools / "python3", '#!/bin/sh\nif [ "$1" = -c ]; then exit 1; fi\n')
        self.env = dict(os.environ, OPAM_SWITCH_PREFIX=str(prefix), CI="1",
                        PATH=os.pathsep.join([str(prefix / "bin"), str(tools),
                                              os.environ["PATH"]]))

    def compare(self):
        result = subprocess.run(
            ["bash", str(self.head / "bench/perf-compare.sh"), str(self.base)],
            env=self.env, capture_output=True, text=True, timeout=60)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertNotIn("did not build", result.stderr)
        for side in ["base", "head"]:
            for target in TARGETS:
                bundle = self.head / "_perf/report/bundles" / side / f"{target}.bc.js"
                self.assertTrue(bundle.is_file(), f"{side} {target}")

    def test_time_checks_usage_before_load(self):
        for args, status in (([], 2), (["--bogus", self.base], 2), ([self.base], 1)):
            run = subprocess.run(["bash", self.head / "bench/perf-compare.sh", "--time", *args],
                                 env=self.env, capture_output=True)
            self.assertEqual(run.returncode, status, run.stderr)

    def test_runs_again_in_the_same_checkout(self):
        for _ in range(3):
            self.compare()

    def test_lesson_reader_goes_into_the_base_and_out_again(self):
        seen = self.base.parent / "seen"
        dune = self.base.parent / "switch/bin/dune"
        executable(dune, FAKE_DUNE + f'ls "$root/src/hzt" >>"{seen}"\n')
        own = self.base / "src/hzt/HztText.re"
        self.compare()
        self.assertIn("TutorialSections.re\n", seen.read_text())
        self.assertFalse(own.parent.exists())
        own.parent.mkdir(parents=True)
        own.write_text("base")
        self.compare()
        self.assertEqual([own], list(own.parent.iterdir()))
        self.assertEqual("base", own.read_text())

    def test_a_head_from_before_the_lesson_reader(self):
        shutil.rmtree(self.head / "src/hzt")
        self.compare()

    def test_reports_a_deleted_bundle(self):
        self.compare()
        (self.head / "_build/default/bench/perf_incr.bc.js").unlink()
        result = subprocess.run(
            ["bash", str(self.head / "bench/perf-compare.sh"), str(self.base)],
            env=self.env, capture_output=True, text=True, timeout=60)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("bench/perf_incr.bc.js did not build on the head:", result.stderr)
        self.assertNotIn("cp:", result.stderr)
        self.assertTrue(
            (self.head / "_perf/report/bundles/head/perf_work.bc.js").is_file()
        )


if __name__ == "__main__":
    unittest.main()
