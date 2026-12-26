#!/usr/bin/env python3
"""Run with python3 scripts/test_find_dead_code.py. No build required."""

import contextlib
import io
import os
import sys
import unittest
from unittest import mock

sys.path.insert(0, os.path.dirname(os.path.abspath(__file__)))
import find_dead_code as dead  # noqa: E402


def load(locations):
    dump = f"""2 uids:
{{uid: A.0; locs: "arg": File "_none_", line 1
 uid: A.1; locs: {locations}
 }}, 0 approx shapes: {{}}, and shapes for CUS .
and related uids:{{([intf]A.1
                    A.1)}}
"""
    with mock.patch.object(dead.subprocess, "run", return_value=mock.Mock(stdout=dump)):
        return dead.load_occurrences(["example.ocaml-index"])


class Locations(unittest.TestCase):
    def test_wrapping_a_qualified_use_preserves_the_result(self):
        for directory, expected in [("src", []), ("test", ["TEST-ONLY"])]:
            path = f"{directory}/B.re"
            for source, position in [
                ("let y = A.x;", "line 1, characters 8-11"),
                ("let y = A.\n  x;", "lines 1-2, characters 8-3"),
            ]:
                with self.subTest(path=path, source=source):
                    occ = load(
                        f'"A.x": File "{path}", {position};\n'
                        '  "x": File "src/A.re", line 1, characters 4-5'
                    )
                    analyzer = dead.Analyzer(occ, {"A": ["src/A.re"]})
                    analyzer._src = {"src/A.re": ["let x = 1;"], path: source.splitlines()}
                    analyzer._contracted = set()
                    rows, _ = analyzer.run()
                    self.assertEqual([r["kind"] for r in rows], expected)

    def test_multiline_ghost_is_not_a_use(self):
        # Taking both columns on line 2 would read exactly "x".
        occ = load(
            '"x": File "src/A.re", line 1, characters 4-5;\n'
            '  "x": File "src/A.re", lines 2-3, characters 0-1'
        )
        analyzer = dead.Analyzer(occ, {"A": ["src/A.re"]})
        analyzer._src = {"src/A.re": ["let x = 1;", "xtra(", ");"]}
        analyzer._contracted = set()
        rows, _ = analyzer.run()
        self.assertEqual([r["kind"] for r in rows], ["DEAD"])

    def test_unknown_location_even_on_uid_line(self):
        for prefix in ["", '\n  ', '"x": File "src/A.re", line 1, characters 4-5;\n  ']:
            with self.subTest(prefix=prefix), contextlib.redirect_stderr(io.StringIO()) as err:
                with self.assertRaises(SystemExit) as error:
                    load(prefix + '"x": File "src/A.re", rows 1-2, characters 4-5')
                self.assertEqual(error.exception.code, 2)
                self.assertIn("ocaml-index dump format changed", err.getvalue())


class Suppressions(unittest.TestCase):
    def test_only_the_blank_exercise_templates_are_suppressed(self):
        for module, expected in [
            ("BlankCodeExercise", ["exercise-template"]),
            ("BlankDerivationExercise", ["exercise-template"]),
            ("BlankTheoremExercise", ["exercise-template"]),
            ("Ex_Example", []),
        ]:
            with self.subTest(module=module):
                path = f"src/web/exercises/examples/{module}.ml"
                occ = {module + ".0": {dead.Occurrence(path, 1, 4, 1, 12, "exercise")}}
                analyzer = dead.Analyzer(occ, {module: [path]})
                analyzer._src = {path: ["let exercise = 1"]}
                analyzer._contracted = set()
                rows, _ = analyzer.run()
                self.assertEqual([r["sup"] for r in rows], [expected])


if __name__ == "__main__":
    unittest.main()
