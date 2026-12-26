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


class Interfaces(unittest.TestCase):
    def test_same_uid_and_implicit_contract(self):
        path = "src/A.re"
        definition = dead.Occurrence(path, 1, 4, 1, 5, "x")
        decl = dead.Occurrence(path + "i", 1, 4, 1, 5, "x")
        for signature, occs, expected in [
            ("let x: int;", {definition, decl}, []),
            ("include S;", {definition}, ["private-or-contract"]),
        ]:
            with self.subTest(signature=signature):
                analyzer = dead.Analyzer({"A.1": occs}, {"A": [path]})
                analyzer._src = {path: ["let x = 1;"], path + "i": [signature]}
                analyzer._contracted = set()
                rows, _ = analyzer.run()
                self.assertEqual([(r["kind"], r["sup"]) for r in rows], [("DEAD", expected)])

    def test_export_classification_across_indexes(self):
        # The public uid can differ from the implementation uid. Adding the
        # signature alone must not change the result for any set of clients.
        for ext, decl in [("re", "let x: int;"), ("ml", "val x: int")]:
            for client, expected in [
                (None, ["DEAD"]),
                ("test/Law.re", ["TEST-ONLY"]),
                ("src/B.re", []),
                ("src/CLI/Cli.re", []),
                ("bench/perf_work.re", []),
            ]:
                with self.subTest(ext=ext, client=client):
                    path = "src/A." + ext
                    owner = f"""2 uids:
{{uid: A.7; locs: "x": File "{path}", line 1, characters 4-5
 uid: [intf]A.1; locs: "x": File "{path}i", line 1, characters 4-5
}}, 0 approx shapes: {{}}, and shapes for CUS .
and related uids:{{([intf]A.1
                    A.7)}}
"""
                    dumps = [mock.Mock(stdout=owner)]
                    sources = {path: ["let x = 1"], path + "i": [decl]}
                    if client:
                        sources[client] = ["let y = A.x"]
                        dumps.append(mock.Mock(stdout=f"""1 uids:
{{uid: [intf]A.1; locs: "A.x": File "{client}", line 1, characters 8-11
}}, 0 approx shapes: {{}}, and shapes for CUS .
and related uids:{{}}
"""))
                    with mock.patch.object(dead.subprocess, "run", side_effect=dumps):
                        occ = dead.load_occurrences(range(len(dumps)))
                    analyzer = dead.Analyzer(occ, {"A": [path]})
                    analyzer._src = sources
                    analyzer._contracted = set()
                    rows, _ = analyzer.run()
                    self.assertEqual([r["kind"] for r in rows if not r["sup"]], expected)

    def test_a_value_a_functor_requires_is_a_contract(self):
        # `Make(A)` relates A's declaration to the functor's signature. In A's
        # own library that is one group of three; in another library it is a
        # second pair, in that library's index.
        pair = "([intf]A.1 A.7)"
        for related, expected in [
            ([pair], []),
            (["([intf]A.1 A.7 S.0)"], ["private-or-contract"]),
            ([pair, "(S.0 [intf]A.1)"], ["private-or-contract"]),
            (["(S.0 [intf]A.1)", pair], ["private-or-contract"]),
        ]:
            with self.subTest(related=related):
                path = "src/A.re"
                locs = f"""{{uid: A.7; locs: "x": File "{path}", line 1, characters 4-5
 uid: [intf]A.1; locs: "x": File "{path}i", line 1, characters 4-5
}}, 0 approx shapes: {{}}, and shapes for CUS ."""
                dumps = [
                    mock.Mock(stdout=f"2 uids:\n{locs}\nand related uids:{{{groups}}}\n")
                    for groups in related
                ]
                with mock.patch.object(dead.subprocess, "run", side_effect=dumps):
                    occ = dead.load_occurrences(range(len(dumps)))
                analyzer = dead.Analyzer(occ, {"A": [path]})
                analyzer._src = {path: ["let x = 1;"], path + "i": ["let x: int;"]}
                analyzer._contracted = set()
                rows, _ = analyzer.run()
                self.assertEqual([(r["kind"], r["sup"]) for r in rows], [("DEAD", expected)])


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
