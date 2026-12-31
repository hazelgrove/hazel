#!/usr/bin/env python3
"""Run with python3 scripts/test_find_dead_code.py. No build required."""

import contextlib
import io
import json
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
    @staticmethod
    def owner_dump(path, related="([intf]A.1\n                    A.7)"):
        return mock.Mock(stdout=f"""2 uids:
{{uid: A.7; locs: "x": File "{path}", line 1, characters 4-5
 uid: [intf]A.1; locs: "x": File "{path}i", line 1, characters 4-5
}}, 0 approx shapes: {{}}, and shapes for CUS .
and related uids:{{{related}}}
""")

    def test_signature_contract_survives_splitting_the_indexes(self):
        # Make(A) or (module A : S) relates a signature to A's export.
        # Only the owner has the definition and declaration locations.
        path = "src/A.re"
        owner = self.owner_dump(path)
        client = mock.Mock(stdout="""0 uids:
{}, 0 approx shapes: {}, and shapes for CUS .
and related uids:{(Client.0 [intf]A.1)}
""")
        same_library = self.owner_dump(path, "([intf]A.1 A.7 Client.0)")
        for case, dumps, expected in [
            ("same library", [same_library], ["private-or-contract"]),
            ("owner first", [owner, client], ["private-or-contract"]),
            ("client first", [client, owner], ["private-or-contract"]),
            ("repeated pair", [owner, owner], []),
        ]:
            with self.subTest(case=case):
                with mock.patch.object(dead.subprocess, "run", side_effect=dumps):
                    occ = dead.load_occurrences(range(len(dumps)))
                analyzer = dead.Analyzer(occ, {"A": [path]})
                analyzer._src = {path: ["let x = 1;"], path + "i": ["let x: int;"]}
                analyzer._contracted = set()
                rows, _ = analyzer.run()
                self.assertEqual([r["sup"] for r in rows], [expected])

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
                    dumps = [self.owner_dump(path)]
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


class Bindings(unittest.TestCase):
    def test_a_wrapped_type_does_not_hide_the_binding(self):
        for source, expected in [
            (["let x: int = 1;"], ["DEAD"]),
            (["let x:", "  (~a: int=?) => int =", "  f;"], ["DEAD"]),
            (["let x", "    : int =", "  1;"], ["DEAD"]),
            (["let x: int;", "let y = 1;"], []),
            (["let x:", "  (~a: int=?) => int;", "let y = 1;"], []),
        ]:
            with self.subTest(source=source):
                occ = {"A.1": {dead.Occurrence("src/A.re", 1, 4, 1, 5, "x")}}
                analyzer = dead.Analyzer(occ, {"A": ["src/A.re"]})
                analyzer._src = {"src/A.re": source}
                analyzer._contracted = set()
                rows, _ = analyzer.run()
                self.assertEqual([r["kind"] for r in rows], expected)


class Marks(unittest.TestCase):
    def test_nested_bindings(self):
        path = "src/haz3lcore/projectors/implementations/ProbeProj.re"
        analyzer = dead.Analyzer({
            "ProbeProj.1": {dead.Occurrence(path, 2, 6, 2, 9, "str")},
            "ProbeProj.2": {dead.Occurrence(path, 4, 8, 4, 11, "str")},
        }, {"ProbeProj": [path]})
        analyzer._src = {path + "i": None, path: [
            "module Debug = {", "  let str = 1;", "  module Inner = {",
            "    let str = 2;", "  };", "};",
        ]}
        analyzer._contracted = set()
        rows, _ = analyzer.run()
        self.assertFalse(dead.apply_marks(rows, [(path, 2, "str", "keep")]))
        self.assertEqual({r["qual"]: r["sup"] for r in rows}, {
            "Debug.str": ["keep"], "Debug.Inner.str": [],
        })

    def check(self, mark, *, test=False, live=False):
        path = "src/A.re"
        name = "x"
        uses = {dead.Occurrence(path, 2, 4, 2, 5, name)}
        sources = {path: ["", "let x = 1;"]}
        for client, include in [("test/T.re", test), ("src/B.re", live)]:
            if include:
                sources[client] = ["let y = A.x;"]
                uses.add(dead.Occurrence(client, 1, 8, 1, 11, "A.x"))
        analyzer = dead.Analyzer({"A.1": uses}, {"A": [path]})
        analyzer._src = sources
        analyzer._contracted = set()
        rows, _ = analyzer.run()
        marks = [(path, 2, name, mark)] if mark else []
        return dead.apply_marks(rows, marks, check=True)

    def test_the_mark_must_follow_the_callers(self):
        for mark, test, live, valid in [
            (None, False, False, False),
            ("keep", False, False, True),
            ("for_tests", False, False, False),
            ("keep", True, False, False),
            (None, True, False, False),
            ("for_tests", True, False, True),
            ("for_tests", True, True, False),
            ("keep", False, True, False),
            (None, True, True, True),
        ]:
            with self.subTest(mark=mark, test=test, live=live):
                errors = self.check(mark, test=test, live=live)
                self.assertEqual(not errors, valid, errors)
                if errors:
                    self.assertIn("src/A.re:2", errors[0])
                    self.assertIn("x", errors[0])

    def test_wrong_mark_gets_one_correction(self):
        for mark, test in [("keep", True), ("for_tests", False)]:
            error, = self.check(mark, test=test)
            self.assertIn("[@keep", error)
            self.assertIn("[@for_tests]", error)

    def test_mark_on_and_does_not_hide_its_binding(self):
        path = "src/A.re"
        line = 'and [@keep "by hand"] g = 2;'
        col = line.index("g =")
        occ = dead.Occurrence(path, 2, col, 2, col + 1, "g")
        analyzer = dead.Analyzer({"A.1": {occ}}, {"A": [path]})
        analyzer._contracted = set()
        analyzer._src = {path: ["let rec f = 1", line]}
        rows, _ = analyzer.run()
        self.assertEqual([r["name"] for r in rows], ["g"])
        self.assertFalse(dead.apply_marks(rows, [(path, 2, "g", "keep")]))
        self.assertEqual(rows[0]["sup"], ["keep"])

    def test_keep_for_a_pull_request_is_refused(self):
        error = self.check("pr_keep")[0]
        self.assertIn("remove the definition", error)
        self.assertIn("pull request", error)
        self.assertIn("Git", error)

    def test_invalid_marks(self):
        self.assertIn("reason", self.check("bad_keep")[0])
        self.assertIn("implementation", self.check("misplaced")[0])
        self.assertIn("payload", self.check("bad_for_tests")[0])

    def test_one_mark_cannot_cover_another_binding(self):
        marks = [("src/A.re", 1, "x", "keep")]
        rows = [dict(file="src/A.re", line=3, name="x", qual="M.x", kind="DEAD", sup=[])]
        errors = dead.apply_marks(rows, marks, check=True)
        self.assertEqual(len(errors), 2)
        self.assertIn("M.x", " ".join(errors))


class IndexHealth(unittest.TestCase):
    def test_only_current_targets_in_stable_order(self):
        paths = ["_build/default/" + name + ".ocaml-index" for name in ("a", "b")]
        rules = [{"targets": {"files": [path]}} for path in reversed(paths)]
        with mock.patch.object(dead.subprocess, "run", return_value=mock.Mock(stdout=json.dumps(rules))), \
             mock.patch.object(dead.os, "walk", return_value=[(dead.DEFAULT, [], ["old.ocaml-index"])]):
            self.assertEqual(dead.find_indexes("release"), [os.path.join(dead.REPO, p) for p in paths])

    def test_check_explains_a_failure_in_two_lines(self):
        path = "src/A.re"
        analyzer = dead.Analyzer({"A.1": {dead.Occurrence(path, 1, 4, 1, 5, "x")}}, {"A": [path]})
        analyzer._src = {path: ["let x = 1;"]}
        analyzer._contracted = set()
        with contextlib.ExitStack() as stack:
            for name in ("find_indexes", "load_occurrences", "build_module_map", "check_coverage", "read_marks"):
                stack.enter_context(mock.patch.object(dead, name))
            stack.enter_context(mock.patch.object(dead, "Analyzer", return_value=analyzer))
            stack.enter_context(mock.patch.object(sys, "argv", ["check", "--check", "--no-build"]))
            with contextlib.redirect_stderr(io.StringIO()) as err, self.assertRaises(SystemExit) as failure:
                dead.main()
        self.assertEqual(failure.exception.code, 1)
        finding, advice = err.getvalue().splitlines()
        self.assertIn("src/A.re:1 x", finding)
        self.assertIn("[@keep", finding)
        self.assertIn("implementation", advice)
        self.assertIn("make check-dead-code", advice)


    def test_dump_must_be_readable_and_complete(self):
        for text in ["", "0 uids:\n{}\nand related uids:{}", "1 uids:\n{uid: A.1; locs:",
                     "20 uids:\n{}\nand related uids:{}"]:
            with self.subTest(text=text), contextlib.redirect_stderr(io.StringIO()) as err:
                with mock.patch.object(dead.subprocess, "run", return_value=mock.Mock(stdout=text)):
                    with self.assertRaises(SystemExit):
                        dead.load_occurrences(["empty.ocaml-index"])
                self.assertIn("empty.ocaml-index", err.getvalue())

    def test_missing_program(self):
        with mock.patch.object(dead.subprocess, "run", side_effect=FileNotFoundError):
            with contextlib.redirect_stderr(io.StringIO()) as err, self.assertRaises(SystemExit):
                dead.load_occurrences(["example.ocaml-index"])
            self.assertIn("ocaml-index not found", err.getvalue())

    def test_small_but_parseable_index_cannot_pass(self):
        with contextlib.redirect_stderr(io.StringIO()) as err, self.assertRaises(SystemExit):
            dead.check_coverage({"src": 1, "test": 1, "exports": 1})
        self.assertIn("too few", err.getvalue())


class Files(unittest.TestCase):
    def test_a_client_use_cannot_replace_the_owners_index(self):
        own = dead.Occurrence("src/A.re", 1, 4, 1, 5, "x")
        use = dead.Occurrence("src/B.re", 1, 8, 1, 11, "A.x")
        analyzer = dead.Analyzer({"A.1": {use}}, {"A": ["src/A.re"]})
        analyzer._src = {"src/A.re": ["let x = 1;"], "src/B.re": ["let y = A.x;"]}
        analyzer._contracted = set()
        with contextlib.redirect_stderr(io.StringIO()) as err, self.assertRaises(SystemExit):
            analyzer.run()
        self.assertIn("src/A.re", err.getvalue())
        analyzer.occ["A.1"].add(own)
        rows, _ = analyzer.run()
        self.assertEqual(rows, [])

    def test_a_basename_in_several_libraries(self):
        paths = [f"{d}/Slides.re" for d in ("src/docslides", "src/tutorialslides", "src/b2t2", "test")]
        analyzer = dead.Analyzer({}, {"Slides": paths})
        for lib, path in zip(("Docslides", "Tutorialslides", "B2t2", "HazelTests"), paths):
            self.assertEqual(analyzer.deffile(f"{lib}__Slides.1"), path)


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
