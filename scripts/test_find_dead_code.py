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


class Suppressions(unittest.TestCase):
    def test_local_binding_cannot_keep_a_missing_api_on_the_list(self):
        path = "src/util/Aba.re"
        analyzer = dead.Analyzer({
            "Aba.1": {dead.Occurrence(path, 2, 6, 2, 10, "cons")},
        }, {"Aba": [path]})
        analyzer._src = {path + "i": None, path: [
            "let f = () => {", "  let cons = 1;", "  ();", "};",
        ]}
        analyzer._contracted = set()
        rows, _ = analyzer.run()
        self.assertEqual([r["sup"] for r in rows], [["scope:expression"]])
        self.assertIn((path, "cons"), dead.stale_entries(rows))

    def test_named_exclusions_require_the_right_file_and_binding(self):
        for path, name, expected in [
            ("src/web/exercises/Tutorial.re", "transition", ["generated-source"]),
            ("src/web/exercises/Tutorial.re", "other", []),
            ("src/web/exercises/Other.re", "transition", []),
            ("src/util/Aba.re", "cons", ["kept-on-purpose"]),
            ("src/util/Aba.re", "other", []),
            ("src/other/Aba.re", "cons", []),
            ("src/haz3lcore/projectors/implementations/ProbeProj.re", "str", []),
        ]:
            with self.subTest(path=path, name=name):
                module = os.path.basename(path)[:-3]
                occ = {module + ".0": {
                    dead.Occurrence(file, 1, 4, 1, 4 + len(name), name)
                    for file in (path, path + "i")
                }}
                analyzer = dead.Analyzer(occ, {module: [path]})
                analyzer._src = {
                    path: [f"let {name} = 1;"],
                    path + "i": [f"let {name}: int;"],
                }
                analyzer._contracted = set()
                rows, _ = analyzer.run()
                self.assertEqual([r["sup"] for r in rows], [expected])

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
        self.assertEqual({r["qual"]: r["sup"] for r in rows}, {
            "Debug.str": ["kept-on-purpose"], "Debug.Inner.str": [],
        })

    def test_kept_on_purpose_does_not_suppress_test_only_binding(self):
        path = "src/util/Aba.re"
        test_path = "test/Test_Aba.re"
        occ = {
            dead.Occurrence(path, 1, 4, 1, 8, "cons"),
            dead.Occurrence(test_path, 1, 8, 1, 16, "Aba.cons"),
        }
        analyzer = dead.Analyzer({"Aba.1": occ}, {"Aba": [path]})
        analyzer._src = {path: ["let cons = 1;"], path + "i": None, test_path: ["let y = Aba.cons;"]}
        analyzer._contracted = set()
        rows, _ = analyzer.run()
        self.assertEqual([(r["kind"], r["sup"]) for r in rows], [("TEST-ONLY", [])])

    def test_check_rejects_used_and_missing_entries_even_with_baseline(self):
        path = "src/A.re"
        for client in (None, "test/B.re", "src/B.re", "missing"):
            with self.subTest(client=client), contextlib.ExitStack() as stack:
                occ = {dead.Occurrence(path, 1, 4, 1, 5, "x")}
                if client == "missing":
                    occ.clear()
                elif client:
                    occ.add(dead.Occurrence(client, 1, 8, 1, 11, "A.x"))
                analyzer = dead.Analyzer({"A.1": occ}, {"A": [path]})
                analyzer._src = {path: ["let x = 1"], client: ["let y = A.x"]}
                analyzer._contracted = set()
                stack.enter_context(mock.patch.object(dead, "KEPT_ON_PURPOSE", {path: {"x"}}))
                for name in ("find_indexes", "check_freshness", "load_occurrences", "build_module_map"):
                    stack.enter_context(mock.patch.object(dead, name))
                stack.enter_context(mock.patch.object(dead, "Analyzer", return_value=analyzer))
                stack.enter_context(mock.patch.object(sys, "argv", [
                    "dead", "--no-build", "--check", "--baseline", os.devnull,
                ]))
                stack.enter_context(contextlib.redirect_stdout(io.StringIO()))
                err = stack.enter_context(contextlib.redirect_stderr(io.StringIO()))
                if client is None:
                    dead.main()
                else:
                    with self.assertRaises(SystemExit) as ex:
                        dead.main()
                    self.assertEqual(ex.exception.code, 1)
                    self.assertIn("src/A.re::x", err.getvalue())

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
