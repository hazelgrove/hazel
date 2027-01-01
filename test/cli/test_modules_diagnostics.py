"""Part 1 diagnostic contract. Build src/CLI/cli.bc.js before running.

python3 -m unittest discover -s test/cli -v
Locations must refer to the original source, not its pretty-printed layout.
"""
import pathlib
import re
import subprocess
import tempfile
import unittest

ROOT = pathlib.Path(__file__).resolve().parents[2]
CLI = ROOT / '_build/default/src/CLI/cli.bc.js'
if not CLI.exists():  # Running inside Dune's build tree.
    CLI = ROOT / 'src/CLI/cli.bc.js'
CASES = [
    ('missing_value', 'module M = {let x = 1} in M.absent', 'absent',
     'Module has no member absent; its members are x'),
    ('missing_type', 'module M = {type T = Int} in (1 : M.Absent)', 'Absent',
     'Module has no type member Absent; its type members are T'),
    ('missing_submodule', 'module M = {module N = {type T = Int}} in (1 : M.Absent.T)', 'Absent',
     'Module has no sub-module Absent; its sub-modules are N'),
    ('type_as_value', 'module M = {type T = Int} in M.T', 'T',
     'T is a type member of the module, not a value; use it in a type position'),
    ('incompatible_member', 'module M : {let x : Bool} = {let x = 1} in M.x', '1',
     'Expecting type Bool but got inconsistent type Int'),
    ('shadowed_path', 'module M = {type T = Int} in let x : M.T = 1 in module M = {type T = Bool} in (x : M.T)', 'x',
     'Expecting type M.T but got inconsistent type Int'),
]

class ModuleDiagnostics(unittest.TestCase):
    def analyze(self, source):
        with tempfile.TemporaryDirectory() as directory:
            path = pathlib.Path(directory) / 'module.hz'
            path.write_text(source + '\n')
            result = subprocess.run(
                ['node', '-r', str(ROOT / 'src/CLI/polyfill.js'),
                 str(CLI), 'analyze', str(path)],
                text=True, capture_output=True, timeout=60)
            return result, str(path)

    def test_valid_module(self):
        result, _ = self.analyze('module M = {type T = Int; let x = 1} in (M.x : M.T)')
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn('No static errors found.', result.stdout)
        self.assertNotIn('error:', result.stderr)

    def test_stdin_locations(self):
        _, source, token, _ = CASES[0]
        for ending in ('', '\n'):
            with self.subTest(trailing_newline=bool(ending)):
                result = subprocess.run(
                    ['node', '-r', str(ROOT / 'src/CLI/polyfill.js'),
                     str(CLI), 'analyze', '-'],
                    input=source + ending, text=True, capture_output=True, timeout=60)
                column = source.rindex(token)
                self.assertIn(f'  --> -:1:{column + 1}\n', result.stderr)

    def test_messages(self):
        for name, source, _, message in CASES:
            with self.subTest(name=name):
                result, _ = self.analyze(source)
                self.assertEqual(result.returncode, 124)
                messages = re.findall(r'^error: (.*)$', result.stderr, re.M)
                self.assertEqual(messages, [message])
                self.assertIn('Found 1 static error:', result.stderr)

    def test_source_locations(self):
        coverage = [
            ('function', 'fun true -> 1', 'true', None),
            ('binding', 'let true = false in 1', 'true', None),
            ('module_binding', '{let true = false}', 'true', None),
            ('folded_parameter', 'fun ^^fold(true) -> 1', 'true', None),
            ('folded_shorthand', 'let f(^^fold(true)) = 1 in f', 'true', None),
            ('shorthand', 'let f(true) = 1 in f', 'true', None),
            ('module_shorthand', '{let f(true) = 1}', 'true', None),
            ('case', 'case true | true => 1 end', 'case', None),
        ]
        for name, source, token, _ in CASES + coverage:
            with self.subTest(name=name):
                result, path = self.analyze(source)
                column = source.rindex(token)
                self.assertIn(f'  --> {path}:1:{column + 1}\n', result.stderr)
                self.assertIn(f'1 | {source}\n  | ' + ' ' * column + '^' * len(token) + '\n', result.stderr)

if __name__ == '__main__':
    unittest.main()
