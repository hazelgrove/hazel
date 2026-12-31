"""How deep a type can be. Build src/CLI/cli.bc.js before running.

python3 -m unittest discover -s test/cli -v

A type is as deep as a program writes it, or as long as a row of definitions is.
Whatever goes through one on the way from the text to the result must have room
for that, on the stack that node has by itself. The other tests run with a larger
one, so the program runs here as a user's does.
"""
import concurrent.futures
import pathlib
import subprocess
import tempfile
import unittest

ROOT = pathlib.Path(__file__).resolve().parents[2]
CLI = ROOT / '_build/default/src/CLI/cli.bc.js'
if not CLI.exists():  # Running inside Dune's build tree.
    CLI = ROOT / 'src/CLI/cli.bc.js'


def row(n, definition):
    """`type T0 = Int in type T1 = ... T0 ... in ...`, and the last name."""
    lines = [f'type T{i} = {definition(f"T{i - 1}")} in ' for i in range(1, n + 1)]
    return 'type T0 = Int in ' + ''.join(lines), f'T{n}'


# Each: the definitions before it and the type, at n levels; and the n tested. About
# half of what is reached: this says that ordinary depth works, on any node.
# That a walk needs no stack for the depth is in test/Test_DeepTypes.re.
FAMILIES = {
    'brackets': (lambda n: ('', '[' * n + 'Int' + ']' * n), 220),
    'arrows to the right': (lambda n: ('', 'Int -> ' * n + 'Int'), 220),
    'applications': (lambda n: ('type F(a) = [a] in ', 'F(' * n + 'Int' + ')' * n), 200),
    'names in a row': (lambda n: row(n, lambda t: f'[{t}]'), 50),
    'second names in a row': (lambda n: row(n, lambda t: t), 55),
    'polys': (lambda n: ('', ''.join(f'poly a{i} -> ' for i in range(n)) + 'Int'), 60),
    'sums': (lambda n: ('', '(+ A(' * n + 'Int' + '))' * n), 90),
    'arrows to the left': (lambda n: ('', '(' * n + 'Int' + ' -> Int)' * n), 110),
    'tuples': (lambda n: ('', '(Int, ' * n + 'Int' + ')' * n), 90),
    'labels': (lambda n: ('', '(a=Int, b=' * n + 'Int' + ')' * n), 90),
}


def hazel(command, source):
    with tempfile.TemporaryDirectory() as directory:
        path = pathlib.Path(directory) / 'deep.hz'
        path.write_text(source + '\n')
        result = subprocess.run(
            ['node', '-r', str(ROOT / 'src/CLI/polyfill.js'), str(CLI), command, str(path)],
            text=True, capture_output=True, timeout=60)
        return result.stdout + result.stderr


def runs_to_its_result(definitions, ty):
    """A thing of the type goes to a function that takes the type, written again."""
    said = hazel('run', f'{definitions}let x : {ty} = ? in let f = fun y : ({ty}) -> 7 in f(x)')
    return said.strip().endswith('7'), said


def refuses_another_type(definitions, ty):
    """A string is none of these types, and the message says so."""
    said = hazel('analyze', f'{definitions}let x : {ty} = "s" in x')
    return 'Found 1 static error' in said, said


def accepts_program(definitions, body):
    """Embedding a type during elaboration must fit on the CLI's ordinary stack."""
    said = hazel('analyze', definitions + body)
    return 'No static errors found.' in said, said


class TypeDepth(unittest.TestCase):
    def test_deep_types_have_an_answer(self):
        cases = [(name, prop, make(n)) for name, (make, n) in FAMILIES.items()
                 for prop in (runs_to_its_result, refuses_another_type)]
        # An empty list needs its element type from the annotation. Each
        # projection through Box adds an application and a member selection.
        definitions, name = row(100, lambda t: f'[{t}]')
        boxes = 'Box(' * 200 + 'Int' + ')..T' * 200
        cases.extend([
            ('list through names', accepts_program, (definitions, f'let x : {name} = [] in x')),
            ('projected boxes', accepts_program,
             ('type Box(a) = { type T = [a] } in ', f'fun (x : {boxes}) -> x')),
        ])
        with concurrent.futures.ThreadPoolExecutor(8) as pool:
            answers = pool.map(lambda case: case[1](*case[2]), cases)
            for (name, prop, _), (holds, said) in zip(cases, answers):
                with self.subTest(family=name, property=prop.__name__):
                    self.assertTrue(holds, said[-300:])


if __name__ == '__main__':
    unittest.main()
