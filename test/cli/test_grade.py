"""The assigned exercise determines points even on work from an older copy."""
import json
import pathlib
import subprocess
import tempfile
import unittest

ROOT = pathlib.Path(__file__).resolve().parents[2]
CLI = ROOT / '_build/default/src/CLI/cli.bc.js'
if not CLI.exists():
    CLI = ROOT / 'src/CLI/cli.bc.js'


def fibonacci(points, implementation="", tests=""):
    """A saved answer to Recursive Fibonacci with an old rubric."""
    key = "12f5e34d-d211-4332-91e2-815e9e183885"
    editors = " ".join(
        f'({pos} ((zipper "") (backup_text "{text}")))'
        for pos, text in [("YourImpl", implementation), ("YourTestsValidation", tests)]
        if text
    )
    state = f"""((editors ({editors})) (title Fibonacci) (hidden_bugs ()) (prompt "")
                (point_distribution ((test_validation 0) (mutation_testing 0)
                                     (impl_grading {points})))
                (required 0) (module_name Fibonacci) (syntax_tests ())
                (hidden_test_hints ()))"""
    exercise = f"((cur_exercise {key}) (exercise_data (({key} (PCode {state})))))"
    return dict(settings="", explainThisModel="", scratch="", tutorial="",
                exercise=exercise, documentation="", log="")


class Grade(unittest.TestCase):
    def test_current_rubric(self):
        """The assigned rubric grades both student cells independently."""
        solution = "let fib(n) = if n < 2 then 1 else fib(n - 1) + fib(n - 2) in fib"
        with tempfile.TemporaryDirectory() as folder:
            path = pathlib.Path(folder) / 'submission.json'
            tests = "test fib(0) == 1 end; test fib(3) == 3 end"
            for points, work, earned in [
                (1, {}, 0),
                (7, {}, 0),
                (7, {"implementation": solution}, 2),
                # Two of five required tests, catching both mutants.
                (7, {"tests": tests}, 1.4),
            ]:
                with self.subTest(points=points, work=work):
                    path.write_text(json.dumps(fibonacci(points, **work)))
                    result = subprocess.run(
                        ['node', '-r', str(ROOT / 'src/CLI/polyfill.js'), str(CLI),
                         'grade-json', str(path)],
                        check=True, capture_output=True, text=True, timeout=60)
                    section, = json.loads(result.stdout)
                    self.assertEqual([earned, 4], section['report']['overall'])


if __name__ == '__main__':
    unittest.main()
