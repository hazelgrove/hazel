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


def persistent_zipper(text):
    return f'((zipper "") (backup_text {json.dumps(text)}))'


def fibonacci(points, editors=()):
    """A saved answer to Recursive Fibonacci, with an old rubric."""
    key = "12f5e34d-d211-4332-91e2-815e9e183885"
    saved_editors = " ".join(
        f"({pos} {persistent_zipper(text)})" for pos, text in editors
    )
    state = f"""((editors ({saved_editors})) (title Fibonacci) (hidden_bugs ()) (prompt "")
                (point_distribution ((test_validation 0) (mutation_testing 0)
                                     (impl_grading {points})))
                (required 0) (module_name Fibonacci) (syntax_tests ())
                (hidden_test_hints ()))"""
    exercise = f"((cur_exercise {key}) (exercise_data (({key} (PCode {state})))))"
    return dict(settings="", explainThisModel="", scratch="", tutorial="",
                exercise=exercise, documentation="", log="")


CORRECT_FIB = (
    "let fib : Int -> Int =\n"
    "  fun x ->\n"
    "    if x < 2 then 1\n"
    "    else fib(x - 1) + fib(x - 2)\n"
    "in ?\n"
)

STUDENT_TESTS = (
    "test fib(0) == 1 end;\n"
    "test fib(1) == 1 end;\n"
    "test fib(2) == 2 end;\n"
    "test fib(3) == 3 end;\n"
    "test fib(4) == 5 end\n"
)


class Grade(unittest.TestCase):
    def grade(self, submission):
        with tempfile.TemporaryDirectory() as folder:
            path = pathlib.Path(folder) / 'submission.json'
            path.write_text(json.dumps(submission))
            result = subprocess.run(
                ['node', '-r', str(ROOT / 'src/CLI/polyfill.js'), str(CLI),
                 'grade-json', str(path)],
                check=True, capture_output=True, text=True, timeout=60)
            section, = json.loads(result.stdout)
            return section['report']

    def test_current_rubric(self):
        """Blank submissions earn zero of the four assigned points."""
        for points in (1, 7):
            with self.subTest(points=points):
                report = self.grade(fibonacci(points))
                self.assertEqual([0, 4], report['overall'])

    def test_saved_implementation(self):
        """A correct saved implementation earns full assigned impl credit."""
        for points in (1, 7):
            with self.subTest(points=points):
                report = self.grade(
                    fibonacci(
                        points,
                        editors=[
                            ("YourImpl", CORRECT_FIB),
                            ("HiddenTests", "test false end\n"),
                        ],
                    )
                )
                self.assertEqual([2, 4], report['overall'])
                self.assertIn("Impl Grading: 2.0/2.0", report['summary'])

    def test_saved_student_tests(self):
        """Saved student tests earn validation and mutation credit."""
        for points in (1, 7):
            with self.subTest(points=points):
                report = self.grade(
                    fibonacci(
                        points,
                        editors=[("YourTestsValidation", STUDENT_TESTS)],
                    )
                )
                self.assertEqual([2, 4], report['overall'])
                self.assertIn("Test Validation: 1.0/1.0", report['summary'])
                self.assertIn("Mutation Testing: 1.0/1.0", report['summary'])


if __name__ == '__main__':
    unittest.main()
