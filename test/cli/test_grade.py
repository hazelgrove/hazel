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


def fibonacci(points):
    """A saved blank answer to Recursive Fibonacci, with an old rubric."""
    key = "12f5e34d-d211-4332-91e2-815e9e183885"
    state = f"""((editors ()) (title Fibonacci) (hidden_bugs ()) (prompt "")
                (point_distribution ((test_validation 0) (mutation_testing 0)
                                     (impl_grading {points})))
                (required 0) (module_name Fibonacci) (syntax_tests ())
                (hidden_test_hints ()))"""
    exercise = f"((cur_exercise {key}) (exercise_data (({key} (PCode {state})))))"
    return dict(settings="", explainThisModel="", scratch="", tutorial="",
                exercise=exercise, documentation="", log="")


class Grade(unittest.TestCase):
    def test_current_rubric(self):
        """Both submissions earn zero of the four assigned points."""
        with tempfile.TemporaryDirectory() as folder:
            path = pathlib.Path(folder) / 'submission.json'
            for points in (1, 7):
                with self.subTest(points=points):
                    path.write_text(json.dumps(fibonacci(points)))
                    result = subprocess.run(
                        ['node', '-r', str(ROOT / 'src/CLI/polyfill.js'), str(CLI),
                         'grade-json', str(path)],
                        check=True, capture_output=True, text=True, timeout=60)
                    section, = json.loads(result.stdout)
                    self.assertEqual([0, 4], section['report']['overall'])


if __name__ == '__main__':
    unittest.main()
