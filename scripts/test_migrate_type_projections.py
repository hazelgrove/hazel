"""Run with python3 scripts/test_migrate_type_projections.py."""

import io
import runpy
import unittest
from pathlib import Path
from unittest.mock import patch


class ProjectionMigration(unittest.TestCase):
    def test_missing_file_is_reported_and_later_files_are_migrated(self):
        missing = Path('test/evaluator/Test_Evaluator_ModuleLaws.re')
        later = Path('test/statics/Test_ModuleDesign.re')
        writes = {}

        def read(path, encoding):
            if path == missing:
                raise FileNotFoundError(path)
            return 'Counter.T' if path == later else ''

        def write(path, text, encoding):
            writes[path] = text

        script = Path(__file__).with_name('migrate_type_projections.py')
        output = io.StringIO()
        with patch.object(Path, 'read_text', read), patch.object(Path, 'write_text', write), patch('sys.stdout', output):
            runpy.run_path(str(script), run_name='__main__')
        self.assertEqual(output.getvalue().splitlines(), [f'Skipping {missing} (absent from this checkout)'])
        self.assertEqual(writes, {later: 'Counter..T'})

    def test_cursor_in_utf8_file_with_non_utf8_locale(self):
        source = 'S¦.Point'.encode('utf-8')
        writes = {}

        def read(path, encoding='cp1252'):
            return source.decode(encoding)

        def write(path, text, encoding='cp1252'):
            writes[path] = text.encode(encoding)

        script = Path(__file__).with_name('migrate_type_projections.py')
        with patch.object(Path, 'read_text', read), patch.object(Path, 'write_text', write):
            runpy.run_path(str(script), run_name='__main__')
        self.assertEqual(writes, {Path('test/Test_CursorInspector.re'): 'S¦..Point'.encode('utf-8')})


if __name__ == '__main__':
    unittest.main()
