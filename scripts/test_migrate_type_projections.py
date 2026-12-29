"""Run with python3 scripts/test_migrate_type_projections.py."""

import runpy
import unittest
from pathlib import Path
from unittest.mock import patch


class ProjectionMigration(unittest.TestCase):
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
