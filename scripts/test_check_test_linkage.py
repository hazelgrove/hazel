"""Unit tests for check_test_linkage.py, run by test/dune's test-linkage alias (so by
runtest and test-quick too). By hand: python3 -m unittest discover -s scripts -p 'test_*.py'
"""
import os, tempfile, unittest

import check_test_linkage as c


def unlinked(files):
    with tempfile.TemporaryDirectory() as root:
        for name, body in files.items():
            path = os.path.join(root, name)
            os.makedirs(os.path.dirname(path), exist_ok=True)
            with open(path, 'w') as f:
                f.write(body)
        return c.unlinked_modules(root)


class LinkageTests(unittest.TestCase):
    def test_reached_transitively(self):
        self.assertEqual(
            unlinked({'haz3ltest.re': 'Test_A.tests;', 'Test_A.re': 'Test_B.x;', 'sub/Test_B.re': ''}),
            [],
        )

    def test_orphan_reported(self):
        self.assertEqual(
            unlinked({'haz3ltest.re': 'Test_A.tests;', 'Test_A.re': '', 'Orphan.re': ''}),
            ['Orphan.re'],
        )

    def test_block_comment_ignored(self):
        self.assertEqual(unlinked({'haz3ltest.re': '/* Orphan */ 1;', 'Orphan.re': ''}), ['Orphan.re'])

    def test_nested_block_comment_ignored(self):
        self.assertEqual(unlinked({'haz3ltest.re': '/* a /* b */ Orphan */ 1;', 'Orphan.re': ''}), ['Orphan.re'])

    def test_code_after_nested_block_comment_counts(self):
        self.assertEqual(unlinked({'haz3ltest.re': '/* a /* b */ c */ Orphan.x;', 'Orphan.re': ''}), [])

    def test_unterminated_block_comment_runs_to_end(self):
        self.assertEqual(unlinked({'haz3ltest.re': '/* a /* b */ Orphan.x;', 'Orphan.re': ''}), ['Orphan.re'])

    def test_comment_opener_in_line_comment_or_string_ignored(self):
        self.assertEqual(unlinked({'haz3ltest.re': '// /*\n"/*"; Orphan.x;', 'Orphan.re': ''}), [])

    def test_comment_opener_in_string_in_comment_ignored(self):
        self.assertEqual(unlinked({'haz3ltest.re': '/* "/*" */ Orphan.x;', 'Orphan.re': ''}), [])

    def test_comment_closer_in_string_in_comment_ignored(self):
        self.assertEqual(unlinked({'haz3ltest.re': '/* "*/" */ Orphan.x; let s = "a";', 'Orphan.re': ''}), [])

    def test_comment_closer_in_string_does_not_end_comment(self):
        self.assertEqual(unlinked({'haz3ltest.re': '/* "*/" Orphan */ 1;', 'Orphan.re': ''}), ['Orphan.re'])

    def test_comment_closer_in_quoted_string_does_not_end_comment(self):
        self.assertEqual(unlinked({'haz3ltest.re': '/* {|*/|} Orphan */ 1;', 'Orphan.re': ''}), ['Orphan.re'])

    def test_char_quote_in_comment_does_not_open_string(self):
        self.assertEqual(unlinked({'haz3ltest.re': "/* '\"' */ Orphan.x; \"a\";", 'Orphan.re': ''}), [])

    def test_line_comment_ignored(self):
        self.assertEqual(unlinked({'haz3ltest.re': '1; // see Orphan\n2;', 'Orphan.re': ''}), ['Orphan.re'])

    def test_code_after_line_comment_counts(self):
        self.assertEqual(unlinked({'haz3ltest.re': '// c\nOrphan.x;', 'Orphan.re': ''}), [])

    def test_slashes_in_string_do_not_start_comment(self):
        self.assertEqual(unlinked({'haz3ltest.re': '"http://x"; Orphan.x;', 'Orphan.re': ''}), [])

    def test_string_contents_ignored(self):
        self.assertEqual(unlinked({'haz3ltest.re': '"Orphan";', 'Orphan.re': ''}), ['Orphan.re'])

    def test_quoted_string_ignored(self):
        self.assertEqual(unlinked({'haz3ltest.re': '{|Orphan "|};', 'Orphan.re': ''}), ['Orphan.re'])

    def test_char_quote_does_not_open_string(self):
        self.assertEqual(unlinked({'haz3ltest.re': "'\"'; Orphan.x;", 'Orphan.re': ''}), [])

    def test_duplicate_basenames_rejected(self):
        with self.assertRaises(SystemExit):
            unlinked({'haz3ltest.re': '', 'a/Dup.re': '', 'b/Dup.re': ''})


if __name__ == '__main__':
    unittest.main()
