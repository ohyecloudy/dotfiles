"""Behavior tests for html_to_text.py, driven through its command line like the to-org skill does."""

import os
import subprocess
import sys
import tempfile
import unittest

SCRIPT = os.path.join(os.path.dirname(os.path.abspath(__file__)), "html_to_text.py")


def convert(html):
    with tempfile.TemporaryDirectory() as tmp:
        path = os.path.join(tmp, "in.html")
        with open(path, "w", encoding="utf-8") as f:
            f.write(html)
        proc = subprocess.run(
            [sys.executable, "-I", "-X", "utf8", SCRIPT, path],
            capture_output=True,
            check=True,
        )
    return proc.stdout.decode("utf-8")


class HtmlToTextTest(unittest.TestCase):
    def test_headings_keep_their_level(self):
        out = convert("<h1>Title</h1><h2>Section</h2><h3>Sub</h3>")
        self.assertEqual(out, "# Title\n\n## Section\n\n### Sub\n")

    def test_paragraphs_collapse_whitespace(self):
        out = convert("<p>one\n   two</p><p>three</p>")
        self.assertEqual(out, "one two\n\nthree\n")

    def test_nested_lists_indent_two_spaces_per_level(self):
        out = convert("<ul><li>a<ul><li>b</li></ul></li><li>c</li></ul>")
        self.assertEqual(out, "- a\n  - b\n- c\n")

    def test_ordered_list_items_are_numbered(self):
        out = convert("<ol><li>first</li><li>second</li></ol>")
        self.assertEqual(out, "1. first\n2. second\n")

    def test_pre_keeps_whitespace_in_fence(self):
        out = convert("<pre>if x:\n    y()</pre>")
        self.assertEqual(out, "```\nif x:\n    y()\n```\n")

    def test_inline_code_is_backticked(self):
        out = convert("<p>run <code>make test</code> now</p>")
        self.assertEqual(out, "run `make test` now\n")

    def test_table_rows_become_pipe_rows(self):
        out = convert("<table><tr><th>k</th><th>v</th></tr><tr><td>a</td><td>1</td></tr></table>")
        self.assertEqual(out, "| k | v |\n| a | 1 |\n")

    def test_script_style_head_and_hidden_are_dropped(self):
        html = (
            "<html><head><title>T</title><style>p{}</style></head><body>"
            "<script>var x = 1;</script><p hidden>gone</p>"
            "<div style=\"display: none\">gone too</div><p>kept</p></body></html>"
        )
        self.assertEqual(convert(html), "kept\n")

    def test_block_divs_each_get_their_own_line(self):
        out = convert("<div class=\"bar-row\"><div>Bash</div><div>120</div></div>")
        self.assertEqual(out, "Bash\n\n120\n")

    def test_entities_are_decoded(self):
        self.assertEqual(convert("<p>a &amp; b &lt;c&gt;</p>"), "a & b <c>\n")

    def test_missing_file_fails_with_message(self):
        proc = subprocess.run(
            [sys.executable, "-I", "-X", "utf8", SCRIPT, "/nonexistent/x.html"],
            capture_output=True,
            check=False,
        )
        self.assertNotEqual(proc.returncode, 0)
        self.assertIn("x.html", proc.stderr.decode("utf-8"))


if __name__ == "__main__":
    unittest.main()
