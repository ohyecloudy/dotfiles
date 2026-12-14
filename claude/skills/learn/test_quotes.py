"""Pin the quotes.py rules the learn skill depends on: page text, fragment encoding, org quote parsing.

Run: python -I -X utf8 -m unittest test_quotes   (from this directory)
"""

import os
import tempfile
import unittest

import quotes


class ExtractTextTest(unittest.TestCase):
    def test_heading_gets_anchor_and_inline_code_joins_text(self):
        source = ('<html><head><title>x</title></head><body><nav>menu</nav>'
                  '<h2 id="capture">Capture</h2><p>Use <code>org-roam-capture</code> to\n create.</p>'
                  '<script>var a;</script></body></html>')
        self.assertEqual(quotes.extract_text(source, True), "## Capture {#capture}\nUse org-roam-capture to create.\n")
        self.assertEqual(quotes.extract_text(source, False), "Capture\nUse org-roam-capture to create.\n")

    def test_nav_links_are_listed_but_nav_text_is_not_quotable(self):
        source = '<nav><a href="/docs/a.html">Guide A</a></nav><p>See <a href="#x">here</a>.</p>'
        self.assertEqual(quotes.extract_text(source, True, "https://a.org/docs/"),
                         "See here.\n\n=== links ===\n- Guide A: https://a.org/docs/a.html\n"
                         "- here: https://a.org/docs/#x\n")
        self.assertEqual(quotes.extract_text(source, False), "See here.\n")

    def test_section_id_becomes_heading_anchor(self):
        source = '<section id="sec-1"><h3>Title</h3></section>'
        self.assertEqual(quotes.extract_text(source, True), "### Title {#sec-1}\n")


class MakeLinkTest(unittest.TestCase):
    def test_short_quote_goes_whole_with_dash_and_comma_encoded(self):
        self.assertEqual(quotes.make_link("https://a.org/p", "org-roam, a tool"),
                         "https://a.org/p#:~:text=org%2Droam%2C%20a%20tool")

    def test_long_quote_uses_start_and_end_after_anchor(self):
        link = quotes.make_link("https://a.org/p#sec", "one two three four five six seven eight nine")
        self.assertEqual(link, "https://a.org/p#sec:~:text=one%20two%20three%20four,six%20seven%20eight%20nine")
        self.assertEqual(quotes.parse_fragment(link), ["one two three four", "six seven eight nine"])


class DownloadUrlTest(unittest.TestCase):
    def test_github_blob_becomes_raw_and_others_lose_fragment(self):
        self.assertEqual(quotes.download_url("https://github.com/org-roam/org-roam/blob/main/README.md#:~:text=a"),
                         "https://raw.githubusercontent.com/org-roam/org-roam/main/README.md")
        self.assertEqual(quotes.download_url("https://a.org/p#x"), "https://a.org/p")


class CheckTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = tmp.name
        url = "https://a.org/p"
        stem = quotes._cache_path(self.dir, url)
        with open(stem + ".txt", "w", encoding="utf-8") as f:
            f.write("source\n")
        with open(stem + ".plain.txt", "w", encoding="utf-8") as f:
            f.write("Intro\nNodes are the  basic unit of org-roam.\n")
        self.ok_link = quotes.make_link(url, "Nodes are the basic unit of org-roam.")

    def _org(self, body):
        path = os.path.join(self.dir, "t.org")
        with open(path, "w", encoding="utf-8") as f:
            f.write(body)
        return path

    def test_statuses(self):
        org = ("* a\n  #+begin_quote\n  Nodes are the basic unit of org-roam.\n  #+end_quote\n"
               "  - 출처: [[%s][a > p]]\n"
               "  #+begin_quote\n  Nodes are the basic unit of Roam.\n  #+end_quote\n"
               "  - 출처: [[%s][a > p]]\n"
               "  #+begin_quote\n  JS page\n  #+end_quote\n  - 출처: [[https://b.org/x][b]] (재대조 불가)\n"
               "  #+begin_quote\n  orphan\n  #+end_quote\n\n  text\n"
               % (self.ok_link, quotes.make_link("https://a.org/p", "Nodes are the basic unit of Roam.")))
        statuses = [quotes._check_one(q, s, self.dir) for _, q, s in quotes.parse_org_quotes(org)]
        self.assertEqual(statuses, ["OK", "MISSING_IN_PAGE", "SKIP", "NO_SOURCE"])

    def test_fragment_must_come_from_quote(self):
        source = "- 출처: [[https://a.org/p#:~:text=other%20words][a]]"
        self.assertEqual(quotes._check_one("Nodes are the basic unit of org-roam.", source, self.dir),
                         "FRAGMENT_NOT_IN_QUOTE")

    def test_check_exit_code(self):
        path = self._org("#+begin_quote\nNodes are the basic unit of org-roam.\n#+end_quote\n- 출처: [[%s][p]]\n"
                         % self.ok_link)
        self.assertEqual(quotes.check(path, self.dir), 0)


if __name__ == "__main__":
    unittest.main()
