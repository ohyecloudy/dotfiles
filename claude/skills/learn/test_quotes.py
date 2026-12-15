"""Pin the quotes.py rules the learn skill depends on: page text, section links, org quote parsing.

Run: python -I -X utf8 -m unittest test_quotes   (from this directory)
"""

import json
import os
import tempfile
import unittest
import urllib.error
from unittest import mock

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

    def test_canonical_link_is_read(self):
        source = '<head><link rel="canonical" href="/p?lang=en"></head><p>x</p>'
        self.assertEqual(quotes.extract(source, True, "https://a.org/en-us/p")[1], "https://a.org/p?lang=en")

    def test_section_id_becomes_heading_anchor(self):
        source = '<section id="sec-1"><h3>Title</h3></section>'
        self.assertEqual(quotes.extract_text(source, True), "### Title {#sec-1}\n")


def _write_page(cache_dir, url, marked, plain):
    stem = quotes._cache_path(cache_dir, url)
    with open(stem + ".txt", "w", encoding="utf-8") as f:
        f.write(marked)
    with open(stem + ".plain.txt", "w", encoding="utf-8") as f:
        f.write(plain)


class PageLinkTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = tmp.name
        _write_page(self.dir, "https://a.org/en-us/p",
                    "source: https://a.org/en-us/p\ncanonical: https://a.org/p?lang=en\n\n"
                    "# Title\nIntro text.\n## Help Line {#helpline}\nAn extra panel shows hotkeys.\n"
                    "## Uses {#uses}\nUV layout\nMaterial organization\nModeling and deformation\n\n"
                    "=== links ===\n- An extra panel shows hotkeys: https://a.org/x\n", "plain\n")

    def test_uses_canonical_url_and_nearest_heading_anchor(self):
        self.assertEqual(quotes.page_link("https://a.org/en-us/p", "An extra panel shows hotkeys.", self.dir),
                         "https://a.org/p?lang=en#helpline")

    def test_list_quote_spanning_lines_gets_anchor(self):
        self.assertEqual(quotes.page_link("https://a.org/en-us/p", "UV layout Material organization Modeling and deformation",
                                          self.dir), "https://a.org/p?lang=en#uses")

    def test_quote_sharing_first_words_with_earlier_sentence_gets_its_own_section(self):
        _write_page(self.dir, "https://a.org/roam",
                    "source: https://a.org/roam\n\n"
                    "## Zettelkasten {#zettel}\nOrg-roam makes it easy to create links between ideas.\n"
                    "## Creating Nodes {#create}\nOrg-roam makes it easy to create notes and link them together.\n",
                    "plain\n")
        self.assertEqual(quotes.page_link("https://a.org/roam", "Org-roam makes it easy to create notes and link them together.",
                                          self.dir), "https://a.org/roam#create")

    def test_given_anchor_wins(self):
        self.assertEqual(quotes.page_link("https://a.org/en-us/p#top", "Intro text.", self.dir),
                         "https://a.org/p?lang=en#top")

    def test_quote_before_any_anchor_gets_page_only(self):
        self.assertEqual(quotes.page_link("https://a.org/en-us/p", "Intro text.", self.dir), "https://a.org/p?lang=en")


class DownloadUrlTest(unittest.TestCase):
    def test_github_blob_becomes_raw_and_others_lose_fragment(self):
        self.assertEqual(quotes.download_url("https://github.com/org-roam/org-roam/blob/main/README.md#intro"),
                         "https://raw.githubusercontent.com/org-roam/org-roam/main/README.md")
        self.assertEqual(quotes.download_url("https://a.org/p#x"), "https://a.org/p")


class CheckTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = tmp.name
        _write_page(self.dir, "https://a.org/p", "source\n", "Intro\nNodes are the  basic unit of org-roam.\n")

    def test_statuses(self):
        org = ("* a\n  #+begin_quote\n  Nodes are the basic unit of org-roam.\n  #+end_quote\n"
               "  - 출처: [[https://a.org/p#nodes][a > p]]\n"
               "  #+begin_quote\n  Nodes are the basic unit of Roam.\n  #+end_quote\n"
               "  - 출처: [[https://a.org/p][a > p]]\n"
               "  #+begin_quote\n  JS page\n  #+end_quote\n  - 출처: [[https://b.org/x][b]] (재대조 불가)\n"
               "  #+begin_quote\n  orphan\n  #+end_quote\n\n  text\n")
        statuses = [quotes._check_one(q, s, self.dir) for _, q, s in quotes.parse_org_quotes(org)]
        self.assertEqual(statuses, ["OK", "MISSING_IN_PAGE", "SKIP", "NO_SOURCE"])

    def test_check_exit_code(self):
        path = os.path.join(self.dir, "t.org")
        with open(path, "w", encoding="utf-8") as f:
            f.write("#+begin_quote\nNodes are the basic unit of org-roam.\n#+end_quote\n- 출처: [[https://a.org/p][p]]\n")
        self.assertEqual(quotes.check(path, self.dir), 0)


SOURCE_TEXT = ("// Copyright Epic Games, Inc.\n"
               "#pragma once\n"
               "\n"
               "\t/** When enabled, particles simulate\n"
               "\t * in local space. */\n"
               "\tUPROPERTY(EditAnywhere, Category = \"Emitter\")\n"
               "\tuint8 bLocalSpace : 1;\n")


class LocalSourceTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.path = os.path.join(tmp.name, "NiagaraEmitter.h").replace("\\", "/")
        with open(self.path, "w", encoding="utf-8", newline="\n") as f:
            f.write(SOURCE_TEXT)
        self.dir = tmp.name

    def test_link_to_local_file_points_at_the_line_where_quote_starts(self):
        quote = "/** When enabled, particles simulate * in local space. */"
        self.assertEqual(quotes.file_link(self.path, quote), "file:%s::4" % self.path)

    def test_link_to_missing_quote_is_an_error(self):
        with self.assertRaises(ValueError):
            quotes.file_link(self.path, "bWorldSpace")

    def test_check_statuses_for_local_file(self):
        quote = quotes.normalize('UPROPERTY(EditAnywhere, Category = "Emitter") uint8 bLocalSpace : 1;')
        def source(target):
            return "- 출처: [[%s][UE > NiagaraEmitter.h]]" % target
        self.assertEqual(quotes._check_one(quote, source("file:%s::6" % self.path), self.dir), "OK")
        self.assertEqual(quotes._check_one(quote, source("file:%s::4" % self.path), self.dir), "WRONG_LINE (starts at 6)")
        self.assertEqual(quotes._check_one("bWorldSpace", source("file:%s::6" % self.path), self.dir), "MISSING_IN_FILE")
        self.assertTrue(quotes._check_one(quote, source("file:%s/none.h::1" % self.dir), self.dir).startswith("FILE_UNREADABLE"))


LONG_BODY ="<p>%s</p>" % ("Niagara is the VFX system. " * 40)


class RenderFallbackTest(unittest.TestCase):
    def setUp(self):
        tmp = tempfile.TemporaryDirectory()
        self.addCleanup(tmp.cleanup)
        self.dir = tmp.name
        self.rendered = []

    def _render(self, url, cache_dir):
        self.rendered.append(url)
        return LONG_BODY

    def _fetch(self, download, browser="chrome.exe", render=False):
        with mock.patch.object(quotes, "_download", download), \
                mock.patch.object(quotes, "find_browser", lambda: browser), \
                mock.patch.object(quotes, "_render", self._render):
            marked, _ = quotes.fetch("https://a.org/p", self.dir, render=render)
        with open(marked, encoding="utf-8") as f:
            return f.read()

    def test_long_static_page_is_not_rendered(self):
        text = self._fetch(lambda url: (LONG_BODY, "text/html", url))
        self.assertEqual(self.rendered, [])
        self.assertNotIn("rendered:", text)

    def test_nearly_empty_page_is_rendered(self):
        text = self._fetch(lambda url: ("<p>Loading...</p>", "text/html", url))
        self.assertEqual(self.rendered, ["https://a.org/p"])
        self.assertIn("rendered: chrome\n", text)
        self.assertIn("Niagara is the VFX system.", text)

    def test_download_error_is_rendered(self):
        def forbidden(url):
            raise urllib.error.HTTPError(url, 403, "Forbidden", None, None)
        self.assertIn("Niagara is the VFX system.", self._fetch(forbidden))

    def test_render_flag_skips_download(self):
        def must_not_download(url):
            raise AssertionError("downloaded")
        self.assertIn("rendered: chrome\n", self._fetch(must_not_download, render=True))

    def test_without_browser_short_page_is_kept(self):
        self.assertIn("Loading...", self._fetch(lambda url: ("<p>Loading...</p>", "text/html", url), browser=None))

    def test_without_browser_download_error_is_raised(self):
        def forbidden(url):
            raise urllib.error.HTTPError(url, 403, "Forbidden", None, None)
        with self.assertRaises(urllib.error.HTTPError):
            self._fetch(forbidden, browser=None)

    def test_rendered_page_still_empty_is_an_error(self):
        self._render = lambda url, cache_dir: "<p>Just a moment...</p>"
        with self.assertRaises(OSError):
            self._fetch(lambda url: ("<p>Loading...</p>", "text/html", url))


class FindBrowserTest(unittest.TestCase):
    def test_env_override_wins_then_first_existing_candidate(self):
        exists = {"C:/Edge/msedge.exe", "C:/env/chrome.exe"}.__contains__
        with mock.patch.dict(os.environ, {"LEARN_CHROME": "C:/env/chrome.exe"}):
            self.assertEqual(quotes.find_browser(["C:/Chrome/chrome.exe", "C:/Edge/msedge.exe"], exists), "C:/env/chrome.exe")
        with mock.patch.dict(os.environ, {"LEARN_CHROME": ""}):
            self.assertEqual(quotes.find_browser(["C:/Chrome/chrome.exe", "C:/Edge/msedge.exe"], exists), "C:/Edge/msedge.exe")


def _yt_page(data):
    return '<html><script>var ytInitialData = %s;</script><p>x</p></html>' % json.dumps(data)


def _video(video_id, title, channel, handle, length):
    return {"videoRenderer": {
        "videoId": video_id,
        "title": {"runs": [{"text": title}]},
        "ownerText": {"runs": [{"text": channel, "navigationEndpoint": {
            "browseEndpoint": {"canonicalBaseUrl": "/" + handle}}}]},
        "lengthText": {"simpleText": length},
    }}


class YoutubeTest(unittest.TestCase):
    def test_search_url_with_and_without_channel(self):
        self.assertEqual(quotes.youtube_search_url("niagara quick start"),
                         "https://www.youtube.com/results?search_query=niagara+quick+start")
        self.assertEqual(quotes.youtube_search_url("niagara", "@UnrealEngine"),
                         "https://www.youtube.com/@UnrealEngine/search?query=niagara")

    def test_videos_are_read_from_nested_initial_data(self):
        page = _yt_page({"contents": {"sections": [
            {"items": [_video("a1", "Intro to Niagara", "Unreal Engine", "@UnrealEngine", "18:09")]},
            {"items": [{"adRenderer": {}}, _video("b2", "Niagara Tips", "Fan Channel", "@fan", "5:31")]},
        ]}})
        self.assertEqual(quotes.parse_videos(page), [
            quotes.Video("a1", "Intro to Niagara", "Unreal Engine", "@UnrealEngine", "18:09"),
            quotes.Video("b2", "Niagara Tips", "Fan Channel", "@fan", "5:31"),
        ])

    def test_video_line_has_watch_url_and_channel_handle(self):
        video = quotes.Video("a1", "Intro", "Unreal Engine", "@UnrealEngine", "18:09")
        self.assertEqual(quotes.format_video(video),
                         "https://www.youtube.com/watch?v=a1 | Intro | Unreal Engine (@UnrealEngine) | 18:09")

    def test_page_without_initial_data_is_an_error(self):
        with self.assertRaises(ValueError):
            quotes.parse_videos("<html><p>consent page</p></html>")


if __name__ == "__main__":
    unittest.main()
