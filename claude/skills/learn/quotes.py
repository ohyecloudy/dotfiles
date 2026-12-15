"""Keep the learn skill's quotes verbatim and its source links jumpable.

The model must quote official pages character for character, and each source link must open the
section that holds the quote. This script gives the model the page text to copy from, builds the
section link, and re-checks every quote in a learning org file against its page.

Usage:
  python -I -X utf8 quotes.py fetch <url> --cache <dir> [--render]  page text path on stdout
  python -I -X utf8 quotes.py link <url> <quote> --cache <dir>    section url on stdout
  python -I -X utf8 quotes.py check <file.org> --cache <dir>      one line per quote, exit 2 if any fails
  python -I -X utf8 quotes.py youtube <query> [--channel @handle]  'url | title | channel (@handle) | length' per video

link uses the page's canonical url and the anchor of the heading above the quote (unless <url>
already has one). No text fragment (#:~:text=): sites like dev.epicgames.com don't honor it reliably.

Exit codes: 0 ok, 1 usage or I/O error, 2 at least one quote failed the check.
"""

import collections
import hashlib
import html.parser
import json
import os
import re
import shutil
import ssl
import subprocess
import sys
import urllib.error
import urllib.parse
import urllib.request

USER_AGENT = "Mozilla/5.0 (compatible; learn-skill)"
TIMEOUT_SECONDS = 30
SKIP_MARK = "재대조 불가"
LINKS_HEADER = "=== links ==="

DROPPED_TAGS = {"head", "script", "style", "noscript", "template", "svg", "nav", "footer"}
VOID_TAGS = {"area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "source", "track", "wbr"}
BLOCK_TAGS = {"p", "div", "section", "article", "header", "main", "aside", "blockquote", "table", "tr",
              "ul", "ol", "li", "dl", "dt", "dd", "pre", "figure", "figcaption", "details", "summary",
              "h1", "h2", "h3", "h4", "h5", "h6", "td", "th"}
HEADING_TAGS = {"h1": 1, "h2": 2, "h3": 3, "h4": 4, "h5": 5, "h6": 6}
WHITESPACE = re.compile(r"\s+")


class _TextExtractor(html.parser.HTMLParser):
    """Visible text, one block per line.

    With markers, headings become '## text {#id}' for anchors and every link (nav included, so the
    docs table of contents survives) is listed at the end.
    """

    def __init__(self, markers, base_url):
        super().__init__(convert_charrefs=True)
        self.markers = markers
        self.base_url = base_url
        self.canonical = None
        self.links = []  # (text, absolute url)
        self.link_href = None
        self.link_text = []
        self.lines = []
        self.inline = []
        self.stack = []
        self.drop_depth = 0
        self.pre_depth = 0
        self.heading = None  # [level, id]
        self.pending_id = None

    def _flush(self):
        raw = "".join(self.inline)
        self.inline = []
        if self.pre_depth:
            for line in raw.split("\n"):
                if line.strip():
                    self.lines.append(line.rstrip())
            return
        text = WHITESPACE.sub(" ", raw).strip()
        if not text:
            return
        if self.heading and self.markers:
            level, anchor = self.heading
            text = "#" * level + " " + text + (" {#%s}" % anchor if anchor else "")
        self.lines.append(text)

    def handle_starttag(self, tag, attrs):
        attr = dict(attrs)
        anchor = attr.get("id") or (attr.get("name") if tag == "a" else None)
        if tag == "a" and attr.get("href") and not attr["href"].startswith(("javascript:", "mailto:")):
            self.link_href = urllib.parse.urljoin(self.base_url, attr["href"])
            self.link_text = []
        if tag == "link" and "canonical" in (attr.get("rel") or "").split() and attr.get("href"):
            self.canonical = urllib.parse.urljoin(self.base_url, attr["href"])
        if tag in VOID_TAGS:
            if tag == "br" and not self.drop_depth:
                self._flush()
            return
        dropped = tag in DROPPED_TAGS or "hidden" in attr or attr.get("aria-hidden") == "true"
        self.stack.append((tag, dropped))
        if dropped:
            self.drop_depth += 1
        if self.drop_depth:
            return
        if tag in BLOCK_TAGS:
            self._flush()
        if tag == "pre":
            self.pre_depth += 1
        if tag in HEADING_TAGS:
            self.heading = [HEADING_TAGS[tag], anchor or self.pending_id]
            self.pending_id = None
        elif self.heading and anchor and not self.heading[1]:
            self.heading[1] = anchor
        elif tag == "section" and anchor:
            self.pending_id = anchor

    def handle_endtag(self, tag):
        if tag == "a" and self.link_href:
            text = normalize("".join(self.link_text))
            if text and (text, self.link_href) not in self.links:
                self.links.append((text, self.link_href))
            self.link_href = None
        if tag in VOID_TAGS or not any(t == tag for t, _ in self.stack):
            return
        while self.stack:
            open_tag, dropped = self.stack.pop()
            was_dropping = self.drop_depth > 0
            if dropped:
                self.drop_depth -= 1
            if not was_dropping:
                if open_tag in BLOCK_TAGS:
                    self._flush()
                if open_tag == "pre":
                    self.pre_depth -= 1
                if open_tag in HEADING_TAGS:
                    self.heading = None
            if open_tag == tag:
                break

    def handle_data(self, data):
        if self.link_href:
            self.link_text.append(data)
        if not self.drop_depth:
            self.inline.append(data)

    def close(self):
        super().close()
        self._flush()


def extract(source, markers, base_url=""):
    """Return (text, canonical url or None)."""
    parser = _TextExtractor(markers, base_url)
    parser.feed(source)
    parser.close()
    text = "\n".join(parser.lines) + "\n"
    if markers and parser.links:
        text += "\n" + LINKS_HEADER + "\n" + "".join("- %s: %s\n" % link for link in parser.links)
    return text, parser.canonical


def extract_text(source, markers, base_url=""):
    return extract(source, markers, base_url)[0]


def normalize(text):
    return WHITESPACE.sub(" ", text.replace(" ", " ")).strip()


HEADING_ANCHOR = re.compile(r"^#+ .* \{#([^}]+)\}$")
SOURCE_HEADER = re.compile(r"^(source|canonical|rendered): (.+)$")
ANCHOR_PROBE_WORDS = 6


def read_marked(marked_path):
    """Return (header dict, body lines before the links list) of a fetch result file."""
    with open(marked_path, encoding="utf-8") as f:
        lines = f.read().split("\n")
    header = {}
    while lines and SOURCE_HEADER.match(lines[0]):
        key, value = SOURCE_HEADER.match(lines.pop(0)).groups()
        header[key] = value
    if LINKS_HEADER in lines:
        lines = lines[:lines.index(LINKS_HEADER)]
    return header, lines


def find_anchor(lines, quote):
    """Anchor of the nearest heading above the line where the quote starts, or None.

    Lines where the quote's first words appear are candidates; the first one from which the whole
    quote continues wins, since other sentences on the page can open with the same words.
    """
    quote_text = normalize(quote)
    words = quote_text.split(" ")
    probe = " ".join(words[:ANCHOR_PROBE_WORDS])
    anchor = None
    candidates = []  # (line index, anchor)
    for i, line in enumerate(lines):
        heading = HEADING_ANCHOR.match(line)
        if heading:
            anchor = heading.group(1)
            continue
        text = normalize(line)
        # A list quote starts with a short item line and continues on the following lines.
        if probe in text or (text and probe.startswith(text + " ")
                             and probe in normalize(" ".join(lines[i:i + ANCHOR_PROBE_WORDS]))):
            candidates.append((i, anchor))
    for i, candidate_anchor in candidates:
        start = normalize(" ".join(lines[i:i + len(words)])).find(quote_text)
        if 0 <= start < len(normalize(lines[i])):
            return candidate_anchor
    return candidates[0][1] if candidates else None


def page_link(url, quote, cache_dir):
    """The page's canonical url plus the anchor of the section holding the quote.

    Some sites (dev.epicgames.com) rewrite a non-canonical url in the browser on load, which can
    drop the fragment, so the canonical form is the one that reliably lands on the section.
    """
    marked, _ = fetch(url, cache_dir)
    header, lines = read_marked(marked)
    base, sep, given_anchor = url.partition("#")
    page = header.get("canonical") or base
    anchor = given_anchor if sep else find_anchor(lines, quote)
    return page + ("#" + anchor if anchor else "")


def _cache_path(cache_dir, url):
    page_url = url.partition("#")[0]
    return os.path.join(cache_dir, hashlib.sha1(page_url.encode("utf-8")).hexdigest()[:16])


def _ssl_context():
    # Chain and hostname are still verified. Only the RFC 5280 strictness check (default since
    # Python 3.13) is off: corporate TLS-inspection CAs often lack the Authority Key Identifier.
    context = ssl.create_default_context()
    context.verify_flags &= ~ssl.VERIFY_X509_STRICT
    return context


GITHUB_BLOB = re.compile(r"^https://github\.com/([^/]+)/([^/]+)/blob/(.+)$")


def download_url(url):
    """GitHub blob pages render their content with JS; the raw file has the same text."""
    page_url = url.partition("#")[0]
    match = GITHUB_BLOB.match(page_url)
    if match:
        return "https://raw.githubusercontent.com/%s/%s/%s" % match.groups()
    return page_url


MIN_BODY_CHARS = 500
RENDER_TIMEOUT_SECONDS = 90
RENDER_SCRIPT_BUDGET_MS = 10000
BROWSER_ENV = "LEARN_CHROME"
BROWSER_CANDIDATES = [
    r"C:\Program Files\Google\Chrome\Application\chrome.exe",
    r"C:\Program Files (x86)\Google\Chrome\Application\chrome.exe",
    r"C:\Program Files (x86)\Microsoft\Edge\Application\msedge.exe",
    r"C:\Program Files\Microsoft\Edge\Application\msedge.exe",
    "/Applications/Google Chrome.app/Contents/MacOS/Google Chrome",
    "/Applications/Microsoft Edge.app/Contents/MacOS/Microsoft Edge",
]
BROWSER_COMMANDS = ["google-chrome", "chromium", "chromium-browser", "chrome", "msedge"]


def find_browser(candidates=None, exists=os.path.isfile):
    """Path of a Chromium-based browser for headless rendering, or None. LEARN_CHROME overrides."""
    override = os.environ.get(BROWSER_ENV)
    if override:
        return override
    for path in BROWSER_CANDIDATES if candidates is None else candidates:
        if exists(path):
            return path
    if candidates is None:
        for command in BROWSER_COMMANDS:
            path = shutil.which(command)
            if path:
                return path
    return None


def _download(url):
    """Return (body, content type, final url)."""
    request = urllib.request.Request(download_url(url), headers={"User-Agent": USER_AGENT})
    with urllib.request.urlopen(request, timeout=TIMEOUT_SECONDS, context=_ssl_context()) as response:
        charset = response.headers.get_content_charset() or "utf-8"
        return (response.read().decode(charset, errors="replace"),
                response.headers.get_content_type(), response.geturl())


def _render(url, cache_dir):
    """DOM of the page after its scripts ran, from a headless browser. Raises OSError on failure."""
    browser = find_browser()
    if not browser:
        raise OSError("no headless browser found (set %s)" % BROWSER_ENV)
    command = [browser, "--headless=new", "--disable-gpu", "--no-first-run",
               "--user-data-dir=" + os.path.join(cache_dir, "browser-profile"),
               "--virtual-time-budget=%d" % RENDER_SCRIPT_BUDGET_MS, "--dump-dom", download_url(url)]
    try:
        result = subprocess.run(command, capture_output=True, timeout=RENDER_TIMEOUT_SECONDS, check=True)
    except (subprocess.SubprocessError, OSError) as e:
        raise OSError("headless render failed: %s" % e) from e
    return result.stdout.decode("utf-8", errors="replace")


def fetch(url, cache_dir, render=False):
    """Return (marked text path, plain text path).

    Pages that fail to download or come back nearly empty (drawn by JS) are rendered in a headless
    browser when one is installed, so their text stays quotable and checkable. Raises
    OSError/urllib.error.URLError on failure.
    """
    stem = _cache_path(cache_dir, url)
    marked, plain = stem + ".txt", stem + ".plain.txt"
    if os.path.exists(marked) and os.path.exists(plain):
        return marked, plain
    os.makedirs(cache_dir, exist_ok=True)
    rendered = render
    if not render:
        try:
            body, content_type, final_url = _download(url)
            rendered = "html" in content_type and len(normalize(extract_text(body, False))) < MIN_BODY_CHARS
        except (OSError, urllib.error.URLError):
            rendered = True
            if not find_browser():
                raise
        if rendered and not find_browser():
            rendered = False
    if rendered:
        body, content_type, final_url = _render(url, cache_dir), "text/html", url
        if len(normalize(extract_text(body, False))) < MIN_BODY_CHARS:
            raise OSError("page body nearly empty even after headless render (bot check or login page?)")
    canonical = None
    if "html" in content_type:
        marked_text, canonical = extract(body, True, final_url)
        plain_text = extract_text(body, False)
    else:
        marked_text = plain_text = body
    header = "source: %s\n" % url.partition("#")[0]
    if canonical:
        header += "canonical: %s\n" % canonical
    if rendered:
        header += "rendered: chrome\n"
    header += "\n"
    with open(marked, "w", encoding="utf-8", newline="\n") as f:
        f.write(header + marked_text)
    with open(plain, "w", encoding="utf-8", newline="\n") as f:
        f.write(plain_text)
    return marked, plain


QUOTE_BLOCK = re.compile(r"^[ \t]*#\+begin_quote[^\n]*\n(.*?)\n[ \t]*#\+end_quote", re.IGNORECASE | re.DOTALL | re.MULTILINE)
SOURCE_LINE = re.compile(r"출처:\s*\[\[([^\]]+)\]")
SOURCE_LOOKAHEAD_LINES = 3


def parse_org_quotes(org_text):
    """Yield (line number, quote, source line or None) for every quote block."""
    for match in QUOTE_BLOCK.finditer(org_text):
        body = "\n".join(re.sub(r"^(\s*),", r"\1", line) for line in match.group(1).split("\n"))
        line_no = org_text.count("\n", 0, match.start()) + 1
        rest = org_text[match.end():].split("\n")[1:1 + SOURCE_LOOKAHEAD_LINES]
        source = next((line for line in rest if "출처:" in line), None)
        yield line_no, normalize(body), source


def check(org_path, cache_dir):
    with open(org_path, encoding="utf-8") as f:
        org_text = f.read()
    failed = 0
    for line_no, quote, source in parse_org_quotes(org_text):
        status = _check_one(quote, source, cache_dir)
        if status not in ("OK", "SKIP"):
            failed += 1
        print("%s:%d: %s: %s" % (org_path, line_no, status, quote[:60]))
    return 2 if failed else 0


def _check_one(quote, source, cache_dir):
    if source is None:
        return "NO_SOURCE"
    if SKIP_MARK in source:
        return "SKIP"
    link_match = SOURCE_LINE.search(source)
    if not link_match:
        return "NO_SOURCE"
    try:
        _, plain = fetch(link_match.group(1), cache_dir)
    except (OSError, urllib.error.URLError) as e:
        return "FETCH_FAILED (%s)" % e
    with open(plain, encoding="utf-8") as f:
        page = normalize(f.read())
    return "OK" if quote in page else "MISSING_IN_PAGE"


YT_INITIAL_DATA = re.compile(r"var ytInitialData = (\{.*?\});</script>", re.DOTALL)
YT_MAX_RESULTS = 10
Video = collections.namedtuple("Video", "video_id title channel handle length")


def youtube_search_url(query, channel=None):
    """Site-wide search, or search inside one channel (@handle).

    Web search engines rarely return youtube.com results, and site-wide YouTube search ranks fan
    channels above the official one, so searching inside the official channel is the reliable way.
    """
    if channel:
        return "https://www.youtube.com/%s/search?%s" % (channel, urllib.parse.urlencode({"query": query}))
    return "https://www.youtube.com/results?" + urllib.parse.urlencode({"search_query": query})


def _yt_text(obj):
    if not obj:
        return ""
    if "simpleText" in obj:
        return obj["simpleText"]
    return "".join(run.get("text", "") for run in obj.get("runs", []))


def _video_renderers(node):
    if isinstance(node, dict):
        if "videoRenderer" in node:
            yield node["videoRenderer"]
        for value in node.values():
            yield from _video_renderers(value)
    elif isinstance(node, list):
        for value in node:
            yield from _video_renderers(value)


def parse_videos(page):
    """Videos in a YouTube search page, in page order. ValueError if the page has no result data."""
    match = YT_INITIAL_DATA.search(page)
    if not match:
        raise ValueError("no ytInitialData in page (consent or error page?)")
    videos = []
    for renderer in _video_renderers(json.loads(match.group(1))):
        owner = renderer.get("ownerText") or renderer.get("longBylineText") or {}
        runs = owner.get("runs") or [{}]
        browse = runs[0].get("navigationEndpoint", {}).get("browseEndpoint", {})
        videos.append(Video(renderer["videoId"], _yt_text(renderer.get("title")), _yt_text(owner),
                            browse.get("canonicalBaseUrl", "").lstrip("/"), _yt_text(renderer.get("lengthText"))))
    return videos


def format_video(video):
    return "https://www.youtube.com/watch?v=%s | %s | %s (%s) | %s" % (
        video.video_id, video.title, video.channel, video.handle, video.length)


def youtube_search(query, channel=None):
    request = urllib.request.Request(youtube_search_url(query, channel),
                                     headers={"User-Agent": USER_AGENT, "Accept-Language": "en"})
    with urllib.request.urlopen(request, timeout=TIMEOUT_SECONDS, context=_ssl_context()) as response:
        page = response.read().decode(response.headers.get_content_charset() or "utf-8", errors="replace")
    return parse_videos(page)[:YT_MAX_RESULTS]


def _option(argv, name):
    if name in argv:
        i = argv.index(name)
        if i + 1 < len(argv):
            return argv[:i] + argv[i + 2:], argv[i + 1]
    return argv, None


def main(argv):
    args, cache_dir = _option(argv[1:], "--cache")
    render = "--render" in args
    args = [a for a in args if a != "--render"]
    if len(args) == 2 and args[0] == "fetch" and cache_dir:
        try:
            marked, _ = fetch(args[1], cache_dir, render)
        except (OSError, urllib.error.URLError) as e:
            print("quotes: fetch failed: %s: %s" % (args[1], e), file=sys.stderr)
            return 1
        print(marked)
        return 0
    if len(args) == 3 and args[0] == "link" and cache_dir:
        try:
            print(page_link(args[1], args[2], cache_dir))
        except (OSError, urllib.error.URLError) as e:
            print("quotes: fetch failed: %s: %s" % (args[1], e), file=sys.stderr)
            return 1
        return 0
    if len(args) >= 2 and args[0] == "youtube":
        args, channel = _option(args, "--channel")
        if len(args) == 2:
            try:
                videos = youtube_search(args[1], channel)
            except (OSError, urllib.error.URLError, ValueError) as e:
                print("quotes: youtube search failed: %s: %s" % (args[1], e), file=sys.stderr)
                return 1
            for video in videos:
                print(format_video(video))
            return 0
    if len(args) == 2 and args[0] == "check" and cache_dir:
        try:
            return check(args[1], cache_dir)
        except OSError as e:
            print("quotes: cannot read %s: %s" % (args[1], e), file=sys.stderr)
            return 1
    print(__doc__, file=sys.stderr)
    return 1


if __name__ == "__main__":
    sys.exit(main(sys.argv))
