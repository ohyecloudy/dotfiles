"""Reduce an HTML file to markdown-like text that keeps only its document structure.

Exists so the to-org skill reads headings, lists, tables and code instead of tens of KB of markup,
scripts and styles. Output is a reading aid for the model, not a faithful markdown conversion.

Usage: python3 -I -X utf8 html_to_text.py <file.html>   (text on stdout, exit 1 on unreadable input)
"""

import html.parser
import re
import sys

DROPPED_TAGS = {"head", "script", "style", "noscript", "template", "svg"}
VOID_TAGS = {"area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "source", "track", "wbr"}
BLOCK_TAGS = {"p", "div", "section", "article", "header", "footer", "main", "nav", "aside", "blockquote", "table",
              "ul", "ol", "figure", "figcaption", "details", "summary"}
HEADING_TAGS = {"h1": 1, "h2": 2, "h3": 3, "h4": 4, "h5": 5, "h6": 6}
CELL_TAGS = {"td", "th"}
DISPLAY_NONE = re.compile(r"display\s*:\s*none", re.IGNORECASE)
WHITESPACE = re.compile(r"\s+")
LIST_INDENT = "  "

# Kinds of emitted blocks: consecutive "item" or "row" blocks are joined by one newline, others by a blank line.
ITEM, ROW, BLOCK = "item", "row", "block"


class _Converter(html.parser.HTMLParser):
    def __init__(self):
        super().__init__(convert_charrefs=True)
        self.blocks = []  # (kind, text)
        self.inline = []
        self.stack = []  # (tag, dropped) for open non-void elements
        self.drop_depth = 0
        self.lists = []  # [tag, next ordinal]
        self.item_prefix = None
        self.heading_level = None
        self.pre_depth = 0
        self.pre_text = []
        self.row = None

    # --- emission ---

    def _emit(self, kind, text):
        self.blocks.append((kind, text))

    def _flush(self):
        text = WHITESPACE.sub(" ", "".join(self.inline)).strip()
        self.inline = []
        if not text:
            return
        if self.heading_level:
            self._emit(BLOCK, "#" * self.heading_level + " " + text)
        elif self.item_prefix is not None:
            self._emit(ITEM, self.item_prefix + text)
            # Text after a nested list inside the same <li> continues as an indented line.
            self.item_prefix = LIST_INDENT * len(self.lists)
        else:
            self._emit(BLOCK, text)

    def render(self):
        out = []
        prev = None
        for kind, text in self.blocks:
            if prev is not None:
                out.append("\n" if kind == prev and kind in (ITEM, ROW) else "\n\n")
            out.append(text)
            prev = kind
        return "".join(out) + "\n" if out else ""

    # --- parser callbacks ---

    def handle_starttag(self, tag, attrs):
        if tag in VOID_TAGS:
            if tag == "br" and not self.drop_depth:
                self._flush()
            return
        attr = dict(attrs)
        dropped = (tag in DROPPED_TAGS or "hidden" in attr
                   or bool(DISPLAY_NONE.search(attr.get("style") or "")))
        self.stack.append((tag, dropped))
        if dropped:
            self.drop_depth += 1
        if self.drop_depth:
            return
        if self.pre_depth:
            if tag == "pre":
                self.pre_depth += 1
            return
        self._open(tag)

    def _open(self, tag):
        if tag == "pre":
            self._flush()
            self.pre_depth = 1
            self.pre_text = []
        elif tag in HEADING_TAGS:
            self._flush()
            self.heading_level = HEADING_TAGS[tag]
        elif tag in ("ul", "ol"):
            self._flush()
            self.lists.append([tag, 1])
        elif tag == "li":
            self._flush()
            depth = max(len(self.lists), 1)
            marker = "- "
            if self.lists and self.lists[-1][0] == "ol":
                marker = "%d. " % self.lists[-1][1]
                self.lists[-1][1] += 1
            self.item_prefix = LIST_INDENT * (depth - 1) + marker
        elif tag == "tr":
            self._flush()
            self.row = []
        elif tag in CELL_TAGS:
            self.inline = []
        elif tag == "code":
            self.inline.append("`")
        elif tag in BLOCK_TAGS:
            self._flush()

    def handle_endtag(self, tag):
        if tag in VOID_TAGS or not any(t == tag for t, _ in self.stack):
            return
        # Pop elements left open by sloppy markup until the matching one.
        while self.stack:
            open_tag, dropped = self.stack.pop()
            was_dropping = self.drop_depth > 0
            if dropped:
                self.drop_depth -= 1
            if not was_dropping:
                self._close(open_tag)
            if open_tag == tag:
                break

    def _close(self, tag):
        if self.pre_depth:
            if tag == "pre":
                self.pre_depth -= 1
                if not self.pre_depth:
                    body = "".join(self.pre_text).strip("\n")
                    self._emit(BLOCK, "```\n" + body + "\n```")
            return
        if tag in HEADING_TAGS:
            self._flush()
            self.heading_level = None
        elif tag in ("ul", "ol"):
            self._flush()
            if self.lists:
                self.lists.pop()
            self.item_prefix = None
        elif tag == "li":
            self._flush()
            self.item_prefix = None
        elif tag in CELL_TAGS:
            if self.row is not None:
                self.row.append(WHITESPACE.sub(" ", "".join(self.inline)).strip())
            self.inline = []
        elif tag == "tr":
            if self.row:
                self._emit(ROW, "| " + " | ".join(self.row) + " |")
            self.row = None
        elif tag == "code":
            self.inline.append("`")
        elif tag in BLOCK_TAGS:
            self._flush()

    def handle_data(self, data):
        if self.drop_depth:
            return
        if self.pre_depth:
            self.pre_text.append(data)
        else:
            self.inline.append(data)

    def close(self):
        super().close()
        self._flush()


def convert(text):
    parser = _Converter()
    parser.feed(text)
    parser.close()
    return parser.render()


def main(argv):
    if len(argv) != 2:
        print("usage: html_to_text.py <file.html>", file=sys.stderr)
        return 1
    try:
        with open(argv[1], encoding="utf-8", errors="replace") as f:
            source = f.read()
    except OSError as e:
        print("html_to_text: cannot read %s: %s" % (argv[1], e.strerror), file=sys.stderr)
        return 1
    sys.stdout.write(convert(source))
    return 0


if __name__ == "__main__":
    sys.exit(main(sys.argv))
