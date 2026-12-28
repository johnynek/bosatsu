"""Build a local search index from Paradox's rendered articles."""

import json
import sys
from html.parser import HTMLParser
from pathlib import Path


class Article(HTMLParser):
    def __init__(self, path):
        super().__init__()
        self.path = path
        self.package = path.startswith("generated/core_alpha/Bosatsu/")
        self.sections = {}
        self.inside = False
        self.skip = None
        self.anchor = ""
        self.heading = None
        self.body = None

    def handle_starttag(self, tag, attrs):
        if tag == "article":
            self.inside = True
        if not self.inside:
            return
        attrs = dict(attrs)
        if "snippet-button" in attrs.get("class", "").split():
            self.skip = tag
        elif self.body is not None and tag in ("p", "li", "pre", "br", "td", "th"):
            self.body.append(" ")
        elif tag in ("h1", "h2", "h3"):
            self.heading = []
        elif tag == "a":
            # Core API links distinguish type-foo from value-foo. The stable
            # id comes just before the heading, which has its own generic name.
            if self.package and attrs.get("id", "").startswith(("type-", "value-")):
                self.anchor = attrs["id"]
            elif self.heading is not None and not self.anchor:
                self.anchor = attrs.get("name", "")

    def handle_data(self, data):
        if not self.inside or self.skip:
            return
        if self.heading is not None:
            self.heading.append(data)
        elif self.body is not None:
            if self.package and data.startswith(("references: ", "source code: ")):
                self.skip = "p"
            else:
                self.body.append(data)

    def handle_endtag(self, tag):
        if tag == "article":
            self.inside = False
        if not self.inside:
            return
        if tag == self.skip:
            self.skip = None
        if tag in ("h1", "h2", "h3"):
            title = " ".join("".join(self.heading).split())
            self.heading = None
            anchor, self.anchor = self.anchor, ""
            if tag == "h1":
                self.page = title
            # Package indexes repeat every symbol. Keep the package itself
            # and individual API entries, with constructors under their type.
            if self.package and tag == "h2":
                self.body = None
                return
            url = self.path if tag == "h1" else f"{self.path}#{anchor}"
            # Some sections share an anchor (e.g. overloaded numeric operators).
            # Offer one destination containing the text of the whole group.
            section = self.sections.setdefault(
                url, dict(url=url, page=self.page, title=title, text=[])
            )
            self.body = section["text"]
            if anchor == "value-operator":
                section["title"] = "Operators"


def sections(site):
    for path in sorted(site.rglob("*.html")):
        article = Article(path.relative_to(site).as_posix())
        article.feed(path.read_text(encoding="utf-8"))
        article.close()
        # Redirects for former API pages have no article.
        for section in article.sections.values():
            section["text"] = " ".join("".join(section["text"]).split())
            yield section


if __name__ == "__main__":
    site = Path(sys.argv[1])
    entries = list(sections(site))
    # A classic script works over file:// as well as on GitHub Pages.
    data = json.dumps(entries, ensure_ascii=False, separators=(",", ":"))
    (site / "js" / "search-index.js").write_text(
        f"window.bosatsuSearchIndex = {data};\n", encoding="utf-8"
    )
    print(f"Indexed {len(entries)} documentation sections")
