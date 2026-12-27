"""Check the public API, links and quickstart after sbt docs/paradox."""

import json
import re
import subprocess
import tempfile
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urlsplit


SITE = Path("docs/target/paradox/site/main").resolve()
BASE = "https://johnynek.github.io/bosatsu/"
API = SITE / "generated/core_alpha"


class Page(HTMLParser):
    def __init__(self, path):
        super().__init__()
        self.canonicals = []
        self.links = set()
        self.anchors = set()
        self.redirect = None
        self.feed(path.read_text(encoding="utf-8"))
        self.close()

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        if "id" in attrs:
            self.anchors.add(attrs["id"])
        if tag == "a" and "name" in attrs:
            self.anchors.add(attrs["name"])
        if tag == "link" and attrs.get("rel") == "canonical":
            self.canonicals.append(attrs["href"])
        if tag == "a" and "href" in attrs:
            self.links.add(attrs["href"])
        if tag == "meta" and attrs.get("http-equiv") == "refresh":
            self.redirect = attrs["content"].split("url=", 1)[1]


def check_site():
    config = json.loads(Path("test_workspace/core_alpha_conf.json").read_text())
    packages = set(config["exported_packages"]) | {"Bosatsu/Predef"}
    pages = {path: Page(path) for path in SITE.rglob("*.html")}
    index = pages[API / "index.html"]
    for name in sorted(packages):
        if f"{name}.html" not in index.links:
            raise SystemExit(f"Missing public API entry for {name}")

    redirects = {path for path, page in pages.items() if page.redirect}
    for suffix in (".md", ".html"):
        files = set(API.rglob("*" + suffix)) - redirects
        expected = {API / (name + suffix) for name in packages | {"index"}}
        if files != expected:
            raise SystemExit(f"API files differ from exports: {sorted(files ^ expected)}")

    for path, page in pages.items():
        expected = page.redirect or BASE + path.relative_to(SITE).as_posix()
        if page.canonicals != [expected]:
            raise SystemExit(f"{path}: expected canonical {expected}, got {page.canonicals}")
        for link in page.links:
            url = urlsplit(link)
            if url.scheme or url.netloc:
                continue
            target = (path.parent / unquote(url.path)).resolve() if url.path else path
            if not target.is_file() or (
                target in pages
                and url.fragment
                and unquote(url.fragment) not in pages[target].anchors
            ):
                raise SystemExit(f"{path}: missing link target {link}")


def check_quickstart():
    # Exercise the documented source with the freshly built compiler. Avoid
    # executing shell snippets or downloading release binaries in PR builds.
    guide = Path("docs/src/main/paradox/getting_started.md").read_text()
    (source,) = re.findall(r"^```bosatsu\n(.*?)^```$", guide, re.M | re.S)
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "Delivery.bosatsu"
        path.write_text(source, encoding="utf-8")
        args = ["--input", str(path), "--color", "none"]
        quote = subprocess.check_output(
            ["./bosatsuj", "tool", "eval", *args, "--main", "MyLib/Delivery::quote"],
            text=True,
        ).strip()
        if quote != "5: Bosatsu/Predef::Int":
            raise SystemExit(f"Unexpected quickstart result: {quote}")
        subprocess.run(["./bosatsuj", "tool", "test", *args], check=True)


if __name__ == "__main__":
    check_site()
    check_quickstart()
