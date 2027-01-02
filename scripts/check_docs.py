"""Check the public API, navigation and introductory examples after sbt docs/paradox."""

import json
import re
import shutil
import subprocess
import tempfile
from html.parser import HTMLParser
from pathlib import Path
from urllib.parse import unquote, urlsplit


SITE = Path("docs/target/paradox/site/main").resolve()
SOURCE = Path("docs/src/main/paradox")
CONFIG = Path("docs/examples/config/Config.bosatsu")
PARCELS = Path("docs/examples/learn/Parcels.bosatsu")
BASE = "https://johnynek.github.io/bosatsu/"
API = SITE / "generated/core_alpha"
GUIDE_SOURCES = sorted(SOURCE.glob("language_*.md"))

# Fragments published on the original single-page guide, including Paradox's
# trailing hyphens. Keep this list independent of the current chapter titles.
GUIDE_BOOKMARKS = set("""
    language-guide what-means quick-start-5-minutes- source-files-and-packages
    literals signed-big-integers unicode-strings character-literals
    lists-and-list-comprehensions dictionary-literals-and-comprehensions
    bindings naming-style block-expressions left-apply-syntax functions
    scope-difference-for-defs method-syntax operators recursive-functions
    loops-with-recur-and-loop- pattern-matching custom-data-types structs
    limited-recursion-in-custom-data-types tuples enums pattern-matching-on-custom-types
    types kinds-and-variance-annotations existential-types the-bosatsu-predef
    packages value-usage-requirements type-check-only-todo testing
    purity-effects-and-prog external-types-functions-and-values note-on-totality
""".split())


class Page(HTMLParser):
    def __init__(self, path):
        super().__init__()
        self.path = path
        self.canonicals = []
        self.links = set()
        self.anchors = set()
        self.bookmarks = {}
        self.redirect = None
        self.feed(path.read_text(encoding="utf-8"))
        self.close()

    def handle_starttag(self, tag, attrs):
        attrs = dict(attrs)
        # Paradox emits a bare pre for an unlabelled fence. Even an explicit
        # text fence gets the wrapper and opts out of highlighting with nocode.
        if tag == "pre" and "prettyprint" not in attrs.get("class", "").split():
            raise SystemExit(
                f"{self.path}:{self.getpos()[0]}: label the code fence with a language or text"
            )
        # A link can have both id and name for the same destination.
        anchors = {attrs.get("id")}
        if tag == "a":
            anchors.add(attrs.get("name"))
        for anchor in anchors - {None}:
            if anchor in self.anchors:
                raise SystemExit(f"{self.path}:{self.getpos()[0]}: duplicate anchor #{anchor}")
            self.anchors.add(anchor)
        if tag == "link" and attrs.get("rel") == "canonical":
            self.canonicals.append(attrs["href"])
        if tag == "link" and attrs.get("rel") == "stylesheet":
            self.links.add(attrs["href"])
        if tag == "script" and "src" in attrs:
            self.links.add(attrs["src"])
        if tag == "a" and "href" in attrs:
            self.links.add(attrs["href"])
            # Paradox headings have a name, hand-written topic links an id.
            bookmark = attrs.get("id") or attrs.get("name")
            if bookmark:
                self.bookmarks[bookmark] = attrs["href"]
        if tag == "meta" and attrs.get("http-equiv") == "refresh":
            self.redirect = attrs["content"].split("url=", 1)[1]


def check_site():
    config = json.loads(Path("test_workspace/core_alpha_conf.json").read_text())
    packages = set(config["exported_packages"]) | {"Bosatsu/Predef"}
    pages = {path: Page(path) for path in SITE.rglob("*.html")}
    guide = pages[SITE / "language_guide.html"]
    if missing := GUIDE_BOOKMARKS - guide.bookmarks.keys():
        raise SystemExit(f"Missing Language Guide bookmarks: {sorted(missing)}")
    guide_pages = {source.with_suffix(".html").name for source in GUIDE_SOURCES}
    for bookmark in GUIDE_BOOKMARKS:
        link = guide.bookmarks[bookmark]
        if link != "#" + bookmark and urlsplit(link).path not in guide_pages:
            raise SystemExit(f"Unexpected Language Guide bookmark: #{bookmark} -> {link}")
    for name in guide_pages:
        if name not in guide.links or not any(
            link.startswith(name + "#") for link in pages[SITE / name].links
        ):
            raise SystemExit(f"Missing Language Guide navigation or outline for {name}")
    index = pages[API / "index.html"]
    for name in sorted(packages):
        if f"{name}.html" not in index.links:
            raise SystemExit(f"Missing public API entry for {name}")

    redirects = {path for path, page in pages.items() if page.redirect}
    check_search(pages, redirects)
    for suffix in (".md", ".html"):
        files = set(API.rglob("*" + suffix)) - redirects
        expected = {API / (name + suffix) for name in packages | {"index"}}
        if files != expected:
            raise SystemExit(f"API files differ from exports: {sorted(files ^ expected)}")

    for path, page in pages.items():
        if not page.redirect:
            root = "../" * len(path.parent.relative_to(SITE).parts)
            for link in (
                BASE + "compiler/", root + "generated/core_alpha/index.html",
                root + "css/bosatsu.css", root + "lib/prettify/prettify.js",
                root + "lib/prettify/lang-scala.js", root + "js/bosatsu.js",
                root + "js/search.js",
            ):
                if link not in page.links:
                    raise SystemExit(f"{path}: missing documentation link {link}")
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


def check_search(pages, redirects):
    index = (SITE / "js/search-index.js").read_text(encoding="utf-8")
    entries = json.loads(index.partition(" = ")[2].strip().removesuffix(";"))
    urls = {entry["url"] for entry in entries}
    if len(urls) != len(entries):
        raise SystemExit("Duplicate destinations in documentation search")
    indexed = {SITE / url for url in urls if "#" not in url}
    expected = pages.keys() - redirects
    if indexed != expected:
        raise SystemExit(f"Search pages differ from site: {indexed ^ expected}")
    for url in urls:
        path, separator, fragment = url.partition("#")
        target = SITE / path
        if target not in expected or (separator and fragment not in pages[target].anchors):
            raise SystemExit(f"Broken search destination: {url}")
    subprocess.run(["node", "scripts/check_docs_search.js", str(SITE)], check=True)


def examples(path, language="bosatsu"):
    markdown = path.read_text(encoding="utf-8")
    return re.findall(rf"^```{language}\n(.*?)^```$", markdown, re.M | re.S)


def regions(path):
    source = path.read_text(encoding="utf-8")
    return dict(re.findall(r"^# #(\w+)\n(.*?)^# #\1$", source, re.M | re.S))


def check_guide_packages():
    # Check complete Language Guide packages together, including imports
    # across examples. Other fences are fragments or intentional errors.
    with tempfile.TemporaryDirectory() as tmp:
        for page in GUIDE_SOURCES:
            for i, source in enumerate(examples(page)):
                if source.startswith("package "):
                    (Path(tmp) / f"{page.stem}{i}.bosatsu").write_text(source, encoding="utf-8")
        # Readers can paste each region into a fresh browser editor.
        # Check it without the surrounding bindings and test suite.
        for path in [Path("docs/examples/idiomatic/Shipping.bosatsu"), PARCELS]:
            for name, snippet in regions(path).items():
                (Path(tmp) / f"{name}.bosatsu").write_text(
                    f"package Example/{name.capitalize()}\n\n{snippet}", encoding="utf-8"
                )
        subprocess.run(
            [
                "./bosatsuj", "tool", "test", "--color", "none",
                "--input_dir", tmp,
                "--input_dir", "docs/examples/idiomatic",
                "--input", PARCELS,
                "--input", CONFIG,
                "--input", "test_workspace/Int64.bosatsu",
            ],
            check=True,
        )


def check_config_outputs():
    # The guides include Config.bosatsu directly. GitHub needs a copy in the README.
    readme = Path("README.md")
    if CONFIG.read_text(encoding="utf-8") not in examples(readme):
        raise SystemExit(f"The README should use the tested example from {CONFIG}")
    write = [
        "./bosatsuj", "tool", "json", "write",
        "--input", CONFIG,
    ]
    guide = SOURCE / "generating_json.md"
    for language, flags in [("json", []), ("yaml", ["--yaml"])]:
        (expected,) = examples(guide, language)
        # The playground selects the last value. The CLI examples name the export.
        for main in ("MyLib/Config", "MyLib/Config::production"):
            actual = subprocess.check_output([*write, "--main", main, *flags], text=True)
            if actual.strip() != expected.strip():
                raise SystemExit(f"Unexpected {language} output for {main} in {guide}: {actual}")
        if language == "yaml" and expected not in examples(readme, "yaml"):
            raise SystemExit("The README should show the same production YAML as the guide")


def check_diagnostics(args, expected):
    result = subprocess.run(
        ["./bosatsuj", "tool", "check", "--color", "none", *args],
        text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT,
    )
    if result.returncode == 0:
        raise SystemExit(f"Expected compiler errors for {list(expected)}")
    # Match each excerpt in its own file's diagnostic, ignoring line wrapping.
    reports = [" ".join(r.split()) for r in re.split(r"(?m)^-{3,}$", result.stdout)]
    for filename, message in expected.items():
        if not any(filename in r and " ".join(message.split()) in r for r in reports):
            raise SystemExit(f"{filename}: expected {message!r}, got {result.stdout}")


def check_compiler_errors():
    guide = SOURCE / "compiler_errors.md"
    sections = re.split(r"^### ", guide.read_text(encoding="utf-8"), flags=re.M)[1:]
    if not sections:
        raise SystemExit(f"{guide}: no compiler errors found")

    library = ["--input_dir", "docs/examples/delivery/library/src/MyLib"]
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        broken, fixed = root / "broken", root / "fixed"
        broken.mkdir()
        fixed.mkdir()
        expected = {}
        for section in sections:
            title = section.splitlines()[0]
            blocks = re.findall(r"^```(\w+)\n(.*?)^```$", section, re.M | re.S)
            if [lang for lang, _ in blocks] != ["text", "bosatsu", "bosatsu"]:
                raise SystemExit(f"{guide}: expected a message, failing example and fix in {title}")
            message, before, after = (code for _, code in blocks)
            name = "".join(re.findall(r"[A-Za-z]+", title.title()))
            filename = f"{name}.bosatsu"
            # A parse failure stops compilation before other errors can be
            # reported. Check those files separately and batch the rest.
            syntax_error = message.startswith("failed to parse")
            for directory, snippet in [(root if syntax_error else broken, before), (fixed, after)]:
                if not snippet.startswith("package "):
                    snippet = f"package Errors/{name}\n\n{snippet}"
                (directory / filename).write_text(snippet, encoding="utf-8")
            if syntax_error:
                check_diagnostics(["--input", root / filename], {filename: message})
            else:
                expected[filename] = message

        # The homepage and Why Bosatsu? exercises cover every case but
        # recurse on the same input. Check that they fail for that reason.
        (delivery,) = examples(SOURCE / "index.md")
        config = CONFIG.read_text(encoding="utf-8")
        for name, source, before, after in [
            ("DeliveryLoop", "package DeliveryLoop\n\n" + delivery,
             "case Shipping: 5", "case Shipping: fee(Shipping)"),
            ("ConfigLoop", config, "case Production: 3", "case Production: replicas(Production)"),
        ]:
            edited = source.replace("match ", "loop ", 1).replace(before, after)
            filename = name + ".bosatsu"
            (broken / filename).write_text(edited, encoding="utf-8")
            expected[filename] = "not lexicographically smaller"

        # Change one keyword or argument at a time in the two sums.
        (sums,) = [
            snippet for snippet in examples(SOURCE / "already_functional.md")
            if snippet.startswith("def sum_left(")
        ]
        for name, before, after, message in [
            ("Unmarked", "loop xs:", "match xs:", "invalid recursion on sum_left"),
            ("PendingAdd", "recur xs:", "loop xs:", "loop requires all recursive calls to sum_right"),
            ("AllTail", "loop xs:", "recur xs:", "recursive calls to sum_left are all tail-position"),
            ("SameInput", "sum_left(rest,", "sum_left(xs,", "not lexicographically smaller"),
        ]:
            filename = name + ".bosatsu"
            edited = sums.replace(before, after, 1)
            (broken / filename).write_text(
                f"package Errors/{name}\n\n{edited}", encoding="utf-8"
            )
            expected[filename] = message

        # Remove one branch or one alternative as in the pattern matching guide.
        parcels = regions(PARCELS)
        for region, remove, missing in [
            ("tracking", '    case Some(Order(Ship("$.{c}"))): "$.{c}"\n',
             "Some(Order(Ship('$.{_}')))"),
            ("dispatch", " | Shipped(code)", "[Shipped(_), *_]"),
        ]:
            edited = parcels[region].replace(remove, "")
            filename = region + ".bosatsu"
            (broken / filename).write_text(
                f"package Errors/{region.capitalize()}\n\n{edited}", encoding="utf-8"
            )
            expected[filename] = "non-total match, missing: " + missing

        check_diagnostics(["--input_dir", broken, *library], expected)
        subprocess.run(
            ["./bosatsuj", "tool", "test", "--color", "none", "--input_dir", fixed, *library],
            check=True,
        )


def check_quickstart():
    # Exercise the documented source with the freshly built compiler. Avoid
    # executing shell snippets or downloading release binaries in PR builds.
    (source,) = examples(SOURCE / "getting_started.md")
    (intro,) = examples(SOURCE / "index.md")
    if intro not in source:
        raise SystemExit("The homepage should use the tested quickstart example")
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


def check_browser_lesson():
    # The browser supplies a package header and evaluates the final binding.
    broken, express_case, assertion = examples(SOURCE / "start.md")
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "WebDemo.bosatsu"
        args = ["--input", str(path), "--color", "none"]
        evaluate = ["./bosatsuj", "tool", "eval", *args, "--main_file", str(path)]
        source = "package WebDemo\n\n" + broken
        path.write_text(source, encoding="utf-8")
        result = subprocess.run(
            evaluate, text=True, stdout=subprocess.PIPE, stderr=subprocess.STDOUT
        )
        if result.returncode == 0 or "non-total match, missing: Express" not in result.stdout:
            raise SystemExit(f"Expected a missing Express case, got {result.stdout}")

        fixed = source.replace(
            "\n\nquote = fee(Shipping)", f"\n{express_case}\nquote = fee(Express)"
        )
        path.write_text(fixed, encoding="utf-8")
        quote = subprocess.check_output(evaluate, text=True).strip()
        if quote != "10: Bosatsu/Predef::Int":
            raise SystemExit(f"Unexpected browser lesson result: {quote}")
        path.write_text(fixed + "\n" + assertion, encoding="utf-8")
        subprocess.run(
            ["./bosatsuj", "tool", "test", *args, "--test_file", str(path)], check=True
        )


def check_introductions():
    (first,) = examples(SOURCE / "faq.md")
    checkout, dotted, ternary, parse, forms, display, exports, receipts = examples(
        SOURCE / "pythonistas.md"
    )
    calls, mapping, sums, lines, monoid, monad, step = examples(SOURCE / "already_functional.md")
    loop_len, recur_len = [
        snippet for snippet in examples(SOURCE / "language_recursion.md")
        if snippet.startswith("def len(")
    ]
    source = Path("docs/examples/learn/Orders.bosatsu").read_text(encoding="utf-8")
    test = ["./bosatsuj", "tool", "test", "--color", "none"]

    # Replace just the price function, then add the third delivery option.
    types, price, inputs = checkout.split("\n\n")
    dotted_checkout = "".join(checkout.splitlines(keepends=True)[:-2]) + dotted
    conditional = checkout.replace(price, ternary)
    new_types = types.replace("Pickup, Shipping", "Pickup, Shipping, Express")
    new_inputs = inputs.replace("Order(12, Shipping)", "Order(12, Express)")
    express = f"{new_types}\n\n{ternary}\n{new_inputs}"
    fixed = f"{new_types}\n\n{price}\n    case Express: add(subtotal, 10)\n\n{new_inputs}"

    # Check the public API and the browser examples in one compiler invocation.
    with tempfile.TemporaryDirectory() as tmp:
        path = Path(tmp) / "Orders.bosatsu"
        public = source.replace(
            "package Shop/Orders\n", f"package Shop/Orders\n\n{exports}"
        )
        path.write_text(public, encoding="utf-8")
        (Path(tmp) / "Receipts.bosatsu").write_text(receipts, encoding="utf-8")
        for name, snippet, expected in [
            ("First", first, "results matches (None, Some(5))"),
            ("Checkout", checkout, "bill matches 25"),
            ("Dotted", dotted_checkout, "bill matches 25"),
            ("Conditional", conditional, "bill matches 25"),
            ("Express", express, "bill matches 20"),
            ("Fixed", fixed, "bill matches 30"),
            (
                "Forms",
                "from Shop/Orders import read_order\n\n" + forms,
                "answer matches (True, True)",
            ),
            ("Display", display, 'labels matches ["free", "1 credit", "25 credits"]'),
            ("Calls", calls, "bill matches 30"),
            ("Mapping", mapping, "prices matches [17, 13]"),
            ("Sums", sums, "sums matches (25, 25)"),
            ("LoopLength", loop_len, "len([7, 8]) matches 2"),
            ("RecurLength", recur_len, "len([7, 8]) matches 2"),
            ("Lines", lines, 'labels matches ["pickup", "25"]'),
            ("Monoid", monoid, "results matches (5, 6, 6)"),
            ("Monad", monad, "results matches ([17, 13], Some(17), None)"),
        ]:
            (Path(tmp) / f"{name}.bosatsu").write_text(
                f'package {name}\n\n{snippet}\ntest = Assertion({expected}, "{name}")\n',
                encoding="utf-8",
            )
        subprocess.run([*test, "--input_dir", tmp], check=True)

        # Apply the two edits the reader makes to the shared package.
        args = ["--input", str(path), "--main_file", str(path), "--color", "none"]
        before, after = source.split("bill = total(orders)\n")
        path.write_text(before + parse + after, encoding="utf-8")
        result = subprocess.check_output(["./bosatsuj", "tool", "eval", *args], text=True)
        if not result.startswith("None:"):
            raise SystemExit(f"Expected the misspelled delivery to fail, got {result}")

        before, after = source.split(
            "  [price(order) for order in orders].foldl_List(0, add)\n"
        )
        path.write_text(before + step + after, encoding="utf-8")
        subprocess.run([*test, "--input", str(path)], check=True)


def check_cli_reference():
    # The CLI prints one usage line per command and exits nonzero for --help.
    commands = set()
    for args in ([], ["tool"]):
        help_text = subprocess.run(
            ["./bosatsuj", *args, "--help"],
            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True,
        ).stdout
        names = re.findall(r"^ +bosatsu ((?:tool )?[\w-]+)$", help_text, re.M)
        if not names:
            raise SystemExit(f"Could not read compiler commands from help: {help_text}")
        commands.update(names)

    reference = (SOURCE / "cli.md").read_text(encoding="utf-8")
    documented = set(re.findall(r"^(?:- )?`((?:tool )?[a-z][\w-]*)` ", reference, re.M))
    if documented != commands:
        raise SystemExit(
            f"cli.md: missing {sorted(commands - documented)}, "
            f"unknown {sorted(documented - commands)}"
        )


def check_project_reference():
    registry, config, addition = examples(SOURCE / "project_configuration.md", "json")
    (program,) = examples(SOURCE / "platforms.md")
    with tempfile.TemporaryDirectory() as tmp:
        root = Path(tmp)
        src = root / "src"
        shutil.copytree("docs/examples/delivery/library/src", src)
        (root / "bosatsu_libs.json").write_text(registry, encoding="utf-8")
        library = src / "mylib_conf.json"
        library.write_text(config, encoding="utf-8")
        out = root / "api"
        subprocess.run([
            "./bosatsuj", "doc", "--repo_root", tmp, "--name", "mylib",
            "--exclude_private_packages", "--outdir", str(out),
        ], check=True)
        if list(out.rglob("*.md")) != [out / "MyLib" / "Delivery.md"]:
            raise SystemExit("Expected only the public MyLib/Delivery API")

        # Round-trip the documented pin without downloading a release in CI.
        deps = json.loads(addition)
        pin = deps["private_deps"]["core_alpha"]
        subprocess.run([
            "./bosatsuj", "deps", "add", "--repo_root", tmp, "--no-fetch",
            "--dep", "core_alpha", "--version", pin["version"],
            "--hash", pin["hashes"][0], "--uri", pin["uris"][0],
        ], check=True)
        if json.loads(library.read_text()) != {**json.loads(config), **deps}:
            raise SystemExit("Unexpected library configuration after deps add")

        # Run the programs against the checkout's core sources.
        (src / "Main.bosatsu").write_text(program, encoding="utf-8")
        guide = SOURCE / "debugging_with_eval.md"
        hello, checker = examples(guide)
        (src / "WebDemo.bosatsu").write_text("package WebDemo\n\n" + hello, encoding="utf-8")
        (src / "CheckJson.bosatsu").write_text(checker, encoding="utf-8")
        evaluate = [
            "./bosatsuj", "tool", "eval", "--color", "none",
            "--input_all_subdir", str(src), "--input_all_subdir", "test_workspace",
            "--cache_dir", str(root / "eval-cache"), "--main",
        ]
        output = subprocess.check_output([*evaluate, "App/Main", "--run"], text=True)
        if output.strip() != "Shipping costs 5":
            raise SystemExit(f"Unexpected platforms.md output: {output}")

        output = subprocess.check_output([*evaluate, "WebDemo", "--run"], input="", text=True)
        if output.strip() != "Hello, world!":
            raise SystemExit(f"Unexpected playground output: {output}")

        opaque = subprocess.check_output(
            [*evaluate, "App/CheckJson::check"], input="", text=True,
        )
        (shown,) = [s for s in examples(guide, "text") if s.startswith("Prog(...):")]
        if opaque.strip() != shown.strip():
            raise SystemExit(f"Unexpected Prog inspection: {opaque}")

        (shop,) = examples(SOURCE / "generating_json.md", "json")
        for data, expected in [
            (shop, (0, "Valid JSON", "")),
            ('{"replicas":}', (1, "", "Invalid JSON")),
        ]:
            run = subprocess.run(
                [*evaluate, "App/CheckJson", "--run"], input=data,
                text=True, capture_output=True,
            )
            if (run.returncode, run.stdout.strip(), run.stderr.strip()) != expected:
                raise SystemExit(f"Unexpected JSON checker result: {run}")


if __name__ == "__main__":
    check_site()
    check_guide_packages()
    check_config_outputs()
    check_compiler_errors()
    check_quickstart()
    check_browser_lesson()
    check_introductions()
    check_cli_reference()
    check_project_reference()
