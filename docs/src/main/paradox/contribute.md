# Contribute

@@@ index
* [Design philosophy](design.md)
* [Bosatsu and AI](bosatsu_and_ai.md)
* [Inspecting compiled output](debugging_with_show.md)
* [Externals in Predef and core_alpha](externals.md)
* [Design docs](design-docs/index.md)
@@@

[Open an issue](https://github.com/johnynek/bosatsu/issues) to ask about
a use case, suggest a change or report a bug. For a compiler problem,
include the smallest package that reproduces it, the compiler version,
the command you ran and what you expected.

We welcome [AI-assisted contributions](bosatsu_and_ai.html#contributing-with-ai).
Keep each pull request focused enough for a person to review and
be ready to explain the code you submit.

## Work from a checkout

With JDK 17 and sbt installed, run these commands from the root of a
[Bosatsu checkout](https://github.com/johnynek/bosatsu).

```sh
sbt cli/assembly
./bosatsuj --help
```

`./bosatsuj` runs the compiler you just built. Use it for examples that
refer to this repository's `test_workspace`. A project's `./bosatsu`
launcher uses the release selected by that project.

Read the [design philosophy](design.html) and
[Scala coding guidelines](https://github.com/johnynek/bosatsu/blob/main/coding_style.md).
The [design docs](design-docs/index.html) explain individual compiler
decisions. Use [`show`](debugging_with_show.html) to inspect their effect
on compiled code. Run `scripts/test_basic.sh` for the JVM CLI and core tests.
See [Codecov](https://app.codecov.io/gh/johnynek/bosatsu) for coverage reports.

## Improve these docs

Edit the Markdown in [docs/src/main/paradox](https://github.com/johnynek/bosatsu/tree/main/docs/src/main/paradox).
To add a page, link it from the parent section's `@@@ index` block.
Label each fenced block with its language so the site can highlight it.
Use `bosatsu` for source, `sh` for shell commands and `text` for output.
The build generates the Core API from the library sources. Python 3
indexes the rendered articles for search. The checks use Node.js to
test the same search code that runs in the browser.

```sh
sbt docs/paradox
python3 scripts/check_docs.py
```

Open `docs/target/paradox/site/main/index.html` to preview the result.
Press `/` to search for a section heading or a name such as
`Bosatsu/Prog::await`. The index loads locally when you open search.
Use the arrow keys to move between results, Enter to follow a link
and Escape to return to the page.

## Releases and automation

Follow the [release instructions](https://github.com/johnynek/bosatsu/blob/main/release.md)
for versioning and tagging.

[MergeXO policy](https://github.com/johnynek/bosatsu/blob/main/.mergexo.toml)
selects [the container setup script](https://github.com/johnynek/bosatsu/blob/main/scripts/container_setup.sh).
MergeXO captures the standalone script before checkout and runs it as root
inside a disposable worker container. **Do not run it on your workstation.**
It installs Temurin 17 and the sbt launcher from pinned, checksum-verified
archives. The project selects sbt's version in `project/build.properties`.
The test command remains `scripts/test_basic.sh`.

The service controls the worker backend, credentials and permissions.
Enabling containers requires a service configuration change and restart.
Later policy or setup changes apply to newly captured work. A host-native
service rejects overlays containing setup scripts and retains its startup
baseline.
