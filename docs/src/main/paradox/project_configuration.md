# Project configuration

For the standalone CLI, commit the `bosatsu` launcher, the compiler
version, the library map and each library's configuration alongside the
source. See the [GitHub project layout](publishing.html#set-up-the-repository)
for a complete tree. [Bazel projects](bazel.html) declare their
dependencies separately in `MODULE.bazel` and `bosatsu_lock.json`.

## Launcher files

The `./bosatsu` script starts at the current directory and looks up
the Git root. It needs two files there.

- `.bosatsu_version` pins the **compiler** version, for example `0.0.71`
  without a leading `v`. Commit this file so CI uses the same version.
- `.bosatsu_platform` selects `native`, `java` or `node`. Keep this choice
  local and create the file in CI. See [Platforms and outputs](platforms.html)
  for the prerequisites and installation commands.

## Library map

`bosatsu_libs.json` maps each library name to a source directory
relative to the repository root. The [quickstart](getting_started.html#create-a-library)
runs `init --name mylib --src_root src` with the repository URL and
first release version. This creates the following map.

```json
{
  "mylib": "src"
}
```

For `./bosatsu check --name mylib`, the compiler looks up `mylib`,
finds `src` and reads `src/mylib_conf.json`. The general path is
`<source directory>/<library name>_conf.json`. Omit `--name` if there
is only one library. To register another, run `init` with a new name
and its own source directory. Use `./bosatsu list` to see the map.

## Library configuration

Here is `src/mylib_conf.json` after [choosing the public API](library.html#choose-the-public-api).

```json
{
  "name": "mylib",
  "repo_uri": "https://example.com/my-bosatsu-project.git",
  "next_version": "0.1.0",
  "exported_packages": ["MyLib/Delivery"],
  "all_packages": [".*"]
}
```

- `name` matches the key in `bosatsu_libs.json` and the prefix of
  the configuration filename.
- `repo_uri` identifies the source repository. Set it to your Git URL.
  The download location for a release comes from `publish --uri-base`.
- `next_version` is the **library** version that `publish` will build.
  `init --version` sets the first one. You can release `mylib` 0.1.0
  with compiler 0.0.71 and depend on `core_alpha` 9.0.2.

### Which packages can clients import?

- `all_packages` lists the packages allowed in the library. The default
  `[".*"]` accepts every package name. Narrowing it to `["MyLib/.*"]`
  would reject a package named `App/Main` in the library's sources.
- `exported_packages` lists packages available to other libraries.
  `init` starts with `[]`, so every package is initially private.

Both lists accept exact package names or regular expressions matching
the whole name. Use `MyLib/.*` for packages below `MyLib/`. These
patterns match the names in `package` declarations.

In the example, `MyLib/Delivery` can import `shipping_fee` from
`MyLib/Rates` because `Rates` exports it. A different library can
import `quote` from `MyLib/Delivery` but cannot import `MyLib/Rates`.
A client needs both a public package and a name in that package's
[`export` list](language_packages.html).

### Dependencies

`private_deps` and `public_deps` are optional maps keyed by library
name. Both start empty. Use `deps add` and `deps remove` to edit them.

- Use `private_deps` when only your implementation needs the dependency.
  This is the default for `deps add`.
- Use `public_deps` when an exported signature mentions the dependency's
  types. See [how to expose a dependency](dependencies.html#decide-who-needs-the-dependency)
  for the matching package declarations.

For example, [adding `core_alpha`](dependencies.html#try-a-published-library)
for the [command-line program](platforms.html#run-the-same-program-two-ways)
adds this field to the library configuration.

```json
{
  "private_deps": {
    "core_alpha": {
      "version": "9.0.2",
      "hashes": [
        "blake3:8fc1f5f98a3589ffc96f8d995d5e77bbb0a60c4aa1f31240ed462066839ff752"
      ],
      "uris": [
        "https://github.com/johnynek/bosatsu/releases/download/v0.0.71/core_alpha-v9.0.2.bosatsu_lib"
      ]
    }
  }
}
```

The version, hashes and download locations describe a specific
`.bosatsu_lib` file. Use the digest supplied by its publisher.
Commit the updated configuration so a fresh clone can run `./bosatsu fetch`.

### Entry point and documentation

- `default_main` optionally names a package, for example `"App/Main"`.
  `build --main_pack` overrides it. `eval` still requires `--main`.
- `main_types` and `test_types` optionally list the input types of your
  runners in priority order. Each is an array of fully qualified type
  strings, for example `["exists e, a. MyLib/Work::Work[e, a]"]`. The
  [bundle options](cli.html#write-a-matchless-bundle) override each list
  independently. An empty test list disables discovery. An empty main list
  leaves bundle mains unrestricted.
  Native `build` and `test` require a compatible built-in runner for each
  selected entry. Use a bundle to supply your own runner.
- `doc_base_url` optionally gives the published API documentation root,
  for example `"https://example.com/api/"`. This lets consumers generate
  links to your package pages. They can use `doc --remote_doc_links_html`
  to link to rendered HTML pages.

### Release history

Omit `previous` for the first release. On a successful `publish`, the
CLI records the released library's `version`, `hashes` and `uris` in
`previous` and advances `next_version` by one patch. Commit this change.
The next release uses `previous` to [check API compatibility](publishing.html#check-the-next-version).

Use `./bosatsu publish --dry-run --outdir dist/check` to validate the
version and write trial artifacts while keeping the configuration intact.

## Local files and overrides

Ignore `.bosatsuc/` in Git. Its subdirectories have different purposes.

| Path under `.bosatsuc/` | Contents and overrides |
| --- | --- |
| `cli/<version>/` | The launcher downloads the compiler here. `--artifact PATH` copies a local compiler into this slot. |
| `cas/` | Downloaded libraries indexed by content hash. Select a store with `--cas_dir PATH`. |
| `infer-cache/` | Compiled packages. Choose `--cache_dir PATH` or disable caching with `--no_cache`. |
| `<compiler commit>/` | C runtime and toolchain settings. Use `--cc_conf PATH` to select a different `cc_conf.json`. |

For example, `./bosatsu check --no_cache` recompiles packages while
reusing downloaded libraries. To test downloads with an empty store,
use `./bosatsu fetch --cas_dir "$(mktemp -d)"`.

`--repo_root PATH` changes where project commands look for the library
map. The launcher still reads its two files from the Git root before
it passes arguments to the compiler.
