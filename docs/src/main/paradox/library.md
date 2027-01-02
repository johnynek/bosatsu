# Build a library

A shop needs to calculate delivery fees. It should be able to call
`fee(Shipping)` without knowing where the price comes from. We'll keep
the rates in an internal package and publish only `MyLib/Delivery`.

Start with the [quickstart](getting_started.html) through the first passing
test. Work in `my-bosatsu-project` with Bosatsu 0.0.71. The examples here
use only Predef. You can compare your files with the
[example sources](https://github.com/johnynek/bosatsu/tree/main/docs/examples/delivery/library).

## Split the packages

Create `src/MyLib/Rates.bosatsu`.

@@snip [Rates.bosatsu](../../../examples/delivery/library/src/MyLib/Rates.bosatsu) { type=bosatsu }

Replace `src/MyLib/Delivery.bosatsu` with the following file. The price
now comes from an explicit import. The test stays next to the function.

@@snip [Delivery.bosatsu](../../../examples/delivery/library/src/MyLib/Delivery.bosatsu) { type=bosatsu }

`export shipping_fee` lets another package import that value.
`Delivery()` exports the type and its constructors, so clients can
write `Shipping` and `Pickup`. Exporting just `Delivery` would let
clients name the type while keeping the constructors private.

## Choose the public API

The quickstart's `init` registered the library `mylib` in `bosatsu_libs.json`
and created `src/mylib_conf.json`. In that
[library configuration](project_configuration.html#library-configuration), replace
`"exported_packages": []` with the public package list below. Keep
your own `repo_uri` if you supplied one.

```json
{
  "name": "mylib",
  "repo_uri": "https://example.com/my-bosatsu-project.git",
  "next_version": "0.1.0",
  "exported_packages": ["MyLib/Delivery"],
  "all_packages": [".*"]
}
```

The `all_packages` pattern includes both packages in the library.
Only `MyLib/Delivery` appears in `exported_packages`. A consumer can
import `fee` but cannot import `MyLib/Rates` directly.

Notice that `MyLib/Delivery` imports `shipping_fee` and omits
[`exposes`](language_packages.html#public-dependencies). Its clients
only need `Delivery` and the built-in `Int` to call `fee`. If a future
edit puts a type from `MyLib/Rates` in the public API, the compiler
will require `exposes MyLib/Rates`. The library check will also
require you to make that package public or change the API to keep
it private.

Run the following from the repository root.

```sh
echo 'dist/' >> .gitignore
./bosatsu check
./bosatsu eval --main MyLib/Delivery::quote
./bosatsu test
./bosatsu doc --exclude_private_packages --outdir dist/api
```

Expect a quote of 5 and one passing test. Open
`dist/api/MyLib/Delivery.md` to see what a client can use. There
should be no page for `MyLib/Rates`.

## Serve a trial release

Commit the sources first. By default the publisher records the current
Git commit. Run this in a clean checkout so the commit identifies the
code you actually built.

```sh
git add .gitignore .bosatsu_version bosatsu bosatsu_libs.json src
git commit -m "Define delivery fees"
./bosatsu publish --dry-run --outdir dist/check
```

A dry run performs the release checks and writes a usable
`dist/check/mylib-v0.1.0.bosatsu_lib`. It leaves the version history
and local library store untouched. If you already committed these files,
skip the commit step.

Serve just that output directory in a terminal on your machine.

```sh
python3 -m http.server 8765 --bind 127.0.0.1 --directory dist/check
```

Leave the server running. In another terminal, [use the library from
a separate project](dependencies.html) or [build the shop with Bazel](bazel.html).
Stop the server with Ctrl-C when you're done. For a URL other people
can use, [publish a GitHub release](publishing.html).
