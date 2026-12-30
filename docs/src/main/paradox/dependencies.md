# Use a dependency

This shop will import `MyLib/Delivery` from a versioned library and
render a receipt. Leave the [trial release server](library.html#serve-a-trial-release)
running. You'll also need [`b3sum`](https://github.com/BLAKE3-team/BLAKE3/tree/master/b3sum)
to compute the BLAKE3 digest of your own file.

## Create the consumer

Start in the directory **containing** `my-bosatsu-project`. Create a
sibling repository so the consumer can't accidentally use the library's
source files.

```sh
mkdir shop
cd shop
git init
cp ../my-bosatsu-project/bosatsu .
cp ../my-bosatsu-project/.bosatsu_version .
echo native > .bosatsu_platform
printf '%s\n' .bosatsu_platform .bosatsuc/ dist/ > .gitignore
./bosatsu --fetch
mkdir -p src/Shop
./bosatsu init --name shop --src_root src --version 0.1.0 \
  --repo_uri https://example.com/shop.git
```

As in the [quickstart](getting_started.html), choose the launcher
platform for your machine.

## Pin and fetch the library

Use the file you built to compute its hash. A different commit can
produce different bytes for the same version.

```sh
asset=mylib-v0.1.0.bosatsu_lib
digest=$(b3sum "../my-bosatsu-project/dist/check/$asset" | cut -d' ' -f1)
./bosatsu deps add --dep mylib --version 0.1.0 \
  --hash "blake3:$digest" --uri "http://127.0.0.1:8765/$asset"
./bosatsu deps list
```

`deps add` downloads the library, verifies it and records a private
dependency in `src/shop_conf.json`. To edit the configuration offline,
add `--no-fetch` and run `./bosatsu fetch` when the server is available.
Use HTTP for this exercise. The 0.0.71 dependency downloader rejects
a local `file://` URL.

To check that a clean machine could fetch the dependency, use a fresh
content-addressed store. If the hash check fails, compare the downloaded
asset with the publisher's checksum and verify the version and URL.

```sh
./bosatsu fetch --cas_dir "$(mktemp -d)"
```

## Generate the receipt

Save this as `src/Shop/Checkout.bosatsu`.

@@snip [Checkout.bosatsu](../../../examples/delivery/shop/src/Shop/Checkout.bosatsu) { type=bosatsu }

```sh
./bosatsu check
./bosatsu test
./bosatsu json write --main Shop/Checkout::receipt
```

The test passes and the JSON contains the fee from the other repository.

```json
{
  "shipping": 5
}
```

## Decide who needs the dependency

The shop uses `Shipping` in the implementation and exposes only an
integer field in `Quote`. A private dependency is sufficient. If the
shop becomes a library that returns a delivery option, three declarations
work together.

1. List `Shop/Checkout` in the shop's `exported_packages`.
2. Add `selected` to its package exports, put `exposes MyLib/Delivery`
   immediately after the export declaration and define `selected = Shipping`.
   The inferred type of `selected` is now part of the public API.
3. Repeat the same `deps add` command with `--public` so consumers can
   resolve that type. With a private dependency, `check` rejects the
   escaping package name.

For a worked example of the [`exposes` mismatch](compiler_errors.html#exposes-mismatch),
see how the compiler identifies the export that introduced the dependency.
Keep the original private version for the rest of this tutorial.

## The diamond dependency problem

Imagine a storefront that uses two libraries, `shop` for receipts and
`returns` for refunds. Both need `mylib`, but `returns` has upgraded
to a release where `fee` returns `Option[Int]`.

```text
storefront
  ├── shop    ── private ── mylib 0.1.0   fee: Delivery -> Int
  └── returns ── private ── mylib 1.0.0   fee: Delivery -> Option[Int]
```

This is the diamond dependency problem familiar to JVM programmers.
Choosing one version for the whole program would break one of the
two callers. In Bosatsu each library resolves `MyLib/Delivery` in
its own scope. Both versions can run in the same program. The
storefront can even use 1.0.0 directly while `shop` keeps 0.1.0.

The key is what crosses the library boundary. A receipt or refund
can carry an `Int` without exposing `Delivery`. If both libraries
exposed `Delivery`, the storefront would see two versions of
`MyLib/Delivery`. Bosatsu rejects that conflict.

## Try a published library

For an example that downloads directly from GitHub, add the core library
that ships with Bosatsu 0.0.71. Predef is implicit, but `Bosatsu/Json`
comes from `core_alpha`.

```sh
./bosatsu deps add --dep core_alpha --version 9.0.2 \
  --hash blake3:8fc1f5f98a3589ffc96f8d995d5e77bbb0a60c4aa1f31240ed462066839ff752 \
  --uri https://github.com/johnynek/bosatsu/releases/download/v0.0.71/core_alpha-v9.0.2.bosatsu_lib
```

The compiler checks for unused dependencies. Before running `check` again,
save this second test in `src/Shop/ReceiptTest.bosatsu`.

```bosatsu
package Shop/ReceiptTest

from Bosatsu/Json import string_to_Json

test = Assertion(string_to_Json('{"shipping": 5}') matches Some(_), "valid JSON")
```

Run `./bosatsu check` and `./bosatsu test`. Both packages should pass.
To return to the original example, remove the new test file and run
`./bosatsu deps remove --dep core_alpha`.

## Update or remove a dependency

A patch or minor upgrade in the same [checked release history](publishing.html#check-the-next-version)
preserves the API you compiled against. The shipping fee itself can
still change. Repeat `deps add` with the new version, hash and URL,
review the diff in `src/shop_conf.json`, then run `check` and `test`.
Use `./bosatsu deps list --json` to inspect the recorded dependencies.
Once the last import is gone, run `./bosatsu deps remove --dep mylib`.

Before sharing the shop, replace the loopback URL with the
[GitHub release URL](publishing.html#install-the-release) and commit
the updated configuration. Another checkout needs the launcher,
`./bosatsu --fetch` to install it and `./bosatsu fetch` for dependencies.
