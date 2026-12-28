# Build with Bazel

Use Bazel to import the delivery library, generate the shop's receipt,
run a native test and build a program. You can start from the
[local release](library.html#serve-a-trial-release) with the server
running or use a [published release](publishing.html).

**Version boundary.** The 0.0.71 launcher can produce this library.
The Bazel consumer needs a newer compiler for dependency locking,
native tests and binaries. The example builds the compiler, core library
and C runtime inputs from [one pinned Bosatsu revision](https://github.com/johnynek/bosatsu/commit/d51c5a051a27414b80002c9a435d1b54ea3d1228).
Allow time and network access for the first build.

## Set up the workspace

Install Git, Bash, Python 3.10 or later, a JDK (17 or 21), sbt, a C
toolchain and [Bazelisk](https://github.com/bazelbuild/bazelisk) as
`bazel`. Use Linux x86-64 or macOS on Apple silicon. The example pins
Bazel 9.2.0 in `.bazelversion`.

Copy the [shop example](https://github.com/johnynek/bosatsu/tree/main/docs/examples/delivery/shop)
to a new directory. With a Bosatsu source checkout, run these commands
from its root.

```sh
cp -R docs/examples/delivery/shop ../bazel-shop
cd ../bazel-shop
git init
bash prepare.sh
```

The files you maintain are organized like this.

```text
bazel-shop/
  .bazelversion
  .bazelignore
  .gitignore
  .github/workflows/ci.yml
  MODULE.bazel
  BUILD.bazel
  prepare.sh
  src/Shop/Checkout.bosatsu
  app/Main.bosatsu
```

[`prepare.sh`](https://github.com/johnynek/bosatsu/blob/main/docs/examples/delivery/shop/prepare.sh)
checks out the pinned source in `.bosatsu-src/`. It builds the compiler
JAR, publishes core from a temporary copy and archives the matching runtime.
It writes a manifest and its SHA-256 pin, then generates
`toolchain.MODULE.bazel` to register `@bosatsu_toolchains//:compiler`.
These local files are ignored. Rebuild them on each fresh checkout.

## Import and lock the library

Open `MODULE.bazel`. The override points at the rules from the same
checkout as the compiler. The rest of the file declares the library
you want to use.

@@snip [MODULE.bazel](../../../examples/delivery/shop/MODULE.bazel) { type=starlark }

Keep the loopback URL for the local exercise. For GitHub, replace it
with the full HTTPS URL of the release asset. You can also supply the
publisher's `sha256` or `blake3` on `imports.dep`. Use the 64 lowercase
hex digits alone, omitting the standalone CLI's `blake3:` prefix.
Without a digest, the first pin trusts the bytes at that URL.

```sh
bazel run @bosatsu_deps//:pin
bazel run @bosatsu_deps//:pin -- --check
```

The first command runs `tool lock` to resolve the requested libraries
and their public and private dependencies. It creates `bosatsu_lock.json`.
Review the version, URLs and hashes under `libraries.mylib_0`.
The second command checks freshness without rewriting the file.

The suffix in `@bosatsu_deps//:mylib_0` is the **major** version of
`0.1.0`. Add a separate `imports.dep` for each library you import
directly, even if it already appears as a transitive dependency.
The toolchain supplies core. It needs no `imports.dep` entry.

The lock selects one release per library name and major version.
It can substitute a newer release within a major version only if
the recorded history leads back to the exact older release. Two
majors can coexist [behind private dependencies](dependencies.html#the-diamond-dependency-problem)
as long as no library sees both.

## Connect source files and targets

`src/Shop/Checkout.bosatsu` is the [same package](dependencies.html#generate-the-receipt)
used by the standalone CLI. Bazel gets its dependency from `MODULE.bazel`
and the lock, independently of the standalone `src/shop_conf.json`.

The second package, `app/Main.bosatsu`, prints the price.

@@snip [Main.bosatsu](../../../examples/delivery/shop/app/Main.bosatsu) { type=bosatsu }

The root `BUILD.bazel` describes both groups and the outputs you can
request.

@@snip [BUILD.bazel](../../../examples/delivery/shop/BUILD.bazel) { type=starlark }

- `bosatsu_packages` builds a group of sources. List direct imports from
  other groups in `deps`. The checkout gets `MyLib/Delivery` from the
  locked library. The app imports the checkout and two core packages.
- If a public signature exposes a type from another group, use
  `exposes` in Bosatsu and list that provider in the group's `exports`.
  A direct import also belongs in `deps`. Predef is implicit.
- `bosatsu_test` runs tests in its own group. Give a dependency group
  its own test target to run its tests. The binary selects the
  package whose final value is a `Main`.

The app compiles against the checkout's [public interface](build_tools.html#separate-compilation).
It needs no `mylib` entry in its own `deps` because the checkout
keeps `MyLib/Delivery` private.

## Build, test and run

```sh
bazel build //:receipt
cat bazel-bin/receipt.json
bazel test //:checkout_test --test_output=errors
bazel run //:shop
```

Expect a JSON object with `"shipping": 5`, one passing test target
and a program that prints `Shipping costs 5`. If a user-wide Bazel
configuration sends local tools to an incompatible remote executor,
try `bazel --ignore_all_rc_files run //:shop` to isolate the build.

## Run Bazel on GitHub

Before pushing, replace the loopback URL with the
[GitHub asset URL](publishing.html#upload-the-exact-files), run the pin
again and repeat the build. A hosted runner cannot reach your local server.

If the trial and published files came from different commits, the same
version can have different bytes. The pin will reject that replacement.
For this single-dependency exercise, verify the GitHub checksum, put it
in `imports.dep`, move the trial lock aside and pin again. In a shared
project, publish a new version for changed code. Recreating a lock would
also trust new bytes for every other unpinned dependency.

Commit the files above and **both** locks. `MODULE.bazel.lock` records
Bazel's module resolution. `bosatsu_lock.json` pins Bosatsu libraries
and the toolchain's core. The standalone CLI configuration is unnecessary
for this workspace.

Use the [same GitHub setup](publishing.html#run-ci-on-pull-requests) with
a new repository named `bazel-shop`. Stage the workspace from its root.

```sh
git add .bazelversion .bazelignore .gitignore .github/workflows/ci.yml
git add MODULE.bazel MODULE.bazel.lock bosatsu_lock.json BUILD.bazel prepare.sh src app
git commit -m "Build and test the shop with Bazel"
```

The included `.github/workflows/ci.yml` builds the same toolchain on a
fresh runner and checks the committed Bosatsu lock before testing.

@@snip [ci.yml](../../../examples/delivery/shop/.github/workflows/ci.yml) { type=yaml }

## Update a dependency

Edit the version, URLs and any digest in `imports.dep`, run the pin and
review the lock diff. A stale lock fails `--check`. If a transitive edge
requires a newer version of a direct dependency, update the request
explicitly. If core changed, confirm the toolchain revision and pin again.
Investigate a hash mismatch before trusting replacement bytes.

## Import one release explicitly

If you already maintain every dependency edge in `MODULE.bazel`, you can
skip the Bosatsu lock. For this library, keep the `imports = use_extension(...)`
line and replace everything below it with the following. Substitute the
64 lowercase hex digits from `shasum -a 256 mylib-v0.1.0.bosatsu_lib`
in the directory containing the asset.

```starlark
imports.library(
    name = "mylib",
    version = "0.1.0",
    uris = ["http://127.0.0.1:8765/mylib-v0.1.0.bosatsu_lib"],
    sha256 = "<SHA-256 of your library file>",
)
use_repo(imports, "mylib")
```

Change the checkout group's dependency to `@mylib//:lib` and build
`//:receipt` again. With this configuration, omit the pin step in CI
and use the published URL for a hosted runner. If the library itself
has dependencies, declare them too and list the public edges in
`exports` and the private edges in `deps`.

See the [published library rules](https://github.com/johnynek/bosatsu/blob/main/rules_bosatsu/README.md#using-published-libraries)
for vendored files with `bosatsu_import`.
[Gazelle](https://github.com/johnynek/bosatsu/tree/main/rules_bosatsu_gazelle)
can maintain BUILD files for local groups.
