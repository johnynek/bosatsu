# Pinned library inspection fixtures

These serialized typed libraries exercise a declared `Parser` graph. The graph
contains a public child and a private child that both depend on `common`, an
older unused-transitive-public `legacy` child, and two wrappers that select
incompatible private releases of `shared`. The `scoped-context.json` fixture
adds the caller-relative compile cases: `equal_left` and two `equal_right`
releases expose byte-identical `equal_api` interfaces from different
releases; `named_left` and `named_right` expose different package names from
two `named_api` releases. `private-core-context.json` carries a
`private_core_conflict` edge to an incompatible `bosatsu` core release.

`parser-root.json` pins the root artifact. `parser-context.json` declares every
dependency artifact by name, version, path, BLAKE3 and SHA-256. The scoped
contexts declare the serialized graphs used by the candidate worker. Library
descriptors retain BLAKE3-only dependency pins, as older released descriptors
do. All generated artifacts are checked in so scoped compilation and graph
validation can run offline.

Representative source snippets used by the builder:

```bosatsu
package Public/Child
from Common/Util import common_value, Box
export public_value, make_box
exposes Common/Util
public_value = common_value
make_box = Box
```

`Public/Child`'s exported `make_box` type refers to the `Common/Util::Box`
provider. This exercises typed exposure ownership through a public edge; the
serialized interface deliberately omits the newer exposure index to exercise
legacy typed-export recovery. The separate `Private/Child` use of `Common/Util`
remains an implementation detail.

```bosatsu
package Private/Child
from Common/Util import common_value
export private_value
private_value = common_value
```

```bosatsu
package Shared/Api
export pick
def pick(value: Int) -> Int: value
```

The second `Shared/Api` release instead accepts `Bool`. `Left` and `Right`
compile against their respective release; `Parser` imports both wrappers,
along with the public and private child packages. `Parser` also contains an
unexported `private_helper` value used to check that implementation edits change
artifact metadata without changing its exported signature bytes.

The `mixed_*.bosatsu.fixture` files contain loose Bosatsu source for
`scripts/test_emit_c.py` to compile against the pinned `shared` releases. The
`.fixture` suffix keeps these scoped inputs out of the ordinary all-source
`bosatsuj test` scan, which has no dependency manifest for them. One compiled
group contains members bound to both incompatible `Shared/Api` interfaces, a
`Bosatsu/Prog` root, and private `Test` and `ProgTest` packages. The harness
emits and links the program and test suite separately, then checks that the
program observes both pinned implementations. These sources do not add another
serialized library or graph format; their imported artifacts and signature
projections are declared in the temporary runtime manifest built by the
harness.

The `native_api-v1.0.0` and `native_api-v2.0.0` fixtures declare the same
`Native/Api::native_value(Int) -> Int` external under two releases. The
`mixed_native_*.bosatsu.fixture` callers bind each member to one release; both the
program and private `ProgTest` exercise those bindings. Their native providers
cover one implementation shared by both releases, distinct implementations
with separate C names, and rejection when distinct implementations are
assigned the same C name. `native-provider-pins.json` pins the exact provider C
bytes; the harness verifies each pin before creating the runtime manifest and
uses the generated `native_api.h` to compile each provider.

`mixed-scope-context.json` pins a nested private graph: `parent` directly
selects `shared` 1.0.0 and `helper`, while `helper` privately selects
`shared` 2.0.0. Both implementations import `Shared/Api`, so the graph checks
that each library keeps the provider selected by its own authenticated direct
edges. `embedded-v1.0.0.bosatsu_lib` includes an embedded Predef implementation
and checks that mixed composition still uses the compiler's single Predef.
The fixture builder also writes `helper-v1.0.0.bosatsu_lib`,
`parent-v1.0.0.bosatsu_lib`, and the mixed context pin file.

Regenerate the serialized artifacts and both pin files from the typed fixture
builder with:

```sh
sbt "coreJVM/Test/runMain dev.bosatsu.library.LibraryInspectionFixtures --write"
```

If a provider C fixture changes, recompute its pin with
`sha256sum test_workspace/inspect_library/mixed_native_*.c` and update the
corresponding `sha256` value in `native-provider-pins.json`. Do not derive the
expected pin from the file while running the test: the harness compares the
checked-in pin with the file bytes before using it.

The candidate-jar worker acceptance suite also checks the real released
`core_alpha` 7.0.1 artifact. This release exercises the old library format
and predates the incompatible `Int64` shift declarations. Prepare a local
offline input directory before running those checks.

```sh
python3 scripts/prepare_inspect_library_fixtures.py --out-dir build/inspection-fixtures
python3 scripts/test_bazel_worker.py \
  --jar <candidate-assembly-jar> \
  --inspection-fixtures build/inspection-fixtures
```

The same candidate suite compiles two members with disjoint private `shared`
releases in one batch, validates the Parser diamond, rejects visible releases
with equal signatures and with different exported package names, and rejects
the private-path core mismatch. It compares direct, `@params`, warm-worker,
cold-worker and restarted-worker results. A warm success followed by a scope
map edit at the same path must reject the conflicting provider, preserve the
published bundle, and recover after the original binding is restored. Reversed
source, interface and label order must preserve output bytes and diagnostics.
The equal-signature conflict must name both routes, through `equal_left` and
through `equal_right`. The suite reuses `left` and the two `named_api`
releases for three more checks. First it compiles a consumer against a
local signature that the candidate jar produced, together with pinned `left`,
under strict unused checking. Then it validates graphs with missing bindings.
Last it validates a source wrapper whose public exposure of `named_api` 1.0.0
conflicts with the consumer's direct `named_api` 2.0.0.

Preparation downloads
`https://github.com/johnynek/bosatsu/releases/download/v0.0.64/core_alpha-v7.0.1.bosatsu_lib`
and verifies its size (799196 bytes) and SHA-256
`57b9336aede5f6f53ae2e4dc8199b311c98575bd365d93b4250b19c74e42cfb2` before
staging it. The worker command tests use only the prepared local files. The
legacy BLAKE3 pin is
`a6b1ec711d8411013f6859556acf28e8f41072f7a1f162c74b9f0f4c3d6cccfe`.
