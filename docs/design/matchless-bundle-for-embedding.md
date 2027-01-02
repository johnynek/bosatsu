# A Matchless bundle for embedding Bosatsu

**Status** The [bundle commands](../src/main/paradox/cli.md#write-a-matchless-bundle),
[Bazel rule](../../rules_bosatsu/README.md#building-a-matchless-bundle),
[interpreter](../src/main/paradox/cli.md#run-a-matchless-bundle) and [conformance bundles](matchless-semantics.md#conformance)
implement the first four steps. For the current reader contract, see
[Matchless execution semantics](matchless-semantics.md) and the
[EDN grammar](matchless-edn.md#syntax). The host libraries and typed
views below are proposals.

Emit the tests and chosen values of a whole build as one EDN file of
Matchless, in the package form `show --ir matchless` already prints. A host
library reads the file, supplies the externals and evaluates. The host
decides which effects exist. An application can define its own `Work[e, a]`,
implement its externals, and never link `Prog`.

The first readers are a JVM library, a Rust crate and a Python package over
the crate. The same file should be enough for a tool outside this repository
to write a new backend.

[Example](#a-host-that-runs-work) · [What exists](#what-the-compiler-has-today) ·
[The bundle](#the-bundle) · [Tests and mains](#tests-and-mains) ·
[Types](#types-are-optional) · [Bazel](#a-bazel-rule) ·
[Host libraries](#host-libraries) · [Versions](#one-repository-one-version) ·
[Outside backend](#exercise-a-javascript-or-lua-backend-outside-the-compiler) ·
[Order of work](#order-of-work) · [Open questions](#open-questions)

## A host that runs `Work`

A library declares an effect type and leaves its implementation to the host.

```bosatsu
package MyLib/Work

export (Work, pure, fail, flat_map, fetch)

external type Work[e: +*, a: +*]

external def pure[e, a](a: a) -> Work[e, a]
external def fail[e, a](e: e) -> Work[e, a]
external def flat_map[e, a, b](work: Work[e, a], fn: a -> Work[e, b]) -> Work[e, b]
external def fetch(url: String) -> Work[String, String]
```

An application builds a value of that type and tests its pure parts.

```bosatsu
package App/Jobs

from MyLib/Work import Work, pure, flat_map, fetch

export (Report(), nightly)
exposes MyLib/Work

struct Report(url: String, size: Int)

def report(url: String) -> Work[String, Report]:
  fetch(url).flat_map(body -> pure(Report(url, body.length_String())))

nightly: Work[String, List[Report]] = (
  report("https://example.com/a").flat_map(a ->
    report("https://example.com/b").flat_map(b ->
      pure([a, b])))
)

test = Assertion(Report("u", 1) matches Report(_, 1), "report keeps its size")
```

Both packages compile today. Put `MyLib/Work` in a library `my_lib`, and
`App/Jobs` in a library `my_app` that depends on it. In `my_app`,
`show --ir matchless` prints this form. The `nightly` definition is left out
here.

```clojure
(package :name "App/Jobs"
  :imports
    [(import "Bosatsu/Predef"
       {:values [length_String]
        :ctors [Assertion EmptyList False NonEmptyList True]})
     (import "MyLib/Work" {:values [fetch flat_map pure]})]
  :exported-values [Report nightly]
  :defs
    [(def report
       (with-origins [["my_app" "1.0.0"]]
         (fn [url]
           (MyLib.Work/flat_map
             (MyLib.Work/fetch url)
             (fn [body] {:captures [url]}
               (MyLib.Work/pure
                 [slot-0 (Bosatsu.Predef/length_String body)]))))))
     (def test (enum 0 [2 2] true "report keeps its size"))])
```

Each global carries the library it was written in. `MyLib.Work/flat_map` was
written in `my_app` and is defined in `my_lib`.

The bundle groups those forms by library. It records where each library
finds packages defined elsewhere and which values are entry points.
The example uses the `--main-type` option. With just
`--main App/Jobs::nightly`, the main form ends at `nightly`.
`...` marks text left out.

```clojure
(bundle
  :format 1
  :compiler "0.0.72"
  :typed-passes [loop-recur-lowering normalize discard-unused]
  :matchless-passes [hoist-invariant-loop-lets reuse-constructors global-inlining]
  :tests [(test ["my_app" "1.0.0"] "App/Jobs" test "Bosatsu/Predef::Test")]
  :mains
    [(main ["my_app" "1.0.0"] "App/Jobs" nightly
       (exists [e a] ("MyLib/Work::Work" e a)))]
  :origins
    [(origin ["my_lib" "1.0.0"]
       :packages
         [(package :name "MyLib/Work"
            :imports [(import "Bosatsu/Predef" {})]
            :exported-values [pure fail flat_map fetch]
            :externals [[pure 1] [flat_map 2] [fetch 1]])])
     (origin ["my_app" "1.0.0"]
       :deps {"MyLib/Work" ["my_lib" "1.0.0"]}
       :packages
         [(package :name "Bosatsu/Predef" ...
            :defs [(def length_String ...)])
          (package :name "App/Jobs" ...)])])
```

A Rust host supplies `Work` and runs the result with its own loop.

```rust
enum Work { Pure(Value), Fail(Value), Bind(Value, Value), Fetch(String) }

let ext = core::externals().or(
    Layer::new("MyLib/Work")
        .def1("pure", |a| Value::external(Work::Pure(a)))
        .def1("fail", |e| Value::external(Work::Fail(e)))
        .def2("flat_map", |w, f| Value::external(Work::Bind(w, f)))
        .def1("fetch", |url| Value::external(Work::Fetch(url.to_string()))));

let program = Bundle::parse(&text)?.link(&ext)?;   // Err names missing externals
assert!(program.run_tests().all_passed());
let work = program.eval("App/Jobs", "nightly")?;
let reports = run(&work)?;   // downcast::<Work>() and f.call(&[x]) for Bind
```

## What the compiler has today

- **The syntax.** [MatchlessEdn](../../core/src/main/scala/dev/bosatsu/matchless/MatchlessEdn.scala)
  round-trips every `Expr` and `BoolExpr`, with ScalaCheck laws. The bundle
  reuses it for every body and adds no second spelling.
- **`show --ir matchless`.** It prints one `(package …)` form for each
  selected package, as EDN or `--json`. The form holds the imports, the
  exported values, external names and arities, and a `(def name body)` list. In a
  library build every body with a global carries a `with-origins` table of
  the libraries its globals were written in. The bundle reuses this form
  unchanged. `show` alone is not the bundle. It prints the packages asked
  for, not the whole build. It names no entry point. It does not say where
  a library finds a package that a dependency defines.
- **The whole-build view.** A [CompilationNamespace](../../core/src/main/scala/dev/bosatsu/codegen/CompilationNamespace.scala)
  gives a [Transpiler](../../core/src/main/scala/dev/bosatsu/codegen/Transpiler.scala)
  the compiled definitions, `treeShake(roots)`, `testEntries`, `mainValues`,
  the externals with their types, `topoSort` and `depFor`. The C and Python
  generators receive this and nothing else from the compiler.
- **An evaluator that reads no types.** [ToValue](../../core/src/main/scala/dev/bosatsu/matchless/ToValue.scala)
  evaluates Matchless and matches no global by name. `FfiCall.value` supplies an
  external implementation without requiring its Bosatsu type.
- **Layered externals.** [Predef](../../core/src/main/scala/dev/bosatsu/Predef.scala)
  builds `pureExternals`, then `evalExternals` on top with `Prog` and IO.
- **Host-supplied externals.** `tool transpile … python` takes `--externals`
  to map Bosatsu externals to Python functions, and `--evaluators` to name
  the function that runs values of a type. `test_workspace/Prog.bosatsu_eval`
  maps `Bosatsu/Prog::Main` to `ProgExt.run`. A host that runs `Work` is the
  same idea.
- **User externals compile.** The `MyLib/Work` package above type-checks and
  lowers. `tool test` passes the pure test in `App/Jobs`. `tool eval` of
  `nightly` fails with "no evaluator external for MyLib/Work::flat_map".

## The bundle

### One file for the whole build

A bundle holds every library the program needs. That is the root library,
each library it depends on directly or through another, `core_alpha` when the
program uses it, and the Predef each library embeds. A host reads one file.
It needs no library files, no package cache and no resolver at run time.

An **origin** is one scope of the build, the value a `with-origins` table
already names. In a library build it is one library at one version. Inside
an origin the bundle holds the `(package …)` forms that
`show --ir matchless` prints for that library, and nothing else of its own.
Each origin also records where it finds the packages it uses from other
origins. A Bazel build has two more kinds of scope, described under
[the Bazel rule](#a-bazel-rule).

`./bosatsu tool` works on files and has one flat set of packages. Its bundle
has one origin, written `(origin nil …)`, and its bodies have no tables,
as in `tool show`.

### Contents

| Key | Content |
| --- | --- |
| `:format` | An integer. A reader rejects a number it does not know. |
| `:compiler` | The compiler version, for error messages. |
| `:typed-passes`, `:matchless-passes` | The passes that ran, as `show` prints them. |
| `:tests` | `(test origin package name entry)`. The entry is the type that selected the value. See [tests and mains](#tests-and-mains). |
| `:mains` | `(main origin package name entry)`. The entry is absent for unrestricted values without a standard runner. |
| `:origins` | `(origin key …)` forms, dependencies first. |

Each origin has three parts.

| Part | Content |
| --- | --- |
| The key | The value that names the origin in a `with-origins` table. A library is `["name" "version"]`. |
| `:deps` | A map from a package name to the key of the origin that defines it. It lists the packages this origin uses and does not define. Omitted when empty. |
| `:packages` | `(package …)` forms as `show --ir matchless` prints them, in dependency order. |

Origins are a vector and not a map, because the order carries meaning.
`--json` writes the same value through the projection `show --json` uses.

### Rules

1. **A package form is the form `show` prints.** One encoder writes both.
   The bundle changes no body and adds no key inside a package. If a reader
   needs more in a package, `show` gains it too. The arity of an external is
   the one case so far.
2. **A global keeps the origin it was written in.** `Global(from, pack, name)`
   records where the reference was written. The body's table gives `from`,
   exactly as in `show`. A reader finds the definition in the origin that
   `:deps` of `from` gives for `pack`, and in `from` itself when the map has
   no entry. This is `depFor` written down. A library uses its own package
   when it has one, and otherwise the first direct dependency that exports
   it. After inlining, one body can hold globals written in several
   libraries. Each resolves through the map of its own origin.
3. **Everything comes in dependency order.** Origins, the packages in an
   origin and the definitions in a package. A body refers only to externals,
   to earlier definitions and to its own name. The compiler already rejects
   a use before the definition inside a package, and packages and libraries
   have a topological order. A reader can evaluate or emit front to back.
4. **Only reachable code is present.** The emitter tree-shakes from the
   tests and mains. `:defs` and `:externals` then hold what the program
   needs, so the `:externals` of all packages together list what a host must
   supply. The other keys of a package are printed as `show` prints them.
5. **Readers skip keys they do not know.** This lets `:types` and later
   sections arrive without a new format number.
6. **A host looks an external up by package and name.** Two versions of one
   package share an implementation unless the host chooses to look at the
   origin key.

In a library build each library embeds the Predef its compiler built, so a
Predef definition appears once in every origin that reaches it.

### Tests and mains

Which values a build may run depends on the host. The standard runtimes run
`Test`, `ProgTest` and `Main`. A library with its own effect type wants its
own test type, and may want no `Prog` at all. Both bundle commands support these options.

| Option | Meaning | Default |
| --- | --- | --- |
| `--test-type Type`, repeatable | The types that mark a test | `Bosatsu/Predef::Test` and `Bosatsu/Prog::ProgTest` |
| `--no-tests` | No test types, so the bundle has no tests | |
| `--main-type Type`, repeatable | The types a main may have | Any type |
| `--main Package` or `--main Package::name`, repeatable | The mains | `default_main` of the library |

- **An entry is a type.** It is written fully resolved, in the syntax the
  Python `--evaluators` file already reads. It may quantify.
  `exists e, a. MyLib/Work::Work[e, a]` accepts every `Work`, and
  `MyLib/Work::Work[Bosatsu/Predef::String, Bosatsu/Predef::Unit]` accepts
  one.
- **A value qualifies when its type is a subtype of an entry.** The check is
  the type checker's `<:<`, run in the type environment of the value's
  package. The first entry that fits, in list order, selects the value.
  For example, the Python evaluator for `exists e, a. MyLib/Work::Work[e, a]`
  can run `nightly` with its concrete error and result types.
- **An entry is read in the scope of the value it is tested against.** A
  type name is a package and a name, and one build can hold two versions of
  the package. Tests and mains come from the root library, so an entry
  means what the root library sees: its own package of that name, or else
  the one its direct dependency exports. That is the same lookup as for a
  global, and the type names inside the value's own type were resolved the
  same way. An entry that names a type the scope cannot see is an error,
  so a misspelled entry does not select nothing in silence. The two default
  entries are exempt, since a build need not depend on `Bosatsu/Prog`.
- **A list replaces the default.** A library that runs `Work` passes
  `Bosatsu/Predef::Test` and its own test type. `ProgTest` is then not a
  test. A value of a standard test type that the list leaves out is an
  error. A test that silently never runs is worse.
- **Discovery keeps its rule.** Tests come from the root library, and a
  package has at most one. Today that is the last `ProgTest` if there is one
  and the last `Test` otherwise, and a `Test` after the chosen `ProgTest` is
  an error. Every entry other than `Test` takes the place of `ProgTest` in
  that rule.
- **Mains.** With no `--main-type`, any value can be a main and each one is
  named. A value that fits `Bosatsu/Prog::Main` records that runner. Other
  values omit the entry. `--main Package` takes the package's last value, as `eval` does.
  With `--main-type`, the last value that fits an entry in each package of
  the root library is a main. Discovery skips the compiler's embedded
  Predef. That is the rule `tool transpile … python`
  applies through `--evaluators`. A named main that fits no entry is an
  error.
- **The bundle records the entry that selected each test and main.** It is
  written as typed `show` writes a type, so `Test` is
  `"Bosatsu/Predef::Test"` and the entry above is
  `(exists [e a] ("MyLib/Work::Work" e a))`. Its type names resolve through
  the `:deps` of the entry's origin, as globals do. A host keeps one test
  runner for each entry and finds it by EDN equality. `Test` is built in.
  `ProgTest` comes with the `Prog` layer. The application registers the
  rest. A missing external fails linking. A missing runner fails a
  request to run the corresponding test. A main needs no runner. The host evaluates it and runs
  the value itself, and the entry tells it which of its own loops applies.
- **Where the lists live.** As options on the command that writes the bundle,
  and as `test_types` and `main_types` in the library configuration beside
  `default_main`, so `test`, `build` and the bundle agree. An option
  overrides the configuration.

With `ProgTest` and `Main` left out, nothing selects a `Prog` value. The
bundle still reaches `Bosatsu/Prog` if some definition calls it, and the
package's `:externals` then says so.

### Compiler work

1. **A third `Transpiler`.** `tool transpile` chooses among transpilers, so
   `tool transpile … matchless` uses the new one. The top-level `bundle`
   command uses it for libraries and leaves `build` and `test` unchanged.
2. **Share the package encoder.** `encodeMatchlessPackage` in
   [ShowEdn](../../core/src/main/scala/dev/bosatsu/tool/ShowEdn.scala)
   writes the same `MatchlessPackage` value for both commands. Each body
   keeps its own table.
3. **Every origin in the output.** `show` prints the packages asked for, and
   `tool show` leaves Predef out. The emitter walks every scope of the
   compiled namespace, in `topoSort` order.
4. **The `:deps` maps.** For each origin, take the package names in the
   globals written in that origin, including references inlined into
   other origins. Record `depFor(origin, pack)` when it differs from the
   origin. `TreeShake` makes this walk.
5. **Test and main types.** [EntryPoints](../../core/src/main/scala/dev/bosatsu/EntryPoints.scala)
   checks the value type against each closed entry using the compiler's
   subtype proof search and checker. It keeps the entry that selected
   the binding for the host. Lint and dead code elimination preserve
   selected private bindings.
6. **Arity of externals.** Both commands print each external as
   `[name arity]`, using the same `Type.Fun.arity` as the C generator.
   A host can check the number of parameters at link time.
7. **User externals.** The [language guide](../src/main/paradox/language_types.md)
   describes the host's responsibility for typing and termination when
   a bundle uses its own externals.

## Types are optional

Type checking ends before lowering. Inside a bundle every use of a value is
already known to be consistent, and no reader needs a type to evaluate.
Matchless nodes carry layouts instead. `(enum 1 [0 2] h t)` says tag one of
a family whose tags have zero and two fields.

A host can do three things with no type information.

1. **Run tests.** A `Test` has one fixed layout, which `Test.fromValue`
   reads without a type. Tag zero is an assertion with a `Bool` and a
   `String`. Tag one is a suite with a `String` and a `List` of tests.
2. **Run its own effect type.** A `Work` value is whatever the host's
   externals built.
3. **Read a result at a type the host was written for.** The host's own
   type is the schema. A Rust `struct Report { url: String, size: BigInt }`
   reads a product of two fields. This is how the C runtime's externals and
   `PredefImpl` already work.

The third case needs the representation rules written down once.

| Bosatsu | Value in Matchless |
| --- | --- |
| A struct with no fields, such as `Unit` | The empty product, `nil` |
| A struct with one field | The field itself |
| A struct or tuple with two or more fields | A product of the fields in order |
| An enum | The constructor's position in the declaration as the tag, then its fields |
| An enum of two constructors, one without fields and one whose only field is the type itself | A non-negative integer |
| `Bool` | Tags `False` 0 and `True` 1 in family `[0 0]` |
| `List` | Family `[0 2]`. Tag 1 holds the head and the tail |
| `Option` | Family `[0 1]`. Tag 1 holds the value |
| A function | A closure of fixed arity |
| An external type | Whatever the host's externals put there |

The rule itself is `dataFamily` in [TypeDecl](../../core/src/main/scala/dev/bosatsu/rankn/TypeDecl.scala).

### What types add

The boundary with the host is the one place nothing checks. Types serve
three purposes there.

- **Checking the host's assumptions.** A host decoder written for last
  month's `Report` reads the wrong field after someone adds one. With the
  definitions in the bundle, `link` can compare them with what the host
  expects and fail before anything runs.
- **Conversion without a host schema.** `False`, `None` and `[]` are the same
  value. A one-field struct is its field. A Python host that returns native
  objects, a generic printer and a JSON writer all need the type to tell
  them apart. `ValueToJson` takes defined types for this reason.
- **Generated declarations.** TypeScript declarations, Rust structs or
  Python stubs for the mains.

### Emitting them is cheap

Typed `show` already prints every form needed. An external type is a
`defined-type` without constructors.

```clojure
(defined-type "App/Jobs" Report
  :constructors
    [(constructor-fn Report
       :fields [[url "Bosatsu/Predef::String"] [size "Bosatsu/Predef::Int"]])])
(defined-type "MyLib/Work" Work :params [[e :co "*"] [a :co "*"]])
[fetch
  ("Bosatsu/Predef::Fn1"
    "Bosatsu/Predef::String"
    ("MyLib/Work::Work" "Bosatsu/Predef::String" "Bosatsu/Predef::String"))]
```

The bundle would add a type to each test, main and external, and give each
origin a `:types` vector with the definitions those types reach. The forms
are the ones typed `show` prints, by the same rule as for packages. Two
pieces are new in the compiler.

- **The reachable set.** Walk the types of tests, mains and externals, then
  the fields of each definition found.
- **Scoped type names.** `"MyLib/Work::Work"` is ambiguous when a build holds
  two versions of a package. Origins give the scope. A definition sits in
  the `:types` of its origin, and a constant written in an origin can
  resolve through that origin's `:deps`, as a global does. `ScopedJsonTypes`
  in [MixedCompilationSource](../../core/src/main/scala/dev/bosatsu/tool/MixedCompilationSource.scala)
  solves the same problem for JSON.

Consider emitting each definition's representation as well (newtype, struct,
integer or enum with its family) so a host does not re-derive `dataFamily`.

### Reading them is the work

A host that interprets types needs a model of `forall`, `exists` and type
application, substitution of arguments into constructor fields, and the
representation rule. That is a deliverable of its own, and it comes after
the interpreter. Adoption can be gradual.

1. **No types.** Everything in the list of three above.
2. **Pinned forms.** A host with no type model keeps the `defined-type`
   text it was written against and compares it with the bundle's at link
   time. EDN equality is enough.
3. **Typed views.** Checked derives in Rust, native values in Python,
   `ValueToJson` and `ValueToDoc` on the JVM.

## A Bazel rule

`bosatsu_bundle` writes one bundle from compiled groups and libraries. It
is the fourth composition root in [rules_bosatsu](../../rules_bosatsu/README.md),
after `bosatsu_test`, `bosatsu_binary` and `bosatsu_json`. Each of those
runs one action that reads every implementation and library the root
reaches and resolves the whole graph. The bundle rule runs the same kind of
action with a different output. This `BUILD` text is a sketch.

```starlark
bosatsu_packages(
    name = "jobs",
    srcs = ["Jobs.bosatsu"],
    deps = ["@my_lib//:lib"],
    exports = ["@my_lib//:lib"],
)

bosatsu_bundle(
    name = "jobs_bundle",
    deps = [":jobs"],
    main_types = ["exists e, a. MyLib/Work::Work[e, a]"],
)

rust_test(
    name = "jobs_test",
    srcs = ["jobs_test.rs"],
    data = [":jobs_bundle"],
    deps = ["@crates//:bosatsu"],
)
```

### Attributes

| Attribute | Value | Meaning |
| --- | --- | --- |
| `deps` | `bosatsu_packages` groups and libraries | The roots. A group gives its tests and mains. A library gives the mains named in `mains`, from its exported values. |
| `test_types` | Strings. Default: the two standard entries | The test entries. `[]` writes a bundle with no tests. |
| `main_types` | Strings. Default `[]` | The main entries. `[]` selects no main by type and lets a named main have any type. |
| `mains` | Strings of the form `Package::name`. Default `[]` | The named mains. |
| `json` | Boolean. Default `False` | Write the JSON projection. |

The output is one file, `<name>.bundle.edn` or `<name>.bundle.json`.

A Starlark string list cannot tell an attribute that was left out from an
empty one. So `test_types` carries its default in the rule, and `[]` means
none. `main_types` needs no such default, because an empty list and no
restriction are the same thing. `deps` takes several roots, where a test or
a binary takes one group, so one bundle can serve a whole application.

### Origins in a Bazel build

The rules already keep each library's dependencies in its own scope, so that
two releases of one library can link into one program. The compiler's build
of such a graph has a scope for each library, one for each package of a
group, and one for the compiler's Predef. Origins follow these scopes one
for one.

| Scope | Origin key |
| --- | --- |
| A library, the toolchain core included | `["name" "version"]`, as in a library build |
| One package of a `bosatsu_packages` group | The package name, such as `"App/Jobs"` |
| The compiler's Predef | `:predef` |

For the target above, the origins would be these.

```clojure
:tests [(test "App/Jobs" "App/Jobs" test "Bosatsu/Predef::Test")]
:origins
  [(origin :predef
     :packages [(package :name "Bosatsu/Predef" ...)])
   (origin ["my_lib" "1.0.0"]
     :packages [(package :name "MyLib/Work" ...)])
   (origin "App/Jobs"
     :deps {"Bosatsu/Predef" :predef "MyLib/Work" ["my_lib" "1.0.0"]}
     :packages [(package :name "App/Jobs" ...)])]
```

- **A package of a group is its own origin.** Each group declares its own
  `deps`, so two groups can bind one package name to different libraries.
  The compiler already resolves the imports of each such package
  separately. The packages of the groups one root reaches have distinct
  names, since emission fails otherwise, so the name is a key.
- **One Predef.** This build drops the Predef each library embeds and uses
  the toolchain compiler's for every scope. A Predef definition appears
  once, in the `:predef` origin.
- **No labels.** Labels reach the compiler for its error messages. They stay
  out of the bundle, so its bytes do not change when a target moves.
- **Type entries.** An entry is read in the scope of each root package, where
  the value's own type was resolved. Two root packages can then resolve one
  entry to different libraries, and the origin on each test and main keeps
  them apart. An entry that no root can see is an error.

### What the rule needs

In the compiler:

1. **A worker operation.** Add `emit-bundle` beside `emit-c` and
   `render-json` in `BazelWorker.Operation`. Its options follow
   `render-json`: `--manifest`, `--implementation-labels`, `--root-bundle`
   and `--root-library`, here repeatable, then the options under
   [tests and mains](#tests-and-mains) and `--out`.
2. **An origin spelling for these scopes.** `show` never reads such a graph,
   so `MixedScopeKey` has no `MatchlessEdn.Origin`. Add the three spellings
   above.
3. **Roots across several groups.** `emit-c` takes the tests of one
   implementation file, or one main package. The bundle takes the tests and
   mains of every root file. A library root gives named mains, checked
   against its exports as `render-json` checks `--main`.
4. **No runtime binding.** `emit-c` binds each external to the C runtime and
   checks a group that compiles a core source against the release manifest.
   The bundle binds nothing. It lists externals for the host. A group may
   then declare externals of its own, under the policy the bundle needs
   anyway.

In Starlark:

5. **The rule.** Merge the providers of `deps` as `bosatsu_packages` does,
   write the implementation graph with the helper the other roots share,
   and run the operation. It needs the compiler toolchain alone. There is
   no C toolchain and no runtime, and a release manifest is needed only
   when the graph reaches the toolchain core, as for `bosatsu_json`.
6. **Bytes that depend on the inputs alone.** The action is cached and can
   run remotely. The bundle holds no path, no label and no time. Dependency
   order leaves ties, so the emitter breaks them by key and by name.
7. **Tests and documentation.** A README section and cases in the harness:
   a bundle from two groups and an import, an empty `test_types`, an entry
   that no root can see, and equal bytes from two output bases. Gazelle
   writes test and binary targets only from directives, so it needs nothing.

### Running a host's tests

`bosatsu_test` links the C runner, which knows `Test` and `ProgTest`. A
group whose test has another type runs under the host's own test rule with
the bundle as `data`, as `jobs_test` does above. The toolchain pins the
compiler and the workspace's own lock pins the host library, so `:format`
is the check that the two agree.

## Host libraries

Every host offers the same four steps: parse a bundle, link it against
externals, evaluate a main, run the tests. Linking fails with the list of
missing externals and of test types that have no runner.

### Rust

```rust
#[derive(Clone)]
pub enum Value {
    Int(Int),                       // i64 fast path, big integer otherwise
    Int64(i64), Float64(f64), Char(char), Str(Arc<str>),
    Product(Arc<[Value]>),
    Sum(u32, Arc<[Value]>),
    Fn(Arc<Closure>),               // compiled body and captured values
    External(Arc<dyn Any + Send + Sync>),
}

pub trait Externals {
    fn lookup(&self, package: &str, name: &str) -> Option<External>;
}
```

- **Boxing.** `Value::external(x)` stores any host value, and
  `v.downcast::<T>()` reads it back. This is `ExternalValue` on the JVM.
- **Layers.** `core::externals()` covers Predef, `Int64`, `Float64`, `Array`,
  `Bytes` and `Lazy`. A `prog` layer is optional. `a.or(b)` composes them.
  Today these packages declare 37, 22, 30, 28, 24 and 2 external functions.
  `Prog`, its concurrency package and IO declare 69 more.
- **Runners.** A runner turns a value of one test type into a `Test`. `Test`
  needs none. The `prog` layer registers one for `Bosatsu/Prog::ProgTest`,
  and a `Work` host registers one for its own test type.
- **Decoding.** A `FromValue` trait with a derive follows the representation
  rules from the Rust type alone. With `:types` present the derive also
  checks itself at link time.
- **The interpreter.** Port `ToValue`: compile each body to closures over a
  frame of slots. A recursive closure receives itself when called, so
  captures never form a cycle. Only `Var` in a `Prog` layer can.
- **Stack depth.** Non-tail recursion stays recursion in Matchless.
  Evaluating it over a long list, and dropping a long list, both use the
  native stack. Run on a thread with a large stack and drop iteratively.
- **Strings.** Bosatsu orders strings by code point. That is the byte order
  of UTF-8, so `str` already compares correctly. A cursor can be a byte
  offset.

### Python

A PyO3 package over the Rust crate.

```python
ext = bosatsu.core_externals()

@ext.define("MyLib/Work", "flat_map")
def flat_map(work, fn):          # fn is a callable bosatsu.Fn
    return Bind(work, fn)

program = bosatsu.load("app.bundle.edn").link(ext)   # raises MissingExternals
work = program.eval("App/Jobs", "nightly")           # your own objects return
```

- A Python object is boxed as an external and comes back by identity.
- Without `:types`, results are handles with accessors. With `:types`, an
  `Int` becomes an `int`, a `List` a `list`, a struct an object that
  supports `match`, and a function a callable.
- A value at a type variable stays a handle until the host knows its type.
- Release the GIL during evaluation and take it for Python externals.
- A native stack overflow would end the Python process, so the large stack
  is required here.

If Python is the only host, `tool transpile … python` already runs Bosatsu
there with host externals. The package earns its place when a team wants
one runtime for Rust and Python, or wants to load bundles at run time.

### JVM

The evaluator exists and is published. The release workflow runs
`sbt ci-release`, which publishes `compiler-core` under `dev.bosatsu`
through Sonatype. It contains the Matchless decoder,
`ToValue`, `Value`, `Externals`, `FfiCall`, `Predef.evalExternals` and
`Test.fromValue`. A JVM reader is the bundle envelope plus these.

**Build it first and keep it in the compiler's tests.** Evaluate every test
of `test_workspace` twice, directly and through a bundle written and read
back, and require the same results. That proves the bundle is
self-contained before any Rust exists.

A JVM host has two modes, and only the JVM and Scala.js can offer the
second.

1. **Bundle runtime.** Read a bundle made at build time.
2. **Embedded compiler.** Type-check source in the host process and evaluate
   it. [JsApi](../../jsapi/src/main/scala/dev/bosatsu/jsapi/JsApi.scala)
   does this for JavaScript over `MemoryMain`.

Three pieces are missing for Java users.

- **A Java-friendly API.** `Value` is an opaque alias of `AnyRef`. Results
  come as cats `Eval`, and argument lists as `NonEmptyList`. Scala callers
  manage. Java callers need a small facade.
- **A public pure layer.** `Predef.pureExternals` is `private[bosatsu]`.
- **A small artifact.** `compiler-core` holds the parser and type checker
  and depends on cats, cats-parse, decline, paiges and the ScalaPB runtime.
  A runtime-only module would need Matchless, `Value`, the externals and
  EDN split out. Start by depending on `compiler-core` and split when the
  size matters.

```java
Externals ext = Externals.pure()
    .add("MyLib/Work", "pure", a -> new Pure(a))
    .add("MyLib/Work", "flat_map", (work, fn) -> new Bind(work, fn));

Program program = Bundle.read(path).link(ext);   // throws MissingExternals
Object work = program.eval("App/Jobs", "nightly");
```

Boxing costs nothing on the JVM. A host object is already a value. The one
exception is an array, which the host must put in a class of its own,
because a struct is an array.

## One repository, one version

Keep the Rust crate in this repository, in a `rust/` Cargo workspace, and
publish it from the release workflow.

- **CI ties writer to reader.** A job builds the compiler, writes the bundle
  of `test_workspace` tests, and runs it in Rust. It compares the outcome
  with `tool test`. A change to Matchless that the reader cannot follow
  fails in the pull request that makes it.
- **One version.** A `v*` tag already drives the [release](../../release.md)
  through `sbt-dynver`. Publish the crate in that workflow with the tag's
  version. Cargo reads the version from `Cargo.toml`, so write it from the
  tag just before `cargo publish`. The alternative is a committed version
  that the workflow checks against the tag, as it does for `sbt-dynver`.
- **Version and format are different numbers.** `:format` changes only when
  an old reader would misread a new file. The crate lists the formats it
  reads. The guaranteed pair is a compiler and a crate of the same release.
- **Publishing is permanent.** A crates.io version can be yanked but never
  replaced, like a Maven Central release. Publish after the other release
  checks pass, and skip a version that is already there so a rerun works.
- **Mirror the workflow.** `GithubWorkflowJsonParityTest` compares the
  workflow files with `test_workspace/Bosatsu/Example/Json/Github/Workflows`.
  A new release step needs the same edit there.
- **Python wheels.** Build them in the same workflow and give them the same
  version.

## Exercise: a JavaScript or Lua backend outside the compiler

Suppose a tool in another repository reads a bundle and writes one
JavaScript module or one Lua chunk. It has the bundle and the documents we
publish, and none of the compiler's code. Each step either works or shows
something the design must provide.

| Step | What the tool does | What it relies on |
| --- | --- | --- |
| Read | Parses EDN and ports the decoder | The [syntax](matchless-edn.md), which is written down |
| Name | Resolves each global through `:deps`, then makes one identifier for each origin, package and name | The per-origin maps |
| Order | Emits origins, packages and definitions front to back as constants | The dependency-order rule |
| Functions | Emits a function per `fn` and copies captures when it creates one | A statement of what a capture is |
| Control | Turns `let-mut`, `set!`, `while` and `do` into variables and loops | Their meaning as statements |
| Data | Picks a representation from the family on each node | Nothing else. No type is needed |
| Scalars | Supplies big integers, 64-bit integers, strings and cursors | The semantics below |
| Externals | Ships the core externals in the target language and takes the rest from the user | Each package's `:externals`, with arities |
| Tests | Emits a short runner over the `Test` layout | The fixed layout |
| Exports | Exports the tests and mains | `:tests` and `:mains` |

These are hand translations of real `show` output. They ran in Node and
LuaJIT with stub externals. A self tail call arrives as a loop, so no tail
call support is needed.

```javascript
// (def total (fn [xs] (let-mut [!88 !89 !90 !91] (do ... (while !88 ...) !89))))
const Demo_Fwd$total = (xs) => {
  let m88, m89, m90, m91;
  m90 = xs; m91 = 0n; m88 = true;
  while (m88) {
    if (m90[0] === 0) { m88 = false; m89 = m91; }
    else {
      const a92 = m90[1], a93 = m90[2], h = a92, t = a93;
      const a94 = t, a95 = P.add(m91, h);
      m90 = a94; m91 = a95;
    }
  }
  return m89;
};

// (def report (fn [url] ... (fn [body] {:captures [url]} ...)))
const App_Jobs$report = (url) =>
  W.flat_map(
    W.fetch(url),
    ((slot0) => (body) => W.pure([slot0, P.length_String(body)]))(url));
```

```lua
local function report(url)
  return W.flat_map(W.fetch(url), (function(slot0)
    return function(body) return W.pure({ slot0, length_String(body) }) end
  end)(url))
end
```

### What the tool must be told

The [execution contract](matchless-semantics.md) explains these rules.
The syntax also supports standalone optimizer fixtures. The stronger
invariants for compiler output apply to complete definitions in bundles.

- **Captures are copies.** A closure made in a loop must not share the
  loop's variable. The explicit capture list exists for this. It also lets
  a Lua closure take its captures as one table, which avoids Lua's limits of
  200 locals in a function and 60 upvalues in Lua 5.1 and LuaJIT.
- **Compare value names directly.** A named local and its references share
  a key within a definition. Look up a global by resolved origin, package
  and key. Match external registrations, definitions, imports, exports and
  entry points by the same keys. For example, a host registers `operator +`
  under `op__plus` and the literal source name `op__plus` under
  `q__op____plus`. Standalone Matchless syntax still permits shadowing.
- **Cells start uninitialized.** `assert` states a fact and inserts no
  additional branch. Evaluate the predicate for its writes. `set!` in a
  condition writes the cell and yields true.
- **`Int` has no bound.** JavaScript has `BigInt`. Lua has nothing, and a
  double loses integers past 2^53, so a Lua backend ships a big integer.
- **`Int64` wraps.** The compiler rewrites `eq_Int64` and `cmp_Int64` to the
  built-in comparison and folds some conversions, as
  [Int64Intrinsics](../../core/src/main/scala/dev/bosatsu/Int64Intrinsics.scala)
  describes. A backend's `Int64` externals must agree with its `i64`
  comparison.
- **`Float64` comparison is total.** NaN equals NaN and is below every other
  value. Neither language's `<` does this.
- **Strings compare by code point.** JavaScript's `<` compares UTF-16 units,
  which puts U+1F600 below U+FFFF. Reference Lua's `<` uses the locale's
  collation.
- **Cursors are opaque.** A UTF-16 index suits JavaScript and a byte offset
  suits Lua. `str/next?` steps one code point in both.
- **Recursion depth.** Non-tail recursion stays recursion. The engine's stack
  bounds it, as the native stack does in Rust.

### What the exercise shows

- **The bundle is enough.** It is a `CompilationNamespace` written to a file.
  Origins are its scopes, `:deps` is `depFor`, and `:tests` and `:mains` are
  `testEntries` and `mainValues`. The in-tree generators read nothing more,
  and from an external's type the C generator takes only the arity.
- **Two rules came from this exercise.** Dependency order at every level, and
  an arity on every external. An interpreter that evaluates lazily and looks
  externals up by name needs neither.
- **Two artifacts belong beside the bundle.** The semantics note above, and
  a conformance bundle of the `test_workspace` tests attached to each
  release. A backend that passes it agrees with the evaluator as far as the
  tests reach. Start with the smoke test and the `Test` layout. The full
  suite needs the workspace externals and a `ProgTest` runner.
- **Types stay optional.** No step used one. Generated TypeScript
  declarations are the first thing an outside tool would want them for.
- **The Scala analyses stay behind.** `IntLoop` and its relatives improve the
  generated C. An outside tool writes its own or goes without.
- **JavaScript has a shorter route for an interpreter.** `core` is
  cross-built for Scala.js, so the JVM bundle runtime also runs there. A
  generated backend is for hosts that want small output and no interpreter.

## Order of work

1. **Bundle emitter without types, and the JVM reader in the compiler's
   tests.** Two checks are the acceptance test. Evaluation through a bundle
   gives the results of direct evaluation. Each definition in a bundle is
   the definition `show` prints for that value with the same passes.
2. **Test and main types.** The options, the configuration fields and
   discovery by subsumption. This is useful without the bundle.
3. **The Bazel rule.** The worker operation, the origin spelling for a
   graph of groups and libraries, and `bosatsu_bundle` with its harness
   cases.
4. **The semantics note and the conformance bundle.** Attach the bundle to
   releases.
5. **The Rust crate in `rust/`.** Reader, interpreter and core externals
   that pass the conformance bundle. Publish it with the next release.
6. **`:types` in the bundle.** Compiler work only. Readers ignore it.
7. **Typed views.** Pinned forms first, then the Rust derive check, the
   Python package and the JVM facade over `ValueToJson`.

## Open questions

1. **Should `Work` be external at all?** An ordinary enum also compiles,
   with an existential for the bind. The host then reads plain data and
   calls closures. No externals are needed, and `eval` and `test` keep
   working. The cost is that the host depends on the constructor order.

   ```bosatsu
   package MyLib/Work

   export (Work, pure, fail, flat_map, fetch)

   enum Work[e: +*, a: +*]:
     Pure(a: a)
     Fail(e: e)
     Fetch(url: String, next: String -> Work[e, a])
     FlatMap(bind: exists b. (Work[e, b], b -> Work[e, a]))

   def pure[e, a](a: a) -> Work[e, a]: Pure(a)
   def fail[e, a](e: e) -> Work[e, a]: Fail(e)
   def flat_map[e, a, b](work: Work[e, a], fn: a -> Work[e, b]) -> Work[e, b]:
     FlatMap((work, fn))
   def fetch(url: String) -> Work[String, String]: Fetch(url, body -> Pure(body))
   ```

2. **Which commands declare user externals legal?** A package with them
   cannot run under `eval` or the C `test` without an implementation. The
   same holds for a test type that only a host can run.
3. **Does `:deps` scope every type constant** when two versions of a package
   are in one build? A type can reach a library through the signature of a
   dependency without that library importing the type's package.
4. **Should the bundle promise unique local names** in each definition? It
   would remove a renaming pass from every generated backend.
5. **What do hosts promise about deep recursion?** A large stack, a limit
   with a clear error, or an explicit stack in the interpreter.
6. **Should a build be able to forbid a package,** so that reaching
   `Bosatsu/Prog` fails in the compiler and not at link?

## What was checked for this document

- The JVM tests read the rendered bundle of `test_workspace` and compare
  every test result with direct evaluation. They also compare each body
  visible in `tool show --ir matchless` with the corresponding bundle body.
- The three Bosatsu packages compile with a development build at commit
  `7c0d8ce0`. The type forms are that build's output, trimmed.
- With that build, `MyLib/Work` was published as `my_lib` 1.0.0 to a local
  store and `App/Jobs` compiled as `my_app` 1.0.0 with `my_lib` as a
  dependency. The `(package …)` form under "A host that runs `Work`" is the
  `show --ir matchless` output of `my_app`, with `nightly` removed. The same
  run prints Predef as a package of `my_app`, with `length_String` defined
  in Bosatsu. The bundle around these forms is proposed, not output.
- With the external `Work`, `tool test` passes the test in `App/Jobs`, and
  `tool eval` of `nightly` reports the missing external.
- A use before its definition is a type error.
- The JavaScript and Lua translations ran with stub externals, including the
  string-order and 2^53 observations.
- JVM tests check that a Python evaluator for an existential entry
  selects a concrete application and that the bundle records the same
  entry for the host.
- The Bazel section follows the rule sources and `MixedCompilationSource`.
  No Bazel build was run for it.
- The Rust, Python, Java and Starlark blocks are sketches. They were not
  compiled.
