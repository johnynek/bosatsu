# A Matchless bundle for embedding Bosatsu

**Status** Proposed. Nothing here is implemented. It builds on the
[Matchless EDN codec](matchless-edn.md), which is.

Emit the tests and chosen values of a whole build as one EDN file of linked
Matchless. A host library reads the file, supplies the externals and
evaluates. The host decides which effects exist. An application can define
its own `Work[e, a]`, implement its externals, and never link `Prog`.

The first readers are a JVM library, a Rust crate and a Python package over
the crate. The same file should be enough for a tool outside this repository
to write a new backend.

[Example](#a-host-that-runs-work) · [What exists](#what-the-compiler-has-today) ·
[The bundle](#the-bundle) · [Types](#types-are-optional) ·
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

Both packages compile today. `tool show --ir matchless` prints these two
definitions, among others.

```clojure
(def report
  (fn [url]
    (MyLib.Work/flat_map
      (MyLib.Work/fetch url)
      (fn [body] {:captures [url]}
        (MyLib.Work/pure
          [slot-0 (Bosatsu.Predef/length_String body)])))))
(def test (enum 0 [2 2] true "report keeps its size"))
```

The proposed bundle wraps the same bodies. It names every external the
program can reach and marks the entry points.

```clojure
(bundle
  :format 1
  :compiler "0.0.72"
  :matchless-passes [hoist-invariant-loop-lets reuse-constructors global-inlining]
  :origins ["my_app 1.0.0" "core_alpha 10.0.0"]
  :externals
    [(external 0 "MyLib/Work" fetch 1)
     (external 0 "MyLib/Work" flat_map 2)
     (external 0 "MyLib/Work" pure 1)
     (external 1 "Bosatsu/Predef" length_String 1)]
  :roots
    [(root 0 "App/Jobs" nightly [value])
     (root 0 "App/Jobs" test [test])]
  :defs
    [(def 0 "App/Jobs" report
       (fn [url]
         (MyLib.Work/flat_map
           (MyLib.Work/fetch url)
           (fn [body] {:captures [url]}
             (MyLib.Work/pure
               [slot-0 ((at 1 Bosatsu.Predef/length_String) body)])))))
     (def 0 "App/Jobs" test (enum 0 [2 2] true "report keeps its size"))])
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
- **`show --ir matchless`.** It prints `(def name body)` for each selected
  package, as EDN or `--json`. It is not the bundle. It prints only the
  selected packages, so the bodies of dependencies and of Predef are
  missing. Each body carries its own `with-origins` table.
- **The whole-build view.** A [CompilationNamespace](../../core/src/main/scala/dev/bosatsu/codegen/CompilationNamespace.scala)
  gives a [Transpiler](../../core/src/main/scala/dev/bosatsu/codegen/Transpiler.scala)
  the compiled definitions, `treeShake(roots)`, `testEntries`, `mainValues`,
  the externals with their types, `topoSort` and `depFor`. The C and Python
  generators receive this and nothing else from the compiler.
- **An evaluator that reads no types.** [ToValue](../../core/src/main/scala/dev/bosatsu/matchless/ToValue.scala)
  evaluates Matchless and matches no global by name. `FfiCall.call` takes a
  type, and every implementation ignores it.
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

### Contents

| Key | Content |
| --- | --- |
| `:format` | An integer. A reader rejects a number it does not know. |
| `:compiler` | The compiler version, for error messages. |
| `:matchless-passes` | The passes that ran, as `show` prints them. |
| `:origins` | One label per scope, such as a library name and version. An origin is an index into this vector. |
| `:externals` | `(external origin package name arity)` for each external a root can reach. |
| `:roots` | `(root origin package name roles)`. Roles are `test`, `prog-test`, `main` and `value`. |
| `:defs` | `(def origin package name body)` in dependency order. |
| `:types` | Optional. See [types](#types-are-optional). |

### Rules

1. **Globals are linked.** In the compiler `Global(from, pack, name)` records
   the scope where the reference was written, and `depFor` resolves it. The
   bundle stores the scope that defines the name. A bare global means origin
   zero, and `(at i g)` selects another. One table serves the whole file.
2. **Definitions come in dependency order.** A body refers only to
   externals, to earlier definitions and to its own name. The compiler
   already rejects a use before the definition inside a package, and
   packages have a topological order. A reader can evaluate or emit the list
   front to back.
3. **Only reachable code is present.** The emitter tree-shakes from the
   roots. `:externals` therefore lists exactly what a host must supply.
4. **Readers skip keys they do not know.** This lets `:types` and later
   sections arrive without a new format number.
5. **Origin labels are for messages.** A host looks an external up by
   package and name. Two versions of one package share an implementation
   unless the host chooses to look at the origin.

### Compiler work

1. **A third `Transpiler`.** `tool transpile` chooses among transpilers, so
   `tool transpile … matchless` follows from adding one. Top-level `build`
   and `test` construct `ClangTranspiler.Arguments` directly and need their
   own option.
2. **Root selection.** `mainValues` filters by type, and the C generator
   asks for `Bosatsu/Prog::Main`. Add a repeatable `--root Package::name`,
   a way to take every value of one type, and a flag for all tests.
3. **Linking.** Rewrite each global's origin to `depFor(from, pack)`, map
   scopes to indices, and encode bodies against one shared table. The
   encoder is private and builds a table per call, so it needs an entry
   point that takes the shared index function. `decodeIndexedExpr` already
   reads a body against a supplied table.
4. **The manifest.** Take the arity of each external from its type, as the
   C generator does with `Type.Fun.arity`.
5. **A policy for user externals.** The [language guide](../src/main/paradox/language_types.md)
   says only trusted libraries may declare externals. The compiler accepts
   them, and the evaluator refuses to bind them. Say that a bundle may
   contain them and that the host then owns the typing and termination
   guarantees.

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
  Python stubs for the roots.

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

The bundle would add a type to each root and external, and a `:types`
vector with the definitions those types reach. Two pieces are new in the
compiler.

- **The reachable set.** Walk the types of roots and externals, then the
  fields of each definition found.
- **Scoped type names.** `"MyLib/Work::Work"` is ambiguous when a build holds
  two versions of a package. Each definition needs its origin, and so does
  each type constant. `ScopedJsonTypes` in [MixedCompilationSource](../../core/src/main/scala/dev/bosatsu/tool/MixedCompilationSource.scala)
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

## Host libraries

Every host offers the same four steps: parse a bundle, link it against
externals, evaluate a root, run the tests. Linking fails with the list of
missing externals.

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
| Name | Makes one identifier for each origin, package and name | Linked globals |
| Order | Emits `:defs` front to back as constants | The dependency-order rule |
| Functions | Emits a function per `fn` and copies captures when it creates one | A statement of what a capture is |
| Control | Turns `let-mut`, `set!`, `while` and `do` into variables and loops | Their meaning as statements |
| Data | Picks a representation from the family on each node | Nothing else. No type is needed |
| Scalars | Supplies big integers, 64-bit integers, strings and cursors | The semantics below |
| Externals | Ships the core externals in the target language and takes the rest from the user | `:externals` with arities |
| Tests | Emits a short runner over the `Test` layout | The fixed layout |
| Exports | Exports the roots | `:roots` |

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

None of this is in the bundle, and today it is written only in `ToValue`
and the two generators. It belongs in one Matchless semantics note.

- **Captures are copies.** A closure made in a loop must not share the
  loop's variable. The explicit capture list exists for this. It also lets
  a Lua closure take its captures as one table, which avoids Lua's limits of
  200 locals in a function and 60 upvalues in Lua 5.1 and LuaJIT.
- **Local names can shadow.** The syntax preserves shadowing. A tool that
  hoists declarations must rename first.
- **Cells start uninitialized.** `assert` states a fact and inserts no
  check. `set!` in a condition yields true.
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
  The in-tree generators read nothing more, and from an external's type the
  C generator takes only the arity.
- **Two rules came from this exercise.** Dependency order in `:defs`, and an
  arity on every external. An interpreter that evaluates lazily and looks
  externals up by name needs neither.
- **Two artifacts belong beside the bundle.** The semantics note above, and
  a conformance bundle of the `test_workspace` tests attached to each
  release. A backend that passes it agrees with the evaluator as far as the
  tests reach. It needs only the `Test` layout to try.
- **Types stay optional.** No step used one. Generated TypeScript
  declarations are the first thing an outside tool would want them for.
- **The Scala analyses stay behind.** `IntLoop` and its relatives improve the
  generated C. An outside tool writes its own or goes without.
- **JavaScript has a shorter route for an interpreter.** `core` is
  cross-built for Scala.js, so the JVM bundle runtime also runs there. A
  generated backend is for hosts that want small output and no interpreter.

## Order of work

1. **Bundle emitter without types, and the JVM reader in the compiler's
   tests.** The equivalence check against direct evaluation is the
   acceptance test.
2. **The semantics note and the conformance bundle.** Attach the bundle to
   releases.
3. **The Rust crate in `rust/`.** Reader, interpreter and core externals
   that pass the conformance bundle. Publish it with the next release.
4. **`:types` in the bundle.** Compiler work only. Readers ignore it.
5. **Typed views.** Pinned forms first, then the Rust derive check, the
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
   cannot run under `eval` or the C `test` without an implementation.
3. **How are type constants scoped** when two versions of a package are in
   one build?
4. **Should the bundle promise unique local names** in each definition? It
   would remove a renaming pass from every generated backend.
5. **What do hosts promise about deep recursion?** A large stack, a limit
   with a clear error, or an explicit stack in the interpreter.
6. **Which spelling do the top-level commands use** for roots and for the
   output file?

## What was checked for this document

- The three Bosatsu packages compile with a development build at commit
  `7c0d8ce0`. The EDN under "A host that runs `Work`" and the type forms are
  that build's output, trimmed.
- With the external `Work`, `tool test` passes the test in `App/Jobs`, and
  `tool eval` of `nightly` reports the missing external.
- A use before its definition is a type error.
- The JavaScript and Lua translations ran with stub externals, including the
  string-order and 2^53 observations.
- The Rust, Python and Java blocks are sketches. They were not compiled.
