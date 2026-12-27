# Matchless as a compilation target

Proposed against [Bosatsu 7dfbae842](https://github.com/johnynek/bosatsu/tree/7dfbae842).
The Scala signatures below sketch the proposed API.

A backend author should be able to depend on `bosatsu-matchless`, read
definitions using their own symbols, assemble a program, optimize it, and
run it through a reference interpreter. A Bosatsu compiler client can give
the same backend a lowered program without exposing `TypedExpr`, the type
checker or the library resolver.

**Decision.** Give `Expr` one parameter for the entire global reference. Keep
the operations on that parameter separate. A parser needs to construct a
reference, a linker needs to resolve it, and an interpreter needs to obtain a
value. A transformation that just moves a reference needs none of those
capabilities.

The payoff is a small, testable language boundary. A backend can consume
integer IDs or its own symbol table, reuse the optimizations and compare
its results with the interpreter. The costs are a Scala API break, another
object per Bosatsu reference, a new cross-project and explicit contracts
for behavior previously inferred from package names. If the only client
is a new Bosatsu emitter, the generic API in core is a useful stopping
point. The separate artifact pays off when a client must build and run
without the compiler.

[Reference model](#reference-model) · [Capabilities](#capabilities) ·
[Text and macros](#text-and-macros) · [Programs and linking](#programs-and-linking) ·
[Project boundaries](#project-boundaries) · [PR sequence](#pr-sequence) ·
[Verification](#verification)

## Reference model

Today [`Global`](https://github.com/johnynek/bosatsu/blob/7dfbae842/core/src/main/scala/dev/bosatsu/matchless/Expr.scala#L619-L628)
stores an origin, a package and a binding. It is the only node that stores an
`A` directly. Change the leaf in the sealed hierarchy to

```scala
final case class Global[+A](ref: A) extends StaticAtom[A]
```

Bosatsu supplies its own representation in core.

```scala
final case class GlobalRef[+K](from: K, pack: PackageName, name: Bindable)

type ScopedExpr[+K] = Expr[GlobalRef[K]]
type ScopedBool[+K] = BoolExpr[GlobalRef[K]]
```

Use distinct names for the parameter of a Matchless algorithm (`A`) and a
Bosatsu dependency scope (`K`). For example, a library definition can have type
`ScopedExpr[(Name, Version)]`. Lowering a loose package produces
`ScopedExpr[Unit]`. Plain `Expr[Unit]` now has only **one** possible global,
which makes a mechanical search and replace of `Global` alone dangerous.
`Expr[Nothing]` still contains no globals. It can contain free locals.

A global denotes an immutable binding, available independently of local
scope. Moving it into a lambda cannot capture it or change which binding it
denotes. Reading it may force a shared lazy initializer. Keep the current
restrictions on speculation, including the special case for globals in
`ApplyArgs`. A host that needs a different value on every read must model
that operation as a call.

Locals, literals, enum families, Nat, the comparison domains, cells and
opaque string cursors are concrete parts of the target language. Keep the
current `Identifier.Bindable` and `Lit` value types shared, including synthetic
name identity and raw Float64 bits. Abstracting over both binders and
literals would make every binding or constant transformation depend on
another algebra. Nothing about a global requires this.

### Mapping references

Overload the first two operations for `BoolExpr` as well. Preserve the
stronger result type in the internal visitor for `CheapExpr`, `StaticAtom`
and string operands.

```scala
def mapGlobals[A, B](e: Expr[A])(f: A => B): Expr[B]

def traverseGlobals[F[_]: Applicative, A, B](e: Expr[A])(
    f: A => F[B]
): F[Expr[B]]

def globals[A: Order](e: ExprOrBool[A]): SortedSet[A]
```

Use one exhaustive rebuilding traversal, with `Id` for the pure case. Visit
each occurrence in constructor field order, including predicates, lambda
bodies, switch arms before the default, and cursor inputs. Use a trampoline
or work stack for deep trees. Sequence effects in that order. A short-circuiting
effect may stop at the first error. Keep the callback pure. Use the existing
structural fold for `globals`, where order of visitation is immaterial.
[`ExprTraversal.walk`](https://github.com/johnynek/bosatsu/blob/7dfbae842/core/src/main/scala/dev/bosatsu/matchless/ExprTraversal.scala#L58-L88)
visits the switch default before the arms, so using its visit order to
number serialized references would change output.

Rebuild exact nodes. For instance, use the `Either` binder constructor of
`Let`, since the convenience overloads can eliminate a binding. Preserve
`Always`, redundant branches, layout metadata and IDs. `Lambda.captures`
contains only `Capture` values. Globals in a decoded capture list are already
substituted into the body by `Lambda.withCaptures`. Mapping must preserve
identity and composition and commute with extracting references, modulo
duplicate removal for the set result. An arbitrary map can merge two
references. Only a meaning-preserving renaming is a valid relinking.

## Capabilities

Use the conventions in [coding_style.md](../../coding_style.md). Import Cats
typeclasses and immutable Scala collections at the top of each file. Each
row gives the minimum required by that operation. Evidence for one row
doesn't belong on the AST or on unrelated passes.

| Operation | Evidence or explicit input | What it permits |
| --- | --- | --- |
| Construct, pattern match, substitute slots, rename locals, compute weight, map globals | None on `A` | Copy, discard or visit a reference |
| Compare references, merge identical switch arms or check a round trip | `Eq[A]` | Compare corresponding leaves with `eqv` |
| Structural order, deterministic cleanup, sorted indices and scheduling | `Order[A]` | Compare leaves, get equality from the same order and use `.toOrdering` for Scala sorted collections |
| Optional hash index | `Hash[A]` | Cats Collections `HashMap` or `HashSet` using that instance. The initial implementation uses sorted indices |
| Explain a failure involving a reference | `Show[A]` | Render at the boundary. The failure itself can retain the reference |
| Read or write a fragment | `GlobalReader[A]` or `GlobalWriter[A]` | Decode or encode a single occurrence in a document |
| Recognize a builtin | Explicit `Intrinsics[A]` | Identify a trusted primitive, or decline |
| Inline a product or choose a direct call | `A => Option[Lambda[A]]` or `A => Option[(B, Result[A])]` | Query eligible definitions or target-specific plans |
| Interpret a collection of expressions | `Functor[F]` and `A => Eval[Value]` | Resolve lazily. No equality or names required by `ToValue.traverse` |
| Optimize a program | `Order[A]`, linked lookups, `Intrinsics[A]`, pass options and a schedule | Use deterministic definition identity. A sequential implementation needs no thread pool |

Preserve `A` all the way through. For example, `SplitProducts.Plan[A]` can
return `Map[Binding, B]` because the keys contain only concrete local names
and IDs. Deduplicating the result **values** would require evidence on `B`.
A new backend can use a private symbol type with just a reader and a
resolver to interpret a fragment.

### Equality across the boundary

* In core, derive `Order[GlobalRef[K]]` lexicographically from `Order[K]`,
  `Order[PackageName]` and the existing bindable order. This preserves the
  current expression ordering, including cleanup tie breaks. Convert
  `CompilationNamespace.keyOrder` once with `Order.fromOrdering`. Derive
  equality-only and display operations from `Eq[K]` and `Show[K]` respectively.
  Avoid competing implicit instances for the same operation.
* In Matchless, `Expr.exprOrder` compares two `Global` leaves using
  `Order[A].compare`. The mutually recursive predicate order uses that same
  instance. An equality-only tree comparison can use a paired work stack
  like `MatchlessTreeDiff` with `Eq[A]`. For optimizations compare binders
  by identity, consistently with their order. Preserve exact spellings
  separately in codec tests even when two spellings designate one binding.
* [`SwitchVariant.toIfElse`](https://github.com/johnynek/bosatsu/blob/7dfbae842/core/src/main/scala/dev/bosatsu/matchless/Expr.scala#L1082-L1111)
  calls `equals` on whole subtrees in two places. Python uses this path.
  Put `def toIfElse[A: Eq](s: SwitchVariant[A]): Expr[A]` in the companion
  and use the paired comparison for both tests. Putting `using Eq[A]`
  directly on the instance method would put the covariant parameter in an
  invariant position. Check the canonical loop guard in
  `HoistInvariantLoopLets` by matching its shape and concrete cell ID.
* Use `SortedMap.empty[A, V](using Order[A].toOrdering)` and the analogous
  `SortedSet`. For a hash-based alternative require a coherent Cats `Hash`
  on the **whole key**. When both are used, equality, ordering and hashing
  must agree. Keep iteration order explicit for generated output.
* Case classes and `CanEqual` do not supply these semantics. Check stable
  identifier patterns, `==`, `contains`, `distinct`, `groupBy`, `toMap`,
  `toSet`, map merges and test assertions, including on wrappers and tuples.
  Avoid interpolating a tree, an exception containing a key, or a scope
  into diagnostics. Return typed errors with a path and render with
  `Show[A]`, or report just the node kind when that suffices. For example,
  remove the interpolation of the entire failed substitution in `ApplyArgs`.
* Audit [`GlobalInlining`](https://github.com/johnynek/bosatsu/blob/7dfbae842/core/src/main/scala/dev/bosatsu/matchless/GlobalInlining.scala)
  in particular. Its summary keys, visited aliases and collected references
  use ordinary hash collections today. The C generator has the same issue
  in `AllValues` and direct-call cycle detection. A bound on the outer method
  alone changes none of these operations.

Separate `ExprAnalysis.localNames` from the Bosatsu query that also collects
global bindables. `ApplyArgs` uses the former to avoid capture. Preserve the
old query in core for clients that need it. First test a local, a global
and a synthetic with colliding spellings through substitution and both
emitters. A backend must allocate distinct target identifiers for local and
global bindings. If a backend relies on the old conservative avoidance,
fix its naming before relaxing the check.

### Builtins

```scala
trait Intrinsics[-A] {
  def primitive(ref: A): Option[Primitive]
}
```

Use a closed Matchless `Primitive` enum for the operations that have a shared
optimization rule. Include comparison and equality by domain, integer
arithmetic and shifts, Int64 bounds, arithmetic and conversions, and the
character conversion. Each case specifies arity, argument and result
representation, and semantics. For example, checked Int to Int64 conversion
returns the standard option layout. Low-bits conversion returns an Int64.
Classifying an operation promises those semantics even for calls left in
the program. Keep unknown calls and first-class function values callable.

Pass the classifier explicitly to the passes that inspect globals. Offer
`Intrinsics.none[A]` as an explicit choice for other producers. No global
default should silently disable Bosatsu optimizations. A classifier must
give the same answer for equivalent references and for references linked
to the same binding. Core supplies the classifier after validating reserved
packages and [Int64 declarations](https://github.com/johnynek/bosatsu/blob/7dfbae842/core/src/main/scala/dev/bosatsu/Int64Intrinsics.scala#L8-L44).
Parsing an arbitrary file never grants that authority.

Trace the classifier through `BuiltinCompareDomain`, `TestComparisonsDirectly`,
`SimplifyKnownConditions`, `FoldConstants`, `IntLoop.unitStep`, the loop
cloning check, and `StringLoop.countWhen`. Share the same primitive semantics
with the early rewrites in `Lowering` and `PatternCompiler`. Preserve
`CleanupPhase.Local` versus `AfterGlobalInlining`, folding limits, and the
point at which summaries are published. A comparison exposed by inlining
an alias must still be recognized. Keep backend-only native bindings and
library functions outside this enum.

For example, the cleanup entry point and the interpreter have independent
signatures. An interpreter can execute every builtin by ordinary lookup.

```scala
def postLoweringCleanup[A: Order](
    expr: Expr[A],
    options: LocalPassOptions,
    phase: CleanupPhase,
    intrinsics: Intrinsics[A],
    topLevel: Option[Global[A]]
): Expr[A]

def traverse[F[_]: Functor, A](es: F[Expr[A]])(
    resolve: A => Eval[Value]
): F[Eval[Value]]
```

Keep the overload taking `topLevel` internal. The public fragment entry
point passes `None`. Only the program optimizer can supply the checked
self-reference when lifting a recursive capture.

## Text and macros

Keep the [existing EDN contract](https://github.com/johnynek/bosatsu/blob/7dfbae842/docs/design/matchless-edn.md)
for Bosatsu. Add a simple, independent spelling for arbitrary references.
For a backend using integer symbols, the following expression calls symbol
17 with a local argument. The predicate tests the value of symbol 9.

```clojure
((global 17) x)
(true? (global 9))
```

The single argument of `global` is opaque EDN. Even a list that looks like
a Matchless call belongs to the reference codec. Keep this form distinct
from Bosatsu's two-argument `(global "A/B" f)`. A reader selects its dialect
explicitly. Malformed global forms cannot fall through to local calls.

### Reading a reference

The grammar recognizes a reference position and the reader constructs
`A`. Matchless wraps the result in `Global`, so the reader cannot inject
a computation into a cheap position. For example, the following signatures
belong to `TargetEdn` and use `Edn` and `EdnCodec` from the existing EDN
package.

```scala
enum GlobalForm {
  case Payload(value: Edn)
  case Named(path: String, name: Bindable)
}

trait GlobalReader[+A] {
  def read(form: GlobalForm, index: Option[Int]): Either[String, A]
}

trait GlobalWriter[-A] {
  def write(ref: A): GlobalForm
}

def parseExpr[A](text: String)(using GlobalReader[A]): Either[String, Expr[A]]
def parseBool[A](text: String)(using GlobalReader[A]): Either[String, BoolExpr[A]]
def exprDoc[A](e: Expr[A])(using GlobalWriter[A]): Doc
def boolDoc[A](b: BoolExpr[A])(using GlobalWriter[A]): Doc
def exprCodec[A](refs: EdnCodec[A]): EdnCodec[Expr[A]]
def boolCodec[A](refs: EdnCodec[A]): EdnCodec[BoolExpr[A]]
```

The two codec factories compose a payload reader and writer. An application
can also supply just a reader, for instance to look up symbols in a table.

```scala
def payloadReader[A](decode: Edn => Either[String, A]): GlobalReader[A] =
  new GlobalReader[A] {
    def read(form: GlobalForm, index: Option[Int]): Either[String, A] =
      (form, index) match {
        case (GlobalForm.Payload(value), None) => decode(value)
        case _ => Left("expected an unindexed global payload")
      }
  }
```

For example, this client needs neither an `Order` nor a way to print its
symbols. `ESymbol` is the representation of a numeric token in this EDN
parser. The input `((global bad) 41)` must fail at `root.callee`.

```scala
def readCall[A](text: String, lookup: Int => Option[A]): Either[String, Expr[A]] = {
  val reader = payloadReader[A] {
    case ESymbol(s) => s.toIntOption.flatMap(lookup).toRight("unknown symbol ID")
    case _          => Left("expected a symbol ID")
  }
  TargetEdn.parseExpr[A](text)(using reader)
}
```

Keep the grammar in one decoder for values, predicates, cheap operands and
macros. Handle reserved forms such as `str/zero`, `nat/zero` and comparison
operators before qualified symbols. In a reference position, `A.B/f` and
`(global "A/B" f)` both produce `Named("A/B", Name("f"))`. Parse the binding
using the same spelling rules as locals. Core validates the package path.
The encoder may use a bare qualified symbol only if it recovers the exact
path, bindable variant and text. A standalone predicate can abbreviate a
truth test on such a symbol. A list needs the explicit `true?` form.

Give the decoder an immutable reader for one body. It passes `None` for
an implicit origin and `Some(i)` for `(at i g)`, including explicit zero.
Reject nested indices, non-global targets and invalid indices. Propagate a
reader's `Left` with the existing node path and offending EDN. Neither
`Show[A]` nor a lookup of a global's definition is needed to report it.
Keep the public string error format of the existing readers.

### Scopes belong to the document

A per-leaf codec alone cannot implement origin tables. Keep the existing
`MatchlessEdn` Bosatsu facade in core. Give it a lower-level body reader
and writer in Matchless, separate from the payload codec factories.
The type parameter in `MatchlessEdn.parseExpr[K: Origin]` continues to
describe the origin. Its result becomes `Either[String, ScopedExpr[K]]`.
`TargetEdn.parseExpr[A]` constructs the complete reference
through `GlobalReader[A]`. Never infer the dialect by attempting both.

1. For loose input, supply a `Named` reader with a fixed origin. Reject
   `Payload`, explicit indices and tables. For library input, unwrap at
   most one nonempty `with-origins` at the root, decode its entries with
   `EdnCodec[K]`, then close the reader over the resulting `Vector[K]`.
   An absent index selects entry zero. No table is needed for a tree
   without globals. A scoped global with no entry fails.
2. On output, keep `GlobalWriter` pure. The internal body encoder takes
   a callback `A => (GlobalForm, Option[Int])`. The ordinary adapter always
   returns `None` for the index. In the scoped adapter, allocate a private
   table per encoding, insert encoded origins on first encounter in **field
   order**, omit the index for entry zero and wrap the finished body only
   when the table is nonempty. Use the existing stack-safe `Hash[Edn]` with
   Cats Collections for interning and a separate vector for order. Never
   intern by display text or by the host hash of `K`.
3. Preserve Bosatsu's indexed runtime API for opaque origins. Return the
   named body and a `Vector[K]` with one entry per occurrence. A generic
  equivalent can use `(global i)` and store the full `A` at position `i`.
   These pairs need no codec or equality on the opaque values. Read by
   explicit position, even if the decoder visits siblings in reverse.
   Keep the two out-of-band formats distinct.

For a lossless payload codec, decoding an encoded tree at the same root
recovers its structure and each reference under the supplied `Eq[A]`.
Require the payload itself to round-trip through EDN text. Bosatsu tests
also check exact spellings, the original `from` for every occurrence, and
canonical re-encoding. Two different origins can resolve to the same
definition. Deduplicating references by resolved identity would destroy
that information.

### Staging

Keep `Syntax.ml`, `mlBool`, `matchless(from)`, library readers and the
interpolators as Bosatsu conveniences in core. They return scoped trees.
Use the same decoder with a known reader at expansion time. Generalize the
existing lifter's origin callback to `In => Q[A]` where `Q` is the imported
alias for Scala's quoted expression type. The lifter emits `Global` around
that quote. It needs `Type[A]` and `Quotes`. A runtime `GlobalReader[A]`
cannot in general run during macro expansion or produce a quote for `A`.

For `matchless(from)`, parse package and name at compile time and generate
code constructing `GlobalRef` with the once-evaluated `from`, even with
zero occurrences. For library literals, lift the decoded scope. For
interpolation, use a private sum of ordinary references and hole indices.
Only the macro can make a hole. Keep the cheap-position check, deferred
capture construction, bounded lifting of deep trees and once-only,
left-to-right evaluation of arguments. A third-party producer can use the
runtime codec or supply its own compile-time reader and lifter. No quoted
code or library version dependency is required to parse an ordinary tree.

## Programs and linking

Consider two libraries X and Y which both refer to `Math/f`. X depends on
Math version 1 and Y depends on version 2. After inlining a function from X
into Y, the body may contain both references. Looking up both relative to Y
would silently call the wrong function.

| Reference in the body | Definition key after resolution |
| --- | --- |
| `GlobalRef(X, Math, f)` | `GlobalRef(MathV1, Math, f)` |
| `GlobalRef(Y, Math, f)` | `GlobalRef(MathV2, Math, f)` |
| `GlobalRef(Z, Math, f)` where Z also uses version 1 | `GlobalRef(MathV1, Math, f)` |

Keep the left column in expressions for exact output and the right column
in an immutable lookup index. Use distinct types for the two roles at the
API boundary. Defining the same binding twice is an error. Two references
resolving to one binding is ordinary linking. Substituting a function body
does not require rebasing any of its globals.

### Constructing a program

```scala
final case class Key[A](self: A)
final case class Definition[A](key: Key[A], body: Expr[A])

enum Declaration[A] {
  case Defined(value: Definition[A])
  case External(key: Key[A], arity: Arity)
  case Imported(key: Key[A])
}

def prepare[A: Order](
    declarations: Vector[Declaration[A]],
    roots: Vector[A]
)(
    resolve: A => Either[LinkError[A], Key[A]]
): ValidatedNec[LinkError[A], Prepared[A]]
```

A `Key` supplies the self-reference needed by recursive cleanup. A producer
with canonical symbols can resolve with `a => Right(Key(a))`. Bosatsu
constructs the key using the **owner** returned by resolving `(ref.from,
ref.pack)`, keeping the package and name. The owning scope must resolve
its own self-reference back to the same key. Distinguish an external value
from a function with checked positive arity in `Arity`. An import is a
known interface without an implementation here, so it supplies no summary.
Require resolution to be deterministic and respect `Order[A].eqv`. For
instance, an origin cannot be omitted from the order if changing it can
select a different definition.

* Give `Prepared` a private constructor. Store declarations in input order.
  Derive `Order[Key[A]]` by projecting `self`, check for duplicates before
  insertion, then resolve every root, self-reference and distinct global
  in the bodies. Retain the reference-to-key index and a key-to-declaration
  index. Accumulate independent errors with `ValidatedNec`, in deterministic
  order. Report missing, ambiguous, conflicting and non-self-resolving
  bindings separately. Keep the order used to build the indices for
  subsequent optimization.
* Make `Prepared.close` produce a separate `Linked[A]` with a checked set
  of retained declarations. Reject imports required by that output. Require
  all selected roots to resolve, including exported or externally invoked
  values. A backend also binds the required externals before execution.
  For emission of every declaration, check all of them. For selected roots,
  walk the closure with a visited set so recursion terminates. Preserve
  declaration order in either case.
* Open fragments need no program. `show` may optimize with explicit imports
  and then select just the requested definitions. Keep loose evaluation's
  on-demand behavior. Use the fragment interpreter or restrict the input
  to the selected dependency closure before strict preparation. An unrelated
  entry point must not force evaluation or native provider loading. Do not
  implement strict linking by calling a resolver that silently falls back
  to the root, as [one current adapter can](https://github.com/johnynek/bosatsu/blob/7dfbae842/core/src/main/scala/dev/bosatsu/library/DecodedLibraryWithDeps.scala#L361-L368).
  Expose checked resolution from core and handle any legitimate root
  mapping explicitly.
* Rewrites may copy existing references or introduce a checked self-reference.
  A pass introducing any other global must declare it and rebuild the index.
  Keep the existing typed tree shaking initially. It already accounts for
  calls inserted by lowering, such as [list capture reversal](https://github.com/johnynek/bosatsu/blob/7dfbae842/core/src/main/scala/dev/bosatsu/TypedExpr.scala#L4156-L4167).
  Verify the retained Matchless dependencies against it before considering
  a separate reachability pass.

The checked states expose only immutable views. A schedule owns the
prepared input against which it was checked. Store the original order in
the prepared input so the driver cannot silently substitute another one.

```scala
type Group[A] = NonEmptyList[Key[A]]
type Layer[A] = NonEmptyList[Group[A]]

enum Selection {
  case All, FromRoots
}

def schedule[A](
    input: Prepared[A],
    layers: Vector[Layer[A]]
): ValidatedNec[ScheduleError[A], Scheduled[A]]

def optimize[A](
    input: Scheduled[A],
    options: PassOptions,
    intrinsics: Intrinsics[A]
): Prepared[A]

sealed trait Linked[A] {
  def roots: Vector[Key[A]]
  def declarations: Vector[Declaration.Defined[A] | Declaration.External[A]]
  def target(ref: A): Option[Key[A]]
}
```

Give `Prepared[A]` a method
`close(selection: Selection): ValidatedNec[LinkError[A], Linked[A]]`.
`target` succeeds for every retained occurrence. An arbitrary query may
fall outside the index. Build the closure from the **optimized** bodies,
since rewriting can remove calls or copy references from a different group.
Do not reuse a schedule on a filtered program.

`Linked` guarantees reference closure. It makes no claim about dynamic
value types, initialization of every cell, guarded projections or cursor
ownership. The EDN decoder deliberately accepts open optimizer fixtures.
Executing arbitrary third-party input would require a separate verifier or
a checked interpreter. Keep the compiler's lowering invariants as explicit
preconditions for the existing backends.

### Scheduling and optimization

A flat vector of definitions loses two things that affect current output.
[`GlobalInlining`](https://github.com/johnynek/bosatsu/blob/7dfbae842/core/src/main/scala/dev/bosatsu/matchless/GlobalInlining.scala#L74-L229)
publishes summaries between dependency layers and expands product producers
only within a package. Supply a separate schedule with layers of nonempty
groups of definition keys. Construct it against the prepared program,
checking that each defined key appears exactly once. Ignore empty packages
for optimization while retaining their module metadata in core.

1. Bosatsu supplies the existing package layers and sorted singleton
   fallback for blocked packages. Within a group, identify local dependencies
   by resolved key, excluding self edges. Topologically sort them with source
   position as the tie breaker. Retain blocked definitions in source order.
   A standalone producer can use one group in one layer.
2. Run local cleanup on all bodies. Within a layer, every group starts
   with the same immutable summary snapshot. Each definition sees prior
   layers and earlier results in its group. Publish after inlining, folding
   and binder refresh. Then run local product expansion against that
   group's completed bodies, excluding self. Restore input order.
3. Preserve the current work budgets and alias cycle checks. A missing
   summary always permits leaving the call in place. When global inlining
   is disabled, perform just local cleanup. Keep backend plans such as
   `SplitProducts.plan` optional and build them on final bodies.

Expose a sequential driver and a group rewrite operation. Keep the
`Par.EC` driver in core, starting all independent tasks before awaiting
any, with deterministic merging at the layer barrier. Do not require a
backend to implement `Par` or dependency discovery. Compare both drivers
on the same schedule. Check scope resolution for mixed inputs, especially
the shared Predef owner whose constructor layouts are needed in multiple
scopes.

### What a backend receives

A consumer can iterate the declarations of `Linked[A]`, look up the target
of each occurrence, and evaluate with `A => Eval[Value]` or attach its own
symbols to definition keys. The interpreter installs lazy bindings before
forcing any body. Defer lookup itself with `Eval.defer` when constructing
the environment and memoize the value once per definition key. Two
different references to one definition must share initialization. Keep
library FFI calls, which currently consume a `Type`, in a core adapter.

Give C and Python a separate immutable emission description from core.
It supplies module paths and order, exported names, already selected
main/test entry points and external mappings. Keep the distinction between
a plain test and a program test. The C native provider check compares
[types and their resolved owners](https://github.com/johnynek/bosatsu/blob/7dfbae842/core/src/main/scala/dev/bosatsu/codegen/clang/ClangGen.scala#L235-L279).
Perform that check before erasure. Arity alone cannot establish ABI
compatibility. Keep C symbol collision checks with C naming. Python must
compare the resolved module identity when deciding whether a name is
local, including the case of two owners with the same package name.

Once a consumer has this input, it needs neither `CompilationNamespace`
nor the ability to recompile. Keep `CompilationSource` and the current
transpilers as compiler-facing adapters. The first extraction can leave
the C and Python implementations in core. A separate backend artifact
must depend only on the target and its own runtime support, so any shared
emission types must live below core.

## Project boundaries

Add one Scala 3 JVM/Scala.js cross-project, `bosatsu-matchless`, with
module name `compiler-matchless`. Keep the existing Scala packages and
release all artifacts together. Arrows below mean “depends on”. Existing
direct core dependencies are omitted.

```text
core  ──►  matchless  ──►  base
                │
                └──────►  intdecide
```

| Project | Ownership | Production dependencies |
| --- | --- | --- |
| `bosatsu-base` | Existing macros, `Require`, platform variants of `StackSafe` and `BosatsuInt`, `DataRepr` and `DataFamily`, `InlineBenefitModel`, pure numeric and Unicode operations | Scala and the existing platform libraries only. No new dependencies, including test libraries |
| `bosatsu-matchless` | Shared utilities listed below, AST, generic text reader/writer, traversal, program model, optimizer, planning, `InSetCompiler`, `Value` and `ToValue` | base, intdecide for `IntLoop`, Cats Core, cats-parse and Paiges. Use the existing library versions |
| `bosatsu-core` | `GlobalRef`, package and library names, trusted primitives, typed lowering, scopes, origin codecs and macros, platform integration, current emitters | matchless plus existing compiler dependencies. Cats Collections for the Bosatsu origin table |

Put `Identifier`, `Lit`, lexical support, `StringUtil`, `Region`,
`RecursionKind`, `Nullable`, `Edn`, `EdnCodec` and `Toposort` in the
Matchless project. Keep their existing package names and Cats instances
so core can use them without changing imports. Keep full expression
parsing, CLI arguments, protobuf support, library versions and compiler
hashes in core.

Core already needs Matchless, and Matchless needs these utilities. A
separate `bosatsu-common` would let the build prevent utilities from
importing the AST. It would also add another JVM and JS artifact to test
and publish while leaving the third-party dependencies unchanged. Keep
the utilities independent of `dev.bosatsu.matchless` within the project.
Revisit the split if a third consumer, such as a standalone frontend,
needs names and literals without the optimizer and interpreter.

The following dependencies would block a simple directory move.

* `Identifier` imports `Parser`, `Operators` and `Hashable`. Extract the
  identifier, operator, whitespace, escape and number token parsers used
  by names and literals. Delegate from the existing parser entry points.
  Share the full-consumption helpers and preserve their error output.
  Keep infix parsing in core. Put the three compiler `Hashable` instances
  in the `Hashable` companion in core, giving them access to the same key
  function. Test implicit discovery and unchanged serialized hash inputs.
  Moving `Hashable` itself drags in `Bytes` and ScalaPB.
* `StringUtil` includes interpolation with `Region`. Move the small Cats-based
  `Region` with it. `Edn` needs only the shared string reader from
  `Parser`. Preserve `Lit`'s distinction between bitwise identity and runtime
  matching.
* `PredefImpl` mixes runtime objects and primitive arithmetic. Share its
  integer division, remainder and shifts, Float64 total comparison, decimal
  integer parsing and Unicode scalar operations below core. Keep host I/O
  in core. `ToValue`'s remaining `PredefImpl.Int64Value` dependency is just
  boxed `Long` construction. Share that constructor with the runtime.
* Leave `FromTypedExpr`, `Lowering`, `PatternCompiler`, `ResolvedCons` and
  source-pattern helpers such as `StringMatcher` in core. They produce
  Matchless. Constructor lookup still needs import interfaces and the
  `StrPart` dependency belongs on this side. Move the generic
  `SequencePlan` with Matchless.

### Build and publication

Use `CrossType.Pure`, `commonSettings`, `commonJsSettings` and
`-Yexplicit-nulls` for Matchless. Add it to the root aggregate and make
core depend on it. Keep base's settings unchanged. The
[Predef bootstrap compiler](https://github.com/johnynek/bosatsu/blob/7dfbae842/build.sbt#L625-L665)
compiles core's unmanaged sources separately and generates the snapshot
for **both** platforms. Add `matchlessJVM` to its dependencies in the PR
that moves the shared utilities. Compiling the moved files again as unmanaged
sources would hide missing dependencies.

Keep expansions that read the Predef file in core, covered by
`coreMacroInputDigest`. If a checked name moves, extend the scan roots in
`ReservedNamesTest` and `reservedNamesDigest` together. Update the explicit
JVM, JS and coverage lists in `Ci.bosatsu` and `CodecovMain.bosatsu` and
regenerate `ci.yml` and `codecov_main.yml`. Check the
published dependency graph and run Scaladoc across the aggregate. The
existing [intdecide settings](https://github.com/johnynek/bosatsu/blob/7dfbae842/build.sbt#L576-L598)
document a failure seen when documenting dependent projects in one JVM.

## PR sequence

Land in the following order. Each row is a separate PR and should leave
a compiling tree. Keep changes to semantics separate from file moves.
PR 15 gives a generic AST, reader and traversal inside core. PR 22 gives
an independent artifact for reading and transforming trees. PR 24 adds
the last piece needed to run a standalone program. The final two PRs can
land independently once their common inputs are available.

### Make the existing algorithms parametric

| PR | Change | Acceptance check |
| --- | --- | --- |
| 1 | Characterize the existing boundary. Add fixtures for exact EDN, aliases across versions, interface-only imports, colliding local/global names and each pass configuration. Record representative compile time, allocation and generated output. | Reproduce existing behavior with the external-package tests, interpreter and generators. Keep any new failing case with its fix |
| 2 | Add structural comparison using `Eq`. Fix both comparisons in `toIfElse`, the Python caller, the loop guard and generic diagnostics. | Hostile references with equal IDs merge. Different IDs survive and execute the right branch |
| 3 | Fix operations on existing scope keys in the inliner. Use ordered indices, typed failures and a reference collector using `Order[K]`. | Exercise alias cycles, summary lookup and deterministic publication with hostile scope keys |
| 4 | Fix scope-keyed codegen lookups and diagnostics, including nested keys. Check Python's same-package shortcut against the resolved owner. | Two versions of one package keep distinct values in C, Python and evaluation |
| 5 | Extract dependency-free base utilities and layouts. Keep their tests in core. | Compile base on both platforms and compare dependency classpaths |
| 6 | Extract numeric and Unicode operations behind delegating methods. Reuse them in folding, comparison and Python constant generation. | Check negative division, zero divisors, extreme shifts, NaNs, signed zero and supplementary characters against the runtime |
| 7 | Separate local name analysis and backend naming. Retain a Bosatsu helper for the old all-names query. | Exercise let pushing, beta reduction, shadowing, static captures and macro splices |
| 8 | Introduce primitive classification for comparisons and folding. Classify whole `Global` nodes while the old AST is in use. | Compare the trusted and empty classifiers, including an alias exposed after inlining and an untrusted lookalike |
| 9 | Thread the classifier through loop planning and its callers. Remove `PredefGlobal` from the AST. | Verify counted string loops, unit steps and rejected loop clones |

### Generalize the AST and reader in core

| PR | Change | Acceptance check |
| --- | --- | --- |
| 10 | Introduce the [scoped adapter](#staging-the-source-break). Migrate lowering, compiled definitions, the inliner and namespace types. | Existing loose, library and mixed compilation tests still pass |
| 11 | Adapt evaluation, `InlineProducts`, `SplitProducts` and both emitters. Separate generic callbacks from scoped patterns. | Existing planner tests and generated output agree with PR 1 |
| 12 | Isolate document context, spelling and scoped reading and writing. Accept a callback returning a whole `Global` internally until PR 14. | Indexed origins, EDN round trips, failures and `show` goldens are unchanged |
| 13 | Migrate quotes, splices and scoped fixtures. Keep the payload grammar disabled. | Check macro errors, once-only evaluation and explicit scoped fixture types |
| 14 | Replace the leaf, switch the alias, simplify ordering and resolver arguments, and enable the generic payload codec. Update public API examples and migration notes together. | Both roots round-trip with a non-Bosatsu reader. Check a real library call, `ml` and library macros on both platforms |
| 15 | Add `mapGlobals` and `traverseGlobals` with structural laws. Remove the bespoke reference walk from inlining. | Deep trees, effect order, cheap positions, switch defaults, cursor operands and raw layout metadata survive |

### Decouple optimization from packages

| PR | Change | Acceptance check |
| --- | --- | --- |
| 16 | Add preparation, closure and schedule construction. | Check missing, duplicate, ambiguous and imported declarations, self-references and invalid groups |
| 17 | Adapt loose, library and mixed inputs alongside the namespace APIs. | Check two owners, aliases, shared Predef and interface-only dependencies |
| 18 | Extract one-group optimization and a sequential driver independent of `FromTypedExpr.Compiled` and `Par`. | Compare trees and summaries against the old driver on the same schedule |
| 19 | Switch core to parallel execution of the same group operation. Remove the old implementation after comparison. | Check blocked dependencies, recursion, disabled passes and deterministic results with different pool sizes |

### Publish the target and exercise the boundary

| PR | Change | Acceptance check |
| --- | --- | --- |
| 20 | Extract lexical helpers and relocate compiler hash instances, still inside core. | Parser, identifier, literal, hash and EDN suites pass with unchanged diagnostics and cache keys |
| 21 | Create the Matchless cross-project with just the shared utilities. Wire both core variants and the bootstrap compiler. | Compile cleanly from an empty managed-source directory. Check that base gains no dependencies and Matchless builds without core or proto |
| 22 | Move the sealed family, structural operations, `ExprTraversal`, `ClosureSlots`, comparison types and generic EDN support into Matchless. Keep Bosatsu facades and fixtures in core. | A test in `example.backend` reads and maps a tree with only the Matchless artifact on its project classpath |
| 23 | Move the generic passes, program model, group optimizer and planners. Leave the parallel driver and package scheduling adapter in core. | The independent suite optimizes without a Bosatsu package. Run planner laws and compare both drivers |
| 24 | Move the reference interpreter and value representation, keeping FFI setup in core. Move independent suites and add differential fixtures. | A standalone program parses, links, optimizes and executes with opaque symbols. Core integration still runs the same cases |
| 25 | Feed Python the linked program and its emission description. | Preserve module naming, remaps, tests, entry points and library version selection |
| 26 | Feed C the same program with validated native bindings. | Preserve provider checks, generated symbols, direct calls, split returns and the C runtime tests |

Publishing the emitters separately can follow later. A stable whole-program
file format, an untrusted-input verifier and a new tree shaker are separate
decisions. The fragment codec does not by itself encode declarations,
external contracts, entry points or linkage.

### Staging the source break

Before PR 14, put `type Scoped[+K] = K` and a temporary `ScopedGlobal`
constructor and extractor in core. Initially they just use the existing
three fields. Change the Bosatsu side to `Expr[Scoped[K]]` and
`case ScopedGlobal(k, p, b)`. Repeat for predicates, cheap expressions,
lambda summaries and quoted types. Change generic callbacks that need a
reference to take a whole `Global[A]` for now. A shape test can already
use `case _: Global[?]`.

In PR 14 the adapter becomes

```scala
type Scoped[+K] = GlobalRef[K]

object ScopedGlobal {
  def apply[K](k: K, p: PackageName, b: Bindable): Global[Scoped[K]] =
    Global(GlobalRef(k, p, b))

  def unapply[K](g: Global[Scoped[K]]): (K, PackageName, Bindable) =
    (g.ref.from, g.ref.pack, g.ref.name)
}
```

This extractor is total only for the scoped type. Generic passes can now
match `Global(ref)` and pass `ref` to their callbacks. Remove the temporary
alias and extractor as the adapters settle. Keep `ScopedExpr[K]` and
`ScopedBool[K]` as conveniences. No cast or runtime test of `K` is needed.

Audit `FromTypedExpr.Compiled`, `GlobalInlining`, `CompilationNamespace`,
`MixedCompilationSource`, both evaluators, `Output.ShowValue.MatchlessPackage`,
`ShowSupport`, `ShowEdn`, the C expression cache, Python and the interpolator
splice types. Check explicit `Expr[Unit]` and `Expr[LibraryScope]` annotations
even where no constructor is visible. Use the fully qualified symbol in
searches to distinguish Matchless from the source AST and Scala quotes.

This changes the public constructor, pattern arity and macro result types.
An overloaded `apply` cannot preserve old patterns. Document a source and
binary break, rebuild downstream macros and consumers, and keep the
Bosatsu **text** format compatible.

## Verification

Two isolated Scala 3.8.2 probes checked the migration assumptions. The
same nested `App(ScopedGlobal(...), ...)` pattern compiled with both
definitions of `Scoped`. A reduced copy of the switch lowering code called
host `equals` on fresh symbols for each of the arm ID sequences `1111`,
`1234`, `1212` and `1122`. Using the supplied equality in both branch
comparisons preserved the expected result for every tag. These probes used
stand-ins for surrounding types. Keep the following checks in the real
implementation PRs.

* **Parametricity.** Use a private reference class whose host `equals`,
  `hashCode` and `toString` throw. Compare fresh instances by numeric ID
  through Cats. Give distinct IDs the same `Show` output. Repeat with
  `GlobalRef` wrapping hostile scopes. Exercise lookup, alias cycles, branch
  merging, cleanup, scheduling, codegen caches and failing diagnostics.
  Test hash collisions if using hash indices. Assert with `eqv` or a
  concrete projection so the test harness never compares or prints generic
  trees itself. Separately compile a reader, a map and a fragment interpreter
  with no equality, order, hash or display instance.
* **Independent consumer.** In `example.backend`, use an opaque symbol type.
  Decode `((global 17) 41)` as the body of symbol 3. Declare 17 as a unary
  external and 3 as the only root. Resolve by identity, optimize with
  `Intrinsics.none`, close and bind 17 to integer successor. Expect 42
  before and after optimization. Reject a malformed payload during decoding,
  an undeclared 17 during preparation, an import at closure and an unbound
  external before execution. Run on JVM and JS without core on either the
  compile or test classpath.
* **Compatibility.** Keep the existing external-package syntax and planning
  tests in core while they use Bosatsu fixtures. Compare canonical EDN,
  optimized trees, evaluated results and generated C and Python with the
  PR 1 baseline. Measure the extra allocation per `GlobalRef` and ordered
  index costs on the same corpus. Investigate regressions before removing
  the old driver. Any interning must preserve occurrence spelling and origin.

Follow [coding_style.md](../../coding_style.md) for each implementation PR.
Start with `sbt "coreJVM/test:compile"` and focused `testOnly` runs such as

```sh
sbt "coreJVM/testOnly dev.bosatsu.matchless.MatchlessEdnTest example.backend.MatchlessSyntaxPublicApiTest example.backend.MatchlessPlanningPublicApiTest"
```

Run `sbt "intdecideJVM/test; coreJVM/test; cli/test"` before review.
Use `sbt "coverage; clean; intdecideJVM/test; coreJVM/test; cli/test; coverageReport"`
for coverage. Add `matchlessJVM/test` to both commands in PR 21 and run
`matchlessJS/test` alongside the existing JS suites. Target at least 95%
overall coverage and ideally 100% on changed lines. Run `./test_cli.sh`
for CLI changes, `sbt "doc; paradox"` for documentation generation changes,
and the full CI matrix for C, Python, Node or runtime changes.
