# A standalone Matchless library for the JVM and Scala.js

**Proposal.** A Scala backend should be able to depend on `compiler-matchless`,
read a format 1 bundle, assign its own symbols and emit code without loading
the Bosatsu frontend. An interpreter should be able to link the same program
against a host's externals and run its tests. A compiler client should be
able to supply that program directly in memory.

Keep `Global(from, pack, name)` in the tree. Give the backend a separate
index from each reference to the address it denotes. This lets us publish
the library without changing the AST, the macros or the bundle format.

The [EDN grammar](matchless-edn.md) defines tree syntax.
[Matchless execution semantics](https://github.com/johnynek/bosatsu/blob/7e94f7798781e77991228d92e0d1a5ff5237578d/docs/design/matchless-semantics.md)
in [#2867](https://github.com/johnynek/bosatsu/pull/2867) defines the
contract for emitted programs. The [embedding design](matchless-bundle-for-embedding.md)
describes the producer and host libraries. This proposal covers the Scala
API, its dependencies and the conditions for extracting the optimizer.

## Two ways to supply a program

A backend should be able to inspect the same ordered definitions, roots,
external declarations and reference targets by either route.

```text
format 1 EDN ── read ───────────────────────────┐
                                                ├── check ──► Program ──► emit code
producer IR ── optional optimization ── select ─┘                │
                                                                 └── link host ──► Instance
```

The pass lists in a bundle record work already done. Read every serialized
definition, including untaken arms. Never rerun passes, prune the input,
repeat subtype search or repair binders while loading a bundle. A code
generator can inspect external requirements without loading implementations.
An interpreter binds them before execution.

For Bosatsu source, keep type checking, interface-only imports, discovery of
mains and tests, native provider validation and package scheduling in core.
Continue to prune typed inputs and use
[`TreeShake.reachable`](../../core/src/main/scala/dev/bosatsu/matchless/TreeShake.scala)
on optimized bodies. Preserve origins needed only by an inlined reference
or a selected runner type. Inspection with `show` can still include open
or unused definitions. A build with an unsatisfied reachable import cannot
produce a complete program.

## Keep the writing origin and the resolved address

The [current leaf](../../core/src/main/scala/dev/bosatsu/matchless/Expr.scala)
`Global[K](from: K, pack: PackageName, name: Name)` records where the
reference was written. `Address[K]` records where the binding is defined.
These proposed signatures show what a backend receives.

```scala
final case class Address[K](owner: K, pack: PackageName, name: Name)

sealed trait CheckedDefinition[K] {
  def body: Expr[K]
}

enum Declaration[K] {
  case Defined(address: Address[K], definition: CheckedDefinition[K])
  case External(address: Address[K], arity: Arity)
}

sealed trait Program[K] {
  def origins: Vector[OriginInfo[K]]
  def declarations: Vector[Declaration[K]]
  def tests: Vector[TestEntry[K]]
  def mains: Vector[MainEntry[K]]
  def target(ref: Global[K]): Option[Address[K]]
  def link(host: Host[K]): ValidatedNec[LinkError[K], Instance[K]]
}
```

Both input paths use the same checked constructors. The reader supplies
the origin keys and dependency maps from the file. The compiler adapter
supplies the equivalent information from
[`CompilationNamespace`](../../core/src/main/scala/dev/bosatsu/codegen/CompilationNamespace.scala)
before serialization. Every global in the program has a target. A query
about an unrelated reference may return `None`.

Preserve the order of each entry vector. Each test carries its selected
runner type. A main may omit it. Keep the type as EDN and resolve each
type constant's package from the entry's origin. A host can dispatch on
the recorded type and providers without a type checker.

A reference and an address have different jobs. Suppose X and Z both use
version 1 of Math and Y uses version 2. After inlining into Y, one body
can contain all three references.

| Global as written | Resolved address | Backend symbol |
| --- | --- | --- |
| `Global(X, Math, f)` | `Address(MathV1, Math, f)` | 17 |
| `Global(Y, Math, f)` | `Address(MathV2, Math, f)` | 18 |
| `Global(Z, Math, f)` | `Address(MathV1, Math, f)` | 17 |

Resolve from each occurrence's writing origin with exactly one lookup in
its `:deps` map. An absent package mapping selects the writing origin.
A missing origin or address is an error. The explicit-input origin `nil`
is a real key. Neither `:imports` nor `:exported-values` supplies a binding.
A root already gives an address. Never resolve an address a second time.
Keep the body intact for `show`, including the definition's own
`with-origins` table in first-occurrence field order. A backend can assign
one symbol per address in declaration order. X and Z share one lazy
initializer per instance, and the two versions remain distinct.

The wire reader compares origin keys structurally. For an in-memory
namespace, derive the address order from the namespace's `keyOrder`, then
the package and name orders. Use it for lookup and equality, including
inside composite keys. Use a coherent `Hash[K]` for hashed indices and
`Show[K]` for diagnostics. A reader can intern structural EDN origin keys
to small indices while retaining the original keys.

## What each check establishes

| Input or result | Guarantee |
| --- | --- |
| A raw `Expr` or `BoolExpr` | A fragment can be open, contain shadowing or reproduce an intermediate rewrite. Syntax and macro tests keep this capability. |
| A `CheckedDefinition` | Local binders are unique and lexically scoped. Captures and slots are valid. Layouts, tag ranges, field bounds and statically apparent arities have been checked. |
| A `Program` | Addresses are unique. Origin dependencies point backwards. References resolve to earlier declarations or self, and all roots exist. |
| An `Instance` | Linking supplied the declared externals at the correct arities and the requested runners. Each definition has one shared lazy value. |

Use [`Binders.validate`](../../core/src/main/scala/dev/bosatsu/matchless/Binders.scala)
for the scope checks on complete definitions. Check layouts and arities
separately. Reject unknown instructions, duplicate fields and unsupported
formats. Skip unknown metadata. Keep compiler diagnostics distinct from
input errors. Report the origin, package, definition and offending position
when known. A rewrite returns a raw tree until it reestablishes the checks.

These checks do not prove dynamic safety. In particular, a cell must be
initialized on every path to a read, including a zero-trip loop exit. A
projection must see the required tag. A cursor must belong to its subject.
Keep those obligations explicit for producers. A future control-flow
checker can establish more of them without changing the format. A valid
bundle confers no permission to run arbitrary host operations.

## Names and equality

* Lower `Identifier.Bindable` once at the source boundary. The target uses
  [`matchless.Name`](../../core/src/main/scala/dev/bosatsu/matchless/Name.scala)
  and compares its literal text. The operator `+` becomes `op__plus`. A user
  value named `op__plus` becomes `q__op____plus`. Read both keys verbatim.
  Never decode and re-encode a fresh local. Keep source spelling conveniences
  in the standalone fragment reader. Preserve canonical EDN output and its
  existing JSON projection.
* Each named binder occurs once per complete definition, including siblings
  and nested functions. Immutable and mutable anonymous binders share one
  signed 64-bit ID supply. Uses retain their kind. Slots belong to a single
  closure. Allocate storage by the binders encountered, since IDs may be
  sparse. Captures read the enclosing frame by value, and each call has a
  fresh frame. A sibling's local remains out of scope.

| Question | Comparison |
| --- | --- |
| Did a tree round-trip exactly? | Use structural comparison. Preserve keys, IDs, literal bits, layouts and writing origins. |
| Did a rewrite only rename bound variables? | Use [`Alpha.eqv`](../../core/src/main/scala/dev/bosatsu/matchless/Alpha.scala). Free references, slots and globals keep their identities. Use the matching alpha hash for caches. |
| Should two reads share an initializer? | Compare resolved addresses. The X and Z references above share an address even though they differ under alpha-equivalence. |
| Do two runtime values compare equal? | Use the comparison domain. The two floating-point zeros compare equal at run time and retain distinct bits in a round trip. |

For example, a backend can share compiled code for alpha-equivalent
functions. Each closure must still store its own captured values, even
when the same binder supplies a different value on each loop iteration.

## What belongs in the standalone library

Start with the behavior exercised by the
[JVM test host in #2867](https://github.com/johnynek/bosatsu/blob/7e94f7798781e77991228d92e0d1a5ff5237578d/cli/src/test/scala/dev/bosatsu/matchless/BundleReader.scala).
Extract its checks into ordinary functions that return typed errors. Keep
the independent EDN check, comparison with direct evaluation and `show`
parity in the test suite. Keep MUnit and the compiler's `Type` out of the
production API.

Reuse [`ToValue`](../../core/src/main/scala/dev/bosatsu/matchless/ToValue.scala)
and `Value`. Resolve a global to the shared computation for its address.
Check arity even for externals mentioned only in unchosen branches. Model
arity zero as a value and positive arity as a function taking exactly that
many arguments. A host may choose different implementations by provider.
Keep `Prog`, I/O and platform services in host adapters. Forcing a global
can yield a suspended computation. Only the runner executes its effects.

Add one Scala 3 JVM/Scala.js cross-project, `bosatsu-matchless` (module
`compiler-matchless`). Start with the IR, names, layout and literal support,
structural operations, binders, alpha-equivalence, EDN, program checks,
`Value` and the evaluator. Keep `bosatsu-base` free of new dependencies.
Wire the JVM project into the Predef bootstrap as well as the normal
cross-build. Verify the published dependency graph with a separate consumer.

Several dependencies need attention before the split.

* Split verbatim key parsing and freshening from `Name.fromBindable` and
  `Name.decode`. Move source compatibility and generated source-name
  helpers behind core adapters. Keep the public macro conveniences in core.
* Separate the package path value and parser from CLI, JSON and compiler
  hashing instances. Share the token parsers used by literals, package paths
  and EDN. Keep library-version parsing and the compiler's origin codecs
  in core. A wire reader can use structural EDN keys.
* Separate comparison domains from recognition of Bosatsu builtins. Share
  pure numeric and Unicode behavior with the evaluator. Decoding a name
  gives no authority to fold a call. Keep the solver-dependent loop
  planner out of the initial runtime dependency graph.
* Move the local binding type and its conversion to a reference out of
  `SplitProducts`. The scope checker uses them but has no need for the
  product optimization. Keep the stack-safe traversal and closure slot
  operations with the IR.

## Producer API and optimizations

Follow [lowering](https://github.com/johnynek/bosatsu/pull/2851) and call
`Binders.uniquify` once when constructing a definition with shadowing.
Follow [global inlining](https://github.com/johnynek/bosatsu/pull/2853) and
[condition simplification](https://github.com/johnynek/bosatsu/pull/2857)
when copying code. Reserve the entire destination and thread one supply
through all copies in that rewrite, including sibling branches. Preserve
existing IDs when possible. Use alpha-equivalence for cleanup convergence
and structural ordering for deterministic tie breaks. Keep binder validation
in pass tests.

If producers need the optimizer independently, expose it as an explicit
operation on input definitions. Keep group scheduling separate from bundle
order. A producer can have interface-only imports while optimizing. Every
reference reachable from the selected roots in the final bodies needs an
implementation or external declaration.

Preserve the order of work in
[`GlobalInlining`](../../core/src/main/scala/dev/bosatsu/matchless/GlobalInlining.scala).
Run local cleanup first. Start each group in a layer with the same summary
snapshot. Keep the per-definition budgets and alias checks. Publish
summaries after post-inlining cleanup and before product expansion and
final closure hoisting. A sequential driver and the compiler's parallel
driver should run the same group operation. Offer an explicit
`Intrinsics.none` option for producers that promise no builtin semantics.
Bosatsu supplies trusted classification through its core adapter.

**The optimizer needs stronger guarantees than the evaluator.**
[`SimplifyKnownConditions`](../../core/src/main/scala/dev/bosatsu/matchless/SimplifyKnownConditions.scala)
assumes ordinary calls are pure and total. For example, it can reduce
`(let [unused (Host/log 1)] 42)` to `42` when the call has no observable
Matchless cell effects. Turning off builtin recognition still permits
this rewrite. Producers using these passes must represent host effects
as values executed by a runner, or otherwise meet the same assumptions.
Programs with arbitrary effectful calls must bypass those passes unless
the optimizer gains explicit effect information.

Test both `Expr` and `BoolExpr` positions. Both can write cells. Require
differential tests for strict operand order and single evaluation, by-value
captures across iterations, writes surviving a failed predicate or a
successful `assert`, and string tests writing only on success. Test that
`case` evaluates the selector once and runs only the chosen arm.
Alpha-equivalence alone cannot justify moving a cell read or projecting
a field above its tag check.

### When to generalize the leaf

A backend that needs its own names for emitted code can use the proposed
address index. A producer that wants to optimize trees containing opaque
symbols directly, without inventing packages, has a stronger requirement.
Use that as the decision point for a second proposal.

For that case consider `Global[A](ref: A)` and
`ScopedExpr[K] = Expr[GlobalRef[K]]`, with
`GlobalRef(from: K, pack: PackageName, name: Name)`. Keep operations
parametric. Mapping requires no equality. Structural and alpha comparisons
use the supplied equality on the whole reference. Deterministic ordering
needs `Order[A]`. Hashing needs a coherent `Hash[A]`. Test identity,
composition, stack safety and constructor field order for
`mapGlobals` and `traverseGlobals` on both roots,
including cheap operands, switch defaults and cursor inputs.

Test the design with an independent producer that constructs the call of
opaque symbol 17 on 41, binds 17 to successor and evaluates to 42 before
and after optimization. Measure allocation and migration costs. In
particular, `Expr[Unit]` would then admit just one global, and the existing
patterns and macro result types would change. Any custom payload codec
would be an explicitly selected fragment API. Keep `(global 17)` outside
format 1.

## Implementation milestones

Start from the existing [switch comparison](https://github.com/johnynek/bosatsu/pull/2754),
[post-optimization reachability](https://github.com/johnynek/bosatsu/pull/2836),
[ordered summary lookups](https://github.com/johnynek/bosatsu/pull/2853),
[stable IDs and alpha comparisons](https://github.com/johnynek/bosatsu/pull/2858)
and [literal keys](https://github.com/johnynek/bosatsu/pull/2865).
Keep their regression tests through the extraction.

1. **Enforce the producer contract.** Coordinate with
   [#2847](https://github.com/johnynek/bosatsu/issues/2847) on validation in
   the shared writer. Preserve output for valid programs. Keep any explicit
   duplicate-binder recovery in the producer. Check Python's same-package
   shortcut against the resolved module and test missing library providers
   without an implicit fallback to the root.
2. **Build the program API in core.** Exercise the format reader and the
   in-memory adapter on the same explicit, library and mixed Bazel builds.
   Compare ordered declarations, entries, exact bodies and resolved targets.
   Check two versions, two aliases, self-reference, empty origins, type-only
   dependencies and missing or forward references in dead arms. Repeat
   in-memory tests with scopes whose host equality, hashing and rendering
   throw. Require the supplied Cats instances to govern those operations.
3. **Link and execute.** Run `matchless-smoke.edn` with an empty external
   table on the JVM and Scala.js. Require all five assertions. On the Linux
   JVM host, run `matchless-conformance.edn` with the matching compiler's
   externals, including `ProgTest`. Run each test once per route. Compare full trees
   with direct evaluation and exact per-package counts with the matching
   `matchless-expected.json`. Keep negative tests for slots, layouts,
   duplicate addresses, unsupported runners and external arity.
4. **Publish the small artifact.** Build and run an external consumer on
   both platforms without core, proto or CLI on the classpath. Recheck
   bootstrap, release packaging, compiler output and evaluator performance.
5. **Extend for other producers as needed.** Gate the optimizer extraction
   and full-reference migration separately. Keep C and Python as compiler
   clients until a consumer needs separate artifacts. C provider checks
   still require source types and their resolved owners before erasure.
   Format 1 external arity alone cannot establish native ABI compatibility.
