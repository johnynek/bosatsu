# Matchless EDN for `show` and Scala tests

**Status** The EDN codec, round-trip laws, `show` integration and Scala 3 test
macros are implemented. This extends [the Matchless show design](2274-add-matchless-support-to-show.md).

Give Matchless one textual syntax for inspecting a compiler pass, writing a test,
and reading a failed assertion. A developer should be able to copy the third
element of a `(def name body)` from `show --ir matchless` directly into a
Scala string literal. The macro should reconstruct the tree the pass produced,
including any redundant work that motivated the test.

[Round-trip contract](#what-round-trips) · [Syntax](#syntax) ·
[Binding rules](#how-the-decoder-chooses-a-node) · [Show integration](#integration-and-compatibility) ·
[Scala 3 macro](#scala-3-macro) · [Verification](#verification)

## A regression test from compiler output

Consider the let-sinking test in [MatchlessTest.scala](../../core/src/test/scala/dev/bosatsu/matchless/MatchlessTest.scala).
The expensive call only belongs on the true branch. The input and expected
output show exactly where the binding moves.

```scala
import dev.bosatsu.matchless.Syntax.*
import dev.bosatsu.matchless.MatchlessEdnLaws.assertExpr
import dev.bosatsu.matchless.{LocalPassOptions, PostLoweringCleanup}

val input = ml("""
  (let [delayed (expensive 1)]
    (if flag (consume delayed) 0))
""")

val expected = ml("""
  (if flag
    (let [delayed (expensive 1)]
      (consume delayed))
    0)
""")

val actual = PostLoweringCleanup.postLoweringCleanup(input, LocalPassOptions.Default)
assertExpr(actual, expected)
```

`assertExpr` checks the AST structurally and prints both sides of a failure
with the same printer as `show`. Keep pattern
matches for tests that intentionally ignore details such as fresh binder names,
and Scala builders for generated or very deep inputs.

## What round-trips

For **every valid tree**, decoding at the same root must recover every
constructor and field. When `A` has a lossless EDN representation, the two
laws apply to the text alone. Otherwise the text travels with its origin
values as described below. Equality includes each global's exact origin.

```text
Expr[A]      parseExpr[A](renderExpr(e, width))  = Right(e)
BoolExpr[A]  parseBool[A](renderBool(b, width))  = Right(b)
```

No cleanup, alpha-renaming, substitution of origins or comparison by evaluation
is allowed on either side. Object sharing and input whitespace are immaterial.
The domain includes open fragments and redundant nodes used as optimizer
inputs. Respect [Matchless](../../core/src/main/scala/dev/bosatsu/matchless/Expr.scala)
constructor invariants, valid identifiers, package paths and literals. Do not
require that a compiler pass happens to produce a particular shape.

### Preserving every global origin

`Global(from, pack, name)` is the only node storing an `A`. Replacing each
`from` with one caller-supplied value would collapse two references to the same
name in different library versions. Make the origin part of the encoding.

```clojure
(with-origins [["math" "1.0.0"] ["math" "2.0.0"]]
  (fn [x]
    [(Math.Core/f x) ((at 1 Math.Core/f) x)]))
```

- **Unit.** Bare globals carry `()`. A tree without globals needs no origin data.
- **Other origin types.** Use a round-tripping `EdnCodec[A]` for the entries
  in an ordered table at the root of each expression or predicate. Visit
  globals in AST field order before applying any shorthand. Assign indices
  on first occurrence, sharing only identical encoded values. Use the
  stack-safe `Hash[Edn]` for both hashing and equality, since an origin can
  itself encode a deep tree. Index zero is the default within the wrapper.
  `(at i g)` selects the entry for one global
  `g`, which may use either global spelling. It remains a cheap expression.
  Require a nonempty table, check bounds and reject non-global targets.
  Reject a missing table for non-Unit globals and reject nested tables.
  Neither form adds a Matchless node. Copy the whole wrapper with the body.
- **Opaque runtime values.** An arbitrary Scala value need not have a textual
  representation. Also expose the same indexed body paired with a `Vector[A]`
  supplied out of band. Use one slot per occurrence if no equality is available.
  Round-trip the pair and require the same tree. Never stringify a scope or
  silently discard it. Self-contained text requires a lossless codec for `A`.

The convenient `matchless(from)` and `matchlessBool(from)` readers supply one
external origin for unwrapped input. Reject embedded tables and explicit
indices in these readers. The exact encoder never assumes a single origin.

## Syntax

Use the existing Scala [EDN parser](../../core/src/main/scala/dev/bosatsu/edn/Edn.scala).
Follow [Clojure's binding and function forms](https://clojure.org/reference/special_forms)
and [control flow conventions](https://clojure.org/guides/learn/flow) within the
[EDN subset](https://github.com/edn-format/edn#built-in-elements) the parser can
read. These forms describe Matchless data. Reading them never invokes Clojure,
resolves a namespace or executes a macro. Accept whitespace around a single
complete form, including the blank lines in Scala triple-quoted strings.

### How the decoder chooses a node

Start with the root requested by the caller. `ml`, `mlLibrary` and `matchless`
expect an `Expr`. Their `Bool` counterparts expect a `BoolExpr`. A `show`
definition contains an `Expr`. Each form specifies the kind of each child.
The decoder never guesses from a binder's name, its value or the last token.

```clojure
(if (let [x (parse raw)
          y x]
      (= y 1))
  (let [x 2
        y (consume x)]
    y)
  0)
```

The condition requires a predicate, so the first vector produces **two nested
`LetBool` nodes** ending in `Compare`. The true branch requires an expression,
so the second produces **two nested `Let` nodes** ending in `Local(y)`. In both
vectors each initializer is an ordinary `Expr`. The second initializer can use
the first binding. A `LetBool` binds a value and continues with a predicate.

| Expected kind of the whole form | `(let [x e1 y e2] body)` | `(let-mut [!0 !1] body)` | `true` |
| --- | --- | --- | --- |
| `Expr` | `Let(x, e1, Let(y, e2, body))` | `LetMut(!0, LetMut(!1, body))` | `TrueExpr` |
| `BoolExpr` | `LetBool(x, e1, LetBool(y, e2, body))` | `LetMutBool(!0, LetMutBool(!1, body))` | `TrueConst` |

The table abbreviates binder wrappers. The body inherits the expected kind
through **every** binding. For example, in predicate position
`(let [x (let [z 1] z)] (= x 1))` has an outer `LetBool` and an inner `Let`.
Even `(let [x 1] true)` has a unique decoding once the caller supplies the root.
When saving a standalone fragment, retain its root kind. `with-origins` passes
that kind straight through to its body.

In the remaining tables, `e` means `Expr`, `b` means `BoolExpr`, `c` requires a
`CheapExpr`, `l` is a `Lit`, and `fam` is the vector of constructor arities in tag
order. Tags, slots and indices are zero-based. A cheap position rejects both
kinds of let. It cannot introduce a temporary to make an operand cheap.

### References and binders

| Spelling | Meaning |
| --- | --- |
| `x`, `+` | A local name or operator in expression position, the bindable itself in a binder position |
| `%12`, `!12`, `slot-2` | `LocalAnon(12L)`, `LocalAnonMut(12L)`, `ClosureSlot(2)` |
| `_bsts_apply_0` | An `Identifier.Synthetic` or a reference to it |
| `Bosatsu.Predef/add` | `Global(from, PackageName.parts("Bosatsu", "Predef"), Name("add"))` |
| `(global "Bosatsu/Predef" (operator "/"))` | Explicit global with a quoted package path and bindable |
| `(name "true")`, `(backtick "x y")`, `(operator "^")`, `(synthetic "_x")` | Explicit `Bindable` variants carrying their exact stored text |

**Qualified symbols.** Write `(Bosatsu.Predef/add x y)` for a global call.
Join package parts with dots to the left of the single slash allowed in an
[EDN symbol](https://github.com/edn-format/edn#symbols). Split there and validate
the restored path with `PackageName.parser`. Each package component starts with
an uppercase letter and contains no dot. This leaves lowercase namespaces such
as `int` and `nat` for built-ins. No import lookup or alias expansion is involved.
Keep `(global "A/B" f)` as the fallback whenever the compact symbol cannot
recover the exact package and bindable. A global can never bind a local.

**Bare names.** Use a conservative subset of reader-safe symbols. Round-trip
names and synthetics through `Identifier.bindableWithSynthetic` and operators
through `Identifier.rawOperator`, consuming the entire token in both cases.
Require the same variant and exact text. Use only ASCII letters, digits and
underscores for bare names and synthetics. For bare operators allow only
`+`, `-`, `*`, `!`, `?`, `$`, `%`, `&`, `=`, `<` and `>` as characters.
Reserve `nil`, `true`, `false`, `_`, qualified symbols and the reference spellings
above. Never rewrite underscores to hyphens or interpret a synthetic containing
a slash as a global. Explicit bindables work in all binding and reference
positions. For example, `"true"` is a string, `true` a boolean and `(name "true")`
a variable. Retain a synthetic's stored leading underscore exactly once.

A let binder is a bindable (`Right`) or `%n` (`Left`). Only `!n` binds a mutable
cell. IDs are signed `Long` values and slots are `Int` values. Preserve IDs,
gaps, free references and shadowing, even in fragments.

**Compiler-produced locals.** Within each lowered definition, every named
local and all its references use one bare symbol. A bundle reader can use
the symbol text directly as a key, or the corresponding JSON string.
For example, a parameter `x` referenced with backticks still prints as `x`
at both sites. Globals, exports and external declarations retain their
original identifiers.

Lowering encodes each source identity once. Ordinary names such as
`two_words` and `op_plus` stay unchanged. Operators use `op__` and readable
character names, so `+` becomes `op__plus`. Other names needing an escape use
`q__` for user names or `__` for synthetics, with the compiler's reversible
`Idents.escape` encoding. A quoted `two words` becomes `q__two_W_words`.
Source names starting with a reserved prefix also escape, so a parameter
literally named `op__plus` becomes `q__op____plus` and stays distinct from `+`.

Decoding an encoded name recovers its Bosatsu identity, including the
distinction between synthetic and user names. Equivalent source spellings
share a key. Shadowing and inlining can still require fresh suffixes after
encoding. Those suffixes are local to the definition and do not record
source provenance. Readers can compare final keys directly without decoding.

### Literals and constructors

| Spelling | Meaning |
| --- | --- |
| `42`, `-7`, `9223372036854775808N` | `Literal(Lit.Integer(...))`. Print `N` outside the signed 64-bit range |
| `"hello"`, `\a`, `\space`, `\u03bb`, `(char "😀")` | `Literal` of `Lit.Str` or `Lit.Chr` |
| `-0.0`, `1.25E-7`, `(f64-bits "7ff8000000000001")` | `Literal(Lit.Float64(...))` with exact bits |
| `(i64 42)` | `Literal(Lit.Int64(42L))` |
| `true`, `false`, `nil` | `MakeEnum(1, 0, List(0, 0))`, `MakeEnum(0, 0, List(0, 0))`, `MakeStruct(0)` |
| `[a b]` | `App(MakeStruct(2), ...)`, the two-field product |
| `(enum 1 [0 2] x xs)`, `(enum 0 [0 2])` | Saturated enum application or the nullary constructor itself |
| `(make-struct n)`, `(make-enum tag fam)` | Constructor values. The enum's arity is the entry at `tag` in `fam`. |
| `nat/zero`, `nat/succ`, `(nat/prev e)` | `ZeroNat`, `SuccNat`, `PrevNat(e)` |

The Scala reader returns number and character tokens as `ESymbol`. Recognize
them before names. Accept EDN decimal integers and range-check fixed-width
fields. A decimal point or exponent indicates a Float64. Use an EDN decimal
only when parsing it reproduces the same bits. Print infinities and NaNs as
`f64-bits` with 16 lowercase hex digits. [Lit.eqLit](../../core/src/main/scala/dev/bosatsu/Lit.scala)
distinguishes signed zeros and NaN payloads.

For characters use a backslash followed by an ASCII letter or digit, one of
`\space`, `\tab`, `\newline`, `\return`, or a four-digit `\u` escape for other
non-surrogate BMP characters. This keeps delimiters such as `)` out of the
token. The explicit `char` form accepts exactly one Unicode scalar and covers
supplementary characters.

In expression position a vector of two or more fields constructs a struct.
Reject singleton vectors because unary structs are erased. Use `nil` for Unit.
Lists and options keep their actual enum families, including the empty list
and None. Reject `[]` as an expression. Vectors in parameter, binding, capture
and arity positions get their meaning from the parent. Thus `(let [p [x y]] p)`
binds one pair. Use `enum` only when the family's arity for that tag equals the
field count. Prefer boolean literals for the exact boolean shapes. Preserve
partial and over-applied constructors with explicit constructors and calls.

### Inferring enum sizes

The family vector stores the arity of each tag. For example, `(make-enum 1 [0 2])`
is a two-argument constructor, `(enum 1 [0 2] x xs)` applies it, and
`(get-enum v 1 0 [0 2])` reads its first field. The reader looks up the same
entry for `(variant? v 1 [0 2])`. Struct projections still need an explicit
size because they carry no family.

Both `variant?` and `variant-set?` test membership in a nonempty list of tags.
Every tag must index the family when the size is omitted. The family gives
each tag its own arity. A mixed set such as `(variant-set? v [0 1] [0 2])`
has no common size. An explicit size of zero on this set survives printing.

All four forms also accept an explicit size immediately before the family.
The printer uses it only when inference would lose information. For example,
`(variant? v 1 0 [0 2])` preserves a tag-only check on a two-field variant.
This also lets optimizer tests represent inconsistent metadata such as
`(make-enum 1 0 [0 1])`. A redundant explicit size disappears on printing.

### Expressions

| Spelling | Meaning |
| --- | --- |
| `(f x y)`, `(Test/f x)`, `((fn [x] x) y)` | `App` of any expression to one or more arguments |
| `(app fn x)` | Explicit call of a local named `fn` |
| `(fn [x y] e)`, `(fn self [x] (self x))` | `Lambda` with nonempty bindable parameters and an optional recursive name |
| `(fn [x] {:captures [k]} (slot-0 x))` | `Lambda` with explicit, ordered captures |
| `(let [x e] body)`, `(let [%0 e1 y e2] body)` | One or more sequential `Let` nodes |
| `(let-mut [!0 !1] body)` | Two nested `LetMut` nodes with uninitialized cells |
| `(if b yes no)`, `(when b yes)`, `(when-not b no)` | `If`. The omitted branch in a `when` form is exactly `nil` |
| `(cond b1 e1 b2 e2 :else e3)` | `If(b1, e1, If(b2, e2, e3))` |
| `(case (tag c fam) 0 e1 1 e2 fallback)` | `SwitchVariant` with an optional trailing default |
| `(get-struct c index size)`, `(get-enum c tag index fam)` | `GetStructElement` and `GetEnumElement`. Keep the full family vector because the backend uses it to determine the enum layout. |
| `str/zero` | `CursorZero`, the start of any string |
| `(str/slice s start end)` | `StringSlice` over a half-open range, with `nil` for the subject end |
| `(do (set! !0 e) body)` | `Always(SetMut(!0, e), body)` |
| `(do (assert b) body)` | `Always(b, body)` for any predicate |
| `(do (while b effect) !0)` | `WhileExpr(b, effect, !0)` |

**Calls and functions.** Require at least one argument per application.
Dispatch reserved heads before ordinary calls. A malformed reserved form fails.
In `(app fn x)` the callee `fn` is read as
an expression, so it cannot start a lambda. Print `app` only when needed for
this distinction, including a call of `app` itself. Reserve `at`, `tag`,
`while` and `assert` as heads even outside their permitted contexts. Local
calls use `(app at i x)`, for example. Preserve `((f x) y)` as two calls.
The optional name before the parameter vector sets `recursiveName`,
even when unused. The optional map after the vector takes only `:captures`.
Omit it for an empty list. Require exactly one body. Never infer captures or
rewrite calls to `recur`. Preserve the names of all arguments and slots.

**Captures.** The reader accepts expressions in the capture vector. A
`Lambda` stores only immutable locals, enclosing closure slots, globals and
literals. For every other operand the reader inserts a fresh `let` binding
at the point of closure creation, in vector order. For example, the printer
renders `(fn [x] {:captures [!0]} slot-0)` as
`(let [%0 !0] (fn [x] {:captures [%0]} slot-0))`. Later writes to `!0`
leave the captured value unchanged.

**Bindings.** Always print a vector, including for a single binding. Group
maximal runs of the same kind. Require nonempty vectors, complete pairs for
`let` and one cell per entry for `let-mut`. Expand from right to left, retaining
the left-to-right visibility of earlier bindings. Keep mutable allocation
separate from initialization so the position of each write remains observable.

**Branches.** Print `cond` for at least two `If` nodes along the else branch.
Require a final `:else` and keep any nested then branch intact. For a single
`If` prefer `when` when the else branch is Unit, then `when-not` when the then
branch is Unit, otherwise `if`. Both `when` forms take exactly one body.
`case` always denotes a real switch. Its selector `(tag c fam)` records the
cheap scrutinee and complete family. Read pairs of integer tag and expression,
with a final unpaired expression indicating a default. Require at least two
distinct in-range tags, preserve their order and distinguish an absent default
from an explicit `nil`.

```clojure
(fn dispatch [x] {:captures [k]}
  (case (tag x [0 0 2 0])
    0 nil
    2 (let [%0 (get-enum x 2 0 [0 0 2 0])
            %1 (get-enum x 2 1 [0 0 2 0])]
        (slot-0 [%1 %0]))
    (dispatch Test/fallback)))
```

**Effects.** In `do`, read the last form as the result expression. If the
penultimate form is `(while b effect)`, consume it and the final cell together
as a single `WhileExpr`. Each remaining prefix must be a `set!` or `assert`
step. Fold those steps from right to left into nested `Always` nodes. Require
at least one step or a loop. `assert` marks the IR's guarantee that the
predicate succeeds. It never inserts a new runtime check. Use `set!` directly
for a single write. Keep a compound predicate under one `assert` so an
`And` of writes cannot become a chain of `Always` nodes. Print a maximal chain
of `Always` nodes and any terminal loop in one `do`.

```clojure
(let-mut [!0 !1]
  (do (set! !0 xs)
      (set! !1 nil)
      (while (variant? !0 1 [0 2])
        (do (set! !1 (get-enum !0 1 0 [0 2]))
            (set! !0 (get-enum !0 1 1 [0 2]))
            nil))
      !1))
```

The `tag` selector, `assert` step and `while` step have meaning only in their
specified positions. A local call that would collide with a step uses `app`.
In particular, `(do (while b effect) !1)` returns the explicit cell. There is
no hidden loop variable or synthesized result.

### Predicates

The tests of `if`, `when`, `when-not`, `cond` and `while`, the argument of
`assert`, and all operands of `and` require predicates. The value stored by
`set!` and the initializer of every `let` require expressions.

| Spelling | Meaning |
| --- | --- |
| `true` | `TrueConst`. There is no `FalseConst` |
| `(= c l)`, `(not= c l)`, `(< c l)`, `(<= c l)`, `(> c l)`, `(>= c l)` | `Compare` in the domain of literal `l` with `Eq`, `Ne`, `Lt`, `Lte`, `Gt`, `Gte` respectively |
| `(int/< x y)`, `(i64/not= x y)`, `(f64/<= x y)`, `(str/> x y)`, `(char/= x y)` | `Compare(domain, x, rel, y)`. Each namespace supports all six relations on two cheap operands |
| `(nat/zero? c)`, `(nat/succ? c)` | `EqualsNat` with the corresponding `DataRepr.Nat` |
| `(and b1 b2 b3)` | `And(b1, And(b2, b3))` |
| `(true? c)`, `(false? c)` | `CheckVariantSet.one(c, tag, List(0, 0))` for tag 1 and 0 respectively |
| `(variant? c tag fam)` | `CheckVariantSet.one(c, tag, fam)` |
| `(variant-set? c [tag ...] fam)` | `CheckVariantSet` with a nonempty tag vector, including singletons |
| `(str/find? :prefix s i limit "lit" !0 !1)` | `StringFind` anchored at `i`, writing start and end |
| `(str/find? :suffix s i limit "lit" !0 !1)` | `StringFind` anchored at `limit`, writing start and end |
| `(str/find? :anywhere s i limit "lit" !0 !1)` | `StringFind` at the first occurrence in `[i, limit)`, writing start and end |
| `(str/next? :advance s i !0 !1)` | `StringNext`, writing the character at `i` and next cursor |
| `(str/next? :require-end s i !0 !1)` | `StringNext` requiring exactly one remaining code point, with the same outputs |
| `(set! !0 e)` | `SetMut`, which returns true |
| `(let [x e1 y e2] b)`, `(let-mut [!0 !1] b)` | Sequential `LetBool` and `LetMutBool` nodes with a predicate body |

[String cursors](matchless-optimization-tasks.md#string-instructions) are opaque.
The only cursor literal is `str/zero`. A successful `str/find?` or `str/next?`
can also produce cursors for its subject. Use those results only with the
same string. Each backend chooses its own representation. Neither `0` nor
`(i64 0)` is a cursor. A retry loop can initialize its cell with
`(set! !0 str/zero)` and then advance it with `(str/next? :advance s !0 nil !0)`.

`nil` in a destination position discards that output. A `nil` limit means the
end of the subject. Tests write only on success. Two destinations must be
distinct. All three search modes require the literal to fit inside the
supplied range. For example, `(str/find? :anywhere s str/zero nil "foo" nil nil)`
tests containment without keeping either boundary. Subjects and positions
are cheap operands. Modes are keyword literals and needles are EDN strings.

In predicate position a bare reference such as `flag`, `%0`, `!0`, `slot-0` or
`Test/ready` abbreviates `(true? ref)`. This tests the Bosatsu True variant.
There is no general truthiness rule. Print `true?` explicitly for other cheap
operands. `true` itself is always `TrueConst` in this position.

Require at least two operands for `and`. Flatten only the right branch.
`(and (and a b) c)` retains a nested first operand. Preserve sizes even when
zero denotes a tag-only check on a family with payloads. Never sort, merge
or deduplicate tag sets. A singleton set prints as the corresponding single
tag test, including the abbreviations for Boolean values.

An unqualified comparison takes a `Lit` on the right. For example, `(= x 0)`
and `(int/= x 0)` both print as `(= x 0)`. Likewise, `(i64/= x (i64 0))`
prints as `(= x (i64 0))`. Keep the namespace if the right operand cannot
identify the domain or the domain disagrees with the literal. Reject `(= x y)` in predicate position
and suggest a typed comparison.

```clojure
(fn [x y]
  (cond
    (int/< x y) -1
    (int/= x y) 0
    :else 1))
```

## One codec and one layout for tests and show

[dev.bosatsu.matchless.MatchlessEdn](../../core/src/main/scala/dev/bosatsu/matchless/MatchlessEdn.scala)
exposes `exprCodec[A]` and `boolCodec[A]` for the two root kinds, plus
`exprDoc` and `boolDoc` for tests and diagnostics. Both codecs share the
internal [MatchlessEncoder](../../core/src/main/scala/dev/bosatsu/matchless/MatchlessEncoder.scala)
and [MatchlessDecoder](../../core/src/main/scala/dev/bosatsu/matchless/MatchlessDecoder.scala).
The macros use the same grammar. The generic [Edn](../../core/src/main/scala/dev/bosatsu/edn/Edn.scala)
and [EdnCodec](../../core/src/main/scala/dev/bosatsu/edn/EdnCodec.scala) stay in
`dev.bosatsu.edn`.

1. **Read.** Provide `parseExpr[A](text)` and `parseBool[A](text)` for
   runtime callers and the macro. Wrap `Edn.parser` in optional surrounding
   whitespace and keep the parser offset for syntax errors. Call the codec's
   `decode` directly because `EdnCodec.parser` discards the reason for failure.
   Report a path, the expected kind and the offending form. For example,
   `fn.body → if.condition → =.left` expected a cheap expression and found
   `(expensive x)`. The current `Edn` nodes have no source spans, so point
   structural errors at the enclosing literal and include the failing path.
2. **Construct.** Validate arity, operand kinds, numeric bounds and constructor
   preconditions before allocating nodes, including the exclusion of unary
   structs. Use the raw `Let` with its `Either` binder, `App`, `And`, `Always`
   and `Lambda`. The convenience `Let` overloads, `applyArgs`, `&&`, `always` and
   `canonicalLambda` can change the test input. Do no scope checking or evaluation.
3. **Print.** Encode the AST once as compact EDN. Lay out that value with Paiges.
   `EdnCodec.toDoc` delegates to `layout`, which defaults to the generic EDN
   renderer. The Matchless codecs and `show` use the same
   [MatchlessDoc](../../core/src/main/scala/dev/bosatsu/matchless/MatchlessDoc.scala)
   layout and reuse EDN string escaping. Keep a
   short call on one line, indent function bodies, align binding pairs and
   branches, and put each long switch arm on its own line. Width affects only
   whitespace. Preserve the existing stack-safe handling of long binary
   application chains and the bounded-depth fallback in `Edn.toDoc`. Collect
   let, conditional and effect chains iteratively.

### Integration and compatibility

Both CLI entry points already construct `Output.ShowValue.Matchless`. Keep
selection, pass controls, package order, imports, exports and externals in
[ShowEdn](../../core/src/main/scala/dev/bosatsu/tool/ShowEdn.scala). Change
the Matchless encoding in place. There are no downstream consumers requiring
the old forms. Keep typed output unchanged.

```clojure
(package :name "Example"
  :exported-values [choose sum]
  :defs [(def choose
           (fn [flag x y]
             (if flag x y)))
         (def sum
           (fn sum [xs acc]
             (if (variant? xs 1 [0 2])
               (sum (get-enum xs 1 1 [0 2])
                    (Bosatsu.Predef/add acc (get-enum xs 1 0 [0 2])))
               acc)))])
```

1. **Keep a complete expression in every definition.** Use `(def name body)`
   uniformly. A recursive function carries its own name in `fn`, so `defrec`
   is redundant. A `defn` shorthand would force the reader to reconstruct
   the lambda when copying it out. Keep package names in the wrapper quoted.
   Use the same bindable encoding inside definitions and their bodies.
2. **Expose the selected tree.** Remove the presentation-time call to
   `recoverTopLevelLambda` in `encodeMatchlessTopLet`. It can synthesize
   parameters and push applications into branches, hiding the very shape
   under investigation. This changes no compiler pass.
3. **Carry the origin codec.** Each `MatchlessPackage[A]` keeps the definitions,
   their expression codec and the `Eq[A]` used to compare decoded origins.
   This lets the round-trip tests compare every definition even when a report
   contains packages with different scope types.
   [Package maps](../../core/src/main/scala/dev/bosatsu/codegen/CompilationSource.scala)
   and direct lowering use `Unit`. Inlined [libraries](../../core/src/main/scala/dev/bosatsu/library/DecodedLibraryWithDeps.scala)
   use `(Name, Version)`. Encode each as `["name" "version"]`, retaining
   prerelease and build metadata. Include the table in the body itself.
4. **Encode once.** Build one `Edn` value for the whole report. Use
   `MatchlessEdn` for every definition body. `showDoc` lays out that value
   with the expression printer at body positions. `showJson` applies the
   existing `ednToJson` projection to the same value. In particular, a
   qualified global is a symbol in both paths. Keep the projection's
   distinctions between symbols, strings, keywords, lists, vectors and maps.
   The root `show` still carries `:ir`, `:typed-passes`, `:matchless-passes`
   and `:packages`.
5. **Retire the old encoding.** Replace the old Matchless encoder and its
   fixtures together. No compatibility mode, legacy decoder or separate JSON
   grammar is needed. Retain explicit forms only where they carry information
   or escape a collision. Update the [show guide](../src/main/paradox/debugging_with_show.md)
   with an example of copying a definition body into a test.

## Scala 3 macro

[matchless.Syntax](../../core/src/main/scala/dev/bosatsu/matchless/Syntax.scala)
provides compile-time and runtime readers in the main `compiler-core` artifact.
Scala 3 backends can import `dev.bosatsu.matchless.Syntax.*` in their own
tests with just the regular core dependency. The structural comparison
helpers used in this repo's tests stay in test sources.

```scala
inline def matchless[A](from: A)(inline str: String): matchless.Expr[A]
inline def matchlessBool[A](from: A)(inline str: String): matchless.BoolExpr[A]
inline def ml(inline str: String): matchless.Expr[Unit]
inline def mlBool(inline str: String): matchless.BoolExpr[Unit]
inline def mlLibrary(inline str: String): matchless.Expr[(library.Name, library.Version)]
inline def mlLibraryBool(inline str: String): matchless.BoolExpr[(library.Name, library.Version)]
```

`ml` and `mlBool` supply `()` as the origin. The root is part of the API, so
the first two examples use identical text and construct different trees.

```scala
val value = ml"(let [x 1 y x] true)"        // Let → Let → TrueExpr
val pred = mlBool"(let [x 1 y x] true)"     // LetBool → LetBool → TrueConst
val call = matchless(scope)("(Test/f Test/x)") // both globals share scope
```

### Splicing trees

The interpolators accept a whole `Expr[Unit]` or `BoolExpr[Unit]` at each
hole. The surrounding form determines which type belongs there.

```scala
val x = ml"x"
val guard = mlBool"(= $x 0)"
val next = ml"(Demo/step $x)"
val fn = ml"(fn [x] (if $guard nil $next))"
val test = mlBool"(let [y $next] (and $guard (= y 1)))"
```

The decoder checks each position at compile time. For example, `$guard`
can be an `if` condition but cannot be a `let` initializer. A comparison
operand must have a static `CheapExpr[Unit]` type. The `ml` interpolator
retains that type for cheap results such as `x` above. Binders, numeric
fields, string contents and parts of symbols cannot contain splices.

The template reader uses raw string parts so EDN processes backslash escapes
once. The printer uses `slot-1` for a closure slot so a copied reference
works in both `ml"slot-1"` and `ml("slot-1")`. Readers also accept the older
`slot$1` spelling. Scala requires `$$` for a literal dollar sign in an
interpolator, including inside an EDN string.

At expansion time each hole has a fresh symbol and a private origin index.
Only the template decoder recognizes the symbols. Literal globals have no
index, even if their names match a placeholder. The macro binds the supplied
Scala expressions once in source order before constructing the surrounding
tree. Spliced nodes retain their identity and binder names. No subtree is
rendered, reparsed or renamed.

### Runtime input

`tryMl(text)` returns `Try[Expr[Unit]]` and `tryMlBool(text)` returns
`Try[BoolExpr[Unit]]`. Each calls the corresponding `MatchlessEdn` reader.
Invalid input returns a `Failure` containing an `IllegalArgumentException`
with the parser or decoder message. The resulting nodes can be spliced
into a compile-time template.

### Expansion

1. Extract a compile-time string with Scala quotes. Report nonconstant input at
   the argument and suggest the runtime decoder. Multiline examples must work
   without a runtime `stripMargin` call.
2. Run the shared decoder at expansion time. Use `Unit` as a placeholder
   for a supplied runtime origin. For the library macros, decode the embedded
   library table and lift each concrete `(Name, Version)`. Reject a table
   in a Unit or single-origin call with a diagnostic naming the appropriate
   reader. Report failures with `report.errorAndAbort` at the literal. Compile
   time and runtime should give the same reason for rejection.
3. Lift the checked tree to quoted Scala constructor calls. Evaluate the
   ordinary by-value `from` argument once, even if the tree contains zero or
   many globals. Refer to that binding in every emitted `Global`. This requires
   no `ToExpr[A]` or compile-time value for the caller's scope. Split deep
   trees into bounded-depth quotations and emit their local bindings in
   child-first order. A flat `let` or `and` can otherwise exhaust the
   compiler stack during expansion.
4. Emit exact names, package parts, nonempty lists, arbitrary-precision integers
   and raw float bits. Generated code performs no EDN parsing or compiler
   passes. Keep the lifting matches exhaustive so a new node calls attention
   to the encoder and both macro roots.

## Verification

### ScalaCheck laws

Make these executable properties in the core test suite. Run each property
twice, once with a generated `Expr[A]` and once with a generated `BoolExpr[A]`
as the root. Test predicates directly, including ones absent from generated
expression trees. In the laws, `x` is the original input and `C` is its root
codec. Every decode and parse must succeed. A `Left`, exception or discarded
valid input fails the property.

```text
ast        = C.encode(x)
text(w)    = pretty(ast).render(w)
read(s)    = Edn.parseAll(s)
decode(s)  = read(s).flatMap(C.decode)

C.decode(ast)                  == Right(x)
read(text(w))                  == Right(ast)
decode(text(w))                == Right(x)
parseRoot(text(w))             == Right(x)
decode(text(w)).map(C.encode)  == Right(ast)
parseRoot(text(w)).map(renderAt(w)) == Right(text(w))
read(text(w1))                 == read(text(w2))
```

Use [MatchlessTreeDiff](../../core/src/test/scala/dev/bosatsu/matchless/MatchlessTreeDiff.scala)
for tree equality. Its work list checks constructor tags and all fields
independently of the encoder. Compare bindables by variant and text
because `Identifier.equals` can equate different spellings. Compare floats by
raw bits and origins by their exact test values. Compare `Either` sides, order,
multiplicity and `Option` presence. No comparison may call the printer to
decide equality. Include negative controls that change only one field, such
as a capture index, a NaN bit or the second origin of an otherwise identical
global. The comparator must detect each change.

Run the text laws with `Unit`, signed integers and library scopes. Test the
origin codec's own text law first. For an opaque reference type, obtain
`(body, origins) = encodeIndexed(x)`, render and parse the body, then check
`decodeIndexed(parsedBody, origins) == Right(x)` with reference identity
for each origin. Swapping two distinct references with equal fields must
fail this check. Generate distinct and repeated origins for the **same** package
and name, including globals in captures, predicates and initializers. Use
random positive widths plus narrow and wide examples such as 24, 80 and 120.
On failure report the seed, root, width, printed text and first differing path.

**Check for collisions.** For a fixed root and origin codec, changing a field
must change the encoded data. Generate pairs by changing one field while
preserving validity. Assert that their EDN values and rendered strings differ.
Include pairs such as `Name("x")` and `Backticked("x")`, a one-tag set and a
single check, and the same switch with and without an explicit `nil` fallback.
For opaque origins compare the complete pair of body and table. Across roots
the same text is intentional, as the two sequential let examples illustrate.

### Generation and coverage

Share the bounded `genMatchlessExpr` and `genMatchlessBoolExpr` generators from
`MatchlessTest` with the core and CLI suites. They sample lowered programs.
Add mutually recursive generators for `Expr`, `BoolExpr` and `CheapExpr` that
build raw nodes with a decreasing size budget. Generate valid data directly,
including each required operand kind. Preserve invariants while shrinking.

Run a dedicated property per concrete root constructor as well as mixed
recursive runs. Require all 22 expression and 12 predicate constructors, every
comparison relation and each optional field state in deterministic fixtures.
Use ScalaCheck labels to inspect nesting and combination coverage. Include
an exhaustive small domain at bounded depth with small names, IDs, literals
and families. Finite tests cannot prove the laws for arbitrarily large trees.
For each shorthand, document and test its inverse and the condition under
which the encoder chooses it. Keep all AST matches exhaustive so additions
require reviewing both the encoding and the test oracle.

### Integration and regression checks

| Layer | Required check |
| --- | --- |
| Canonical forms | Decode idiomatic forms and explicit escapes against hand-built trees. Check that a second print after canonicalization is stable. Include exact identifier variants because `Identifier.equals` equates some distinct spellings. |
| External reader | Extend [ShowEdnInteropTest](../../cli/src/test/scala/dev/bosatsu/ShowEdnInteropTest.scala) to read expressions, predicates and full Matchless output with `edn-java`. Require exactly one value followed by end of input. Keep this dependency in CLI tests. |
| Show | In [ShowEdnRoundTripTest](../../core/src/test/scala/dev/bosatsu/tool/ShowEdnRoundTripTest.scala), extract every displayed body and compare with the selected tree, including its origins. Include a branch of lambdas that recovery would change. Exercise both CLI entry points and pass toggles in `ToolAndLibCommandTest`. |
| JSON | Parse the rendered JSON and require `jsonToEdn` to recover exactly the EDN parsed from `showDoc` at every tested width. Cover `nil`, numeric tokens, capture maps, vectors, globals and escaped identifiers. |
| Macro | Compare expansions with hand-built trees and runtime decoding. Use a side-effecting origin with zero, one and multiple globals. Follow [CheckedNamesTest](../../core/src/test/scala/dev/bosatsu/CheckedNamesTest.scala) for `typeCheckErrors` on malformed and nonconstant strings. |

Target the boundaries where different trees could accidentally print alike.

- Decode `(let [x 1 y x] true)` at both roots. Check the concrete node at
  each level, including the terminal boolean. Repeat with `let-mut`, a nested
  expression initializer, repeated binders and a predicate in an `if` condition.
- Preserve `(let [x y] x)`, `(do (assert true) x)`, both associations of `and`,
  nested calls, recursion, slots and singleton variant sets. Check `cond`
  against right-nested `If` and `case` against `SwitchVariant` with missing and
  explicit `nil` defaults. Distinguish two `set!` steps from one asserted `and`.
- Check `(app if x)`, `(Test/if x)`, `(global "A/B" (operator "/"))`, mixed-depth
  packages and synthetic names containing slashes. Replace assertions about
  quoted globals with checks for qualified symbols and their decoded packages.
- Exercise strings containing escapes, astral characters, reserved names,
  multi-segment package paths, integers beyond 64 bits, both `Long` bounds,
  positive and negative zero, infinities and multiple NaN bit patterns.
- Reject empty applications and lambdas, odd let vectors, a non-cell loop
  result, non-cheap projections and comparisons, invalid switch cases, extra
  forms, duplicate map keys, unknown capture options, malformed namespaces,
  missing origins, invalid table indices and out-of-range literals. Check the error path.
- Round-trip long let chains and right-deep binary applications, including the
  existing long-list regression sizes. Exercise the entire path through EDN
  text, decoding and structural comparison. Where recursion overflows, use
  an explicit work stack. A printer-only test cannot establish this law.

## Macro checks

[SyntaxTest](../../core/src/test/scala/dev/bosatsu/matchless/SyntaxTest.scala)
checks constructor fidelity, origin evaluation and a library body copied
from `show` on both targets.
[MatchlessSyntaxPublicApiTest](../../core/src/test/scala/example/backend/MatchlessSyntaxPublicApiTest.scala)
calls the readers from outside `dev.bosatsu` and checks rejection of
malformed templates, misplaced splices and nonconstant macro arguments.
Core compiles the macros before the test
sources that use `typeCheckErrors`.

Run the affected core suites on JVM and Scala.js, plus the CLI interoperability
suite on JVM. Check a clean test compilation on both targets to catch macro
staging problems. The end-to-end acceptance test is a real `show` body pasted
unchanged into `ml` or `mlLibrary`, compared with its original tree including
all origins, and printed again with the same layout.
