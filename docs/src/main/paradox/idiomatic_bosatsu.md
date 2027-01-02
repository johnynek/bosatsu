# Idiomatic Bosatsu

When two spellings work today, ask what should happen when the code
changes. If a shop adds a delivery method, should it get the default
price, or should the compiler ask you to set one?

These are style recommendations. Each section calls out what the
compiler requires. You can paste any `Shipping.bosatsu` example into
a fresh [browser compiler](https://johnynek.github.io/bosatsu/compiler/)
and click **evaluate**. The playground also includes the core library
used by the `Int64` example.

## Choose a branch

| What do you need? | Use | Example |
|---|---|---|
| Choose based on a `Bool` | `if` | Waive a fee for a member |
| Ask whether a value has a particular shape | `matches` | Is the customer picking up the order? |
| Distinguish alternatives and use their contents | `match` | Read the charge from a courier delivery |

Here the shop can waive the fee for any delivery method.

@@snip [Shipping.bosatsu](../../../examples/idiomatic/Shipping.bosatsu) { #choices type=bosatsu }

The quote contains `False` and `5`. For a simple choice between two
values, `0 if waived else charge` reads well on one line. Use the
indented form when a branch needs a binding or a nested `match`.

You could also write `method matches Pickup` as a `match` that returns
`True` for `Pickup` and `False` for `Courier(_)`. The short form says
exactly which question you're asking. The longer form is useful if
every new delivery method should force you to reconsider the answer.

**Try adding `Locker` to `Delivery`.** The compiler reports the missing
case in `fee`. The predicate `method matches Pickup` already has an
answer for `Locker`. It returns `False`.

## Decide whether to include a fallback

**The compiler requires every `match` to cover every possible input.**
For an enum like `Delivery`, list the variants when each deserves its
own decision. Once the cases cover the type, omit the fallback. An
extra `case _:` would be unreachable.

For an open set of inputs, a fallback can be the rule you want. A shop
has special labels for zero and one item. All larger counts share the
plural form.

@@snip [Shipping.bosatsu](../../../examples/idiomatic/Shipping.bosatsu) { #fallback type=bosatsu }

The first matching branch wins. In an **indented** `match`, `loop` or
`recur`, prefer these shorter forms when the pattern itself does no work.

| Longer form | Preferred spelling | Reason |
|---|---|---|
| `case _ if cmp_Int(count, 0) matches LT:` | `if cmp_Int(count, 0) matches LT:` | The condition uses a name already in scope. |
| `case _:` | `else:` | All remaining inputs get the same treatment. |

If every branch just tests a condition, use `if`, `elif` and `else`
on their own. When you need a recursive call, keep the `loop` or
`recur` and put the tests inside it, as in
[`count_down`](language_recursion.html#counting-down).

Keep `case` when the pattern binds a name the condition needs. Here
the shop applies a credit only when it has a positive value.

@@snip [Shipping.bosatsu](../../../examples/idiomatic/Shipping.bosatsu) { #guard type=bosatsu }

The guard can fail even when the value is `Some(n)`. The `else`
covers both `None` and nonpositive credits. The result is `[0, 0, 5]`.

The shorthand is specific to indented branches. Inline matches still
use `case`. A wildcard **inside** a pattern, such as `Some(_)`,
ignores a field while still requiring that constructor. See the
[pattern matching rules](language_patterns.html).

## Keep calls shallow

**Prefer the form that lets you read the steps in order with the least
nesting.** For a single call, `add(subtotal, fee)` is clear. When the
result becomes the first argument of the next call, try
[method syntax](language_functions.html#method-syntax).

For example, `x.add(y).add(z).add(w)` is easier to follow than
`add(x, add(y, add(z, w)))`. You can start at `x` and read straight
across. If the chain gets long, give an intermediate result a name
like `subtotal`.

Watch the grouping. The chain expands to `add(add(add(x, y), z), w)`.
Integer addition is commutative (you can swap operands) and associative
(you can regroup them). Here it's associativity that keeps the sum the same.
With subtraction, `x.sub(y).sub(z)` means `(x - y) - z`. Keep
`sub(x, sub(y, z))` if you mean `x - (y - z)`.

Use [left-apply](language_functions.html#left-apply-syntax) (`<-`) for the
same reason when the nesting comes from callbacks. Suppose we want
both pickup and shipping prices for each subtotal.

@@snip [Shipping.bosatsu](../../../examples/idiomatic/Shipping.bosatsu) { #callbacks type=bosatsu }

Both versions give `[12, 17, 8, 13]`. In the second, the dot puts the
first argument on the left. Each `<-` passes the rest of the block as
the final argument, a function. You can read down the page in the
order you choose a subtotal, choose a charge and add them. For a
single short callback, `prices.map_List(n -> n.add(5))` fits on one line.

## Prefer records for large structs

**Use named fields when you read or change a few fields of a large
struct.** Destructure just the fields you need. Use an update to copy
everything you want to keep.

Use positional syntax for a short, recognizable shape. In `Courier(5)`
and `case Courier(charge)` there's only one field to think about.

Now read `Rates(5, 10, 15, 4, 0)`. Which number sets the weekend fee?
All five arguments are `Int`, so swapping two still typechecks. Give
those fields names at the call site.

@@snip [Shipping.bosatsu](../../../examples/idiomatic/Shipping.bosatsu) { #records type=bosatsu }

- **Construct.** The record `base` has the same value as
  `Rates(5, 10, 15, 4, 0)`. Only record syntax fills defaults.
  Leaving off the last argument of a positional call is an arity error.
- **Read.** `Rates { weekend, ... } = rates` tells you which field you
  want. With `Rates(_, _, _, weekend, _) = rates`, you need to count
  positions and check the declaration.
- **Update.** `Rates { standard: 3, ..base }` copies the other fields
  into a new value. The sale keeps the weekend fee at `4`. Rebuilding
  the record with just the three required fields would reset that fee
  to its default of `0`.

Remember the dots by where they appear. In a construction, `..base`
names the value to copy from. In a pattern, `...` ignores remaining
fields. The [struct rules](language_data.html#structs) cover defaults
and updates in detail.

## Choose between Int and Int64

**Start with `Int`** for prices, totals, counts and ordinary arithmetic.
Choose `Int64` when you need a 64-bit word, such as a bit mask or a
binary protocol field, or when an API requires it.

Consider a total one greater than the largest signed 64-bit integer.
A billing system should preserve the total or report that it doesn't
fit. A protocol that specifies the low 64 bits has a different rule.

@@snip [Words.bosatsu](../../../examples/idiomatic/Words.bosatsu) { #limits type=bosatsu }

- `add` gives the exact sum, `9223372036854775808`.
- `int_to_Int64` returns `None` because the sum is out of range.
  Use this version to detect overflow at the conversion.
- `int_low_bits_to_Int64` keeps the low 64 bits. Converting that word
  back to `Int` gives `-9223372036854775808`. Only use this version
  when wrapping is part of the specification.

Convert once where the representation changes. For example, when
summing bytes into a 64-bit word on core 10, use `add_Int64` throughout
the fold. [Choosing Int or Int64](naming_conventions.html#choosing-int-or-int64)
shows the code.

Check the version your project uses before choosing an index type.

| Container | `core_alpha` 9.0.2 (quickstart) | `core_alpha` 10 (development) |
|---|---|---|
| `List` and `String` lengths | `Int` | `Int` |
| `Array` indices and lengths | `Int64` | `Int64` |
| `Bytes` indices, lengths and byte values | `Int` | `Int64` |

Use the [core 10 migration guide](core_alpha_10.html#index-bytes-with-int64)
when updating imports and signatures. A successful conversion to `Int64`
only tells you the number fits. You still need to handle an index
outside the container.

## Choose a fold or a loop

Use a comprehension to produce a list and a fold to combine its
elements. Write a `loop` when you need control over when to stop.
Finding the first paid delivery can stop at `5`. Summing the fees
must also visit `10`.

@@snip [Shipping.bosatsu](../../../examples/idiomatic/Shipping.bosatsu) { #iteration type=bosatsu }

The result contains `15` and `Some(5)`. The compiler checks that `rest`
is smaller and that the self-call is in tail position. The loop uses
constant stack space.

A terminating function can still exhaust the stack. Generally reserve
direct non-tail `recur` for depths at most logarithmic in the size of
one argument, as in a balanced tree. For deeper recursion, consider
[`Bosatsu/Eval`](generated/core_alpha/Bosatsu/Eval.html) for deferred
pure work or [`Bosatsu/Prog`](generated/core_alpha/Bosatsu/Prog.html#value-recursive)
for effectful steps. See [stack space and termination](recursion.html#stack-space-and-termination).

## Review the public API

- Write a call before choosing a name. Follow
  [existing naming families](naming_conventions.html) and put callbacks
  last so callers can use [`<-`](language_functions.html#left-apply-syntax).
- Export `Rates` if clients only need to name the type. Export `Rates()`
  when constructing and matching rates is part of the public contract.
  Check which dependencies the [public signatures expose](dependencies.html#decide-who-needs-the-dependency).
- Test the cases the type checker can't decide. A shipping charge of
  `50` is just as well typed as `5`. Keep a [test](language_testing.html#testing)
  next to the rule that sets the price.

For an example of how a library applies these choices, see
[Zafu's coding style](https://github.com/johnynek/zafu/blob/main/coding_style.md).
