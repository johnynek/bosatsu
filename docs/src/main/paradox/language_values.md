# Values and bindings

A name in Bosatsu refers to a value. In `animals = ["dog", "cat"]`,
the right side creates a list and the left side binds the name `animals`
to it. You can build a longer list without changing the first one.

## Literals

### Signed big integers

An `Int` can grow as large as memory allows. For fixed-width arithmetic,
see [when to use `Int64`](idiomatic_bosatsu.html#choose-between-int-and-int64).

```bosatsu
x = 1
y = 42
z = -1024
```

### Signed 64-bit integers

Append `i64` to an integer to write an `Int64`. The suffix works in
expressions and patterns. Without it, `42` has type `Int` even when a
function expects `Int64`.

```bosatsu
index = 42i64
mask = 0xff00_ffffi64
all_set = 0xffff_ffff_ffff_ffffi64
test = Assertion(all_set matches -1i64, "all bits set")
```

Decimal literals must be between `-9223372036854775808i64` and
`9223372036854775807i64`. Binary, octal and hexadecimal literals can also
spell any 64-bit word, with bit 63 as the sign bit. The compiler rejects
values beyond these limits. Arithmetic wraps at 64 bits.

Import `Int64` from `Bosatsu/Num/Int64` to name the type in a signature.
That package also exports arithmetic, comparisons and conversions.
Use `int_to_Int64` for a checked conversion and `int_low_bits_to_Int64`
to keep the low 64 bits of any `Int`.

### Unicode strings

Write Unicode strings in single or double quotes. Save the source file as UTF-8.

```bosatsu
message1 = 'bar'
message2 = "this has 'single quotes'"
```

In a string, interpolate a `String` with `${animal}` or a `Char` with `$.{letter}`.

```bosatsu
profile = "my favorite animal is ${animal}"
first = "first letter: $.{letter}"
```

### Character literals

A `Char` holds one Unicode code point. Put a dot before the opening quote.

```bosatsu
letter = .'x'
```

### Lists and list comprehensions

Use square brackets for a list. All its elements have the same type.

```bosatsu
favorite_animals = ["elephant", "humpback whale", "dog"]
```

Lists are immutable. Splice an existing list into a new one with `*`.

```bosatsu
new_favorites = ["mammoth", *favorite_animals]
```

A comprehension builds a list by evaluating an expression for each input.

```bosatsu
squares = [mul(i, i) for i in range(10)]
```

Use [pattern matching](language_patterns.html) to take a list apart.
The second branch covers the empty list.

```bosatsu
top_animal = match new_favorites:
  case [most_fav, *_]: most_fav
  case []: "no favorites, :("
```

### Dictionary literals and comprehensions

A `Dict[k, v]` maps keys of type `k` to values of type `v`. Literals and
comprehensions default to `String` keys. The empty literal `{}` is equivalent
to `string_Dict`.

```bosatsu
ages = {"mammoth": 4000, "dog": 12}
name_lengths = {name: length_String(name) for name in favorite_animals}
```

Use `..base` at the end of a literal to start with an existing dictionary.
The new dictionary inherits the key ordering and keeps any entries you
don't replace. The original dictionary stays unchanged.

```bosatsu
updated = {"dog": 13, "cat": 5, ..ages}
# updated.items() is [("cat", 5), ("dog", 13), ("mammoth", 4000)]
```

For integer keys, start with `int_Dict`. Both `int_Dict` and `string_Dict`
are available from Predef and can hold values of any one type.

```bosatsu
names = {1: "one", 2: "two", ..int_Dict}
squares = {i: mul(i, i) for i in range(5), ..int_Dict}
odds = {
  i: v for (i, v) in squares.items() if eq_Int(mod_Int(i, 2), 1),
  ..int_Dict
}
# odds.items() is [(1, 1), (3, 9)]
```

Write at most one `..base`, after one or more entries or after the entire
comprehension, including any `if` filter. Bosatsu evaluates the base once,
outside the scope of the loop variables. If the loop produces no entries,
the result is the base.

To choose your own ordering, pass an `Order` to `empty_Dict`. For example,
you can reverse the order of integer keys by swapping the arguments to
`cmp_Int`.

```bosatsu
descending = Order((x, y) -> cmp_Int(y, x))
codes = {200: "OK", 404: "Missing", ..empty_Dict(descending)}
# codes.items() is [(404, "Missing"), (200, "OK")]
```

Other empty dictionaries are available as imports.

```bosatsu
from Bosatsu/Char import char_Dict
from Bosatsu/Num/Int64 import int64_Dict
from Bosatsu/Num/Float64 import float64_Dict
```

Entries are inserted into the base in order, exactly like chained `add_key`
calls. When the ordering compares two keys as equal, the later value
replaces the earlier one. A comprehension inserts in iteration order and
skips entries excluded by its filter. All three of these map `"k"` to `2`.

```bosatsu
literal = {"k": 1, "k": 2}
comprehension = {"k": n for n in [1, 2]}
explicit = empty_Dict(string_Order).add_key("k", 1).add_key("k", 2)
```

Earlier versions kept the first value when a literal repeated a key, while
comprehensions kept the last. A literal that relied on that should drop its
later duplicate entries.

## Bindings

Value names start with a lowercase letter. A new binding can reuse
a name in scope. This is called *shadowing*.

```bosatsu
def increment_by_2(x):
  x = add(x, 1)
  x = add(x, 1)
  x
```

With `increment_by_2(3)`, the three bindings of `x` hold `3`, `4` and
`5`. Each line reads the previous binding and introduces a fresh one.
A function that captured the first `x` still sees `3`.

Inside a `def` or a top-level binding, a local binding or `match`
pattern that shadows a name must keep its type. Function and lambda
parameters can introduce a new binding of a different type.

### Naming style

Use `UpperCamelCase` for types and constructors and `snake_case` for functions,
values, parameters and locals. When callers need to distinguish operations
by type, put the full type name last, as in `words.map_List(length_String)`.
Keep names like `open_file` short. Use `as` for a clash specific to one file.
See [Naming Bosatsu APIs](naming_conventions.html) for the decision rules.

### Block expressions

You can group a sequence of bindings and defs in parentheses to produce a
value. The last expression gives the result.

```bosatsu
result = (
  x = 1
  y = x.add(1)
  (x, y)
)
```

For more ways to bind names, see [function parameters](language_functions.html#functions)
and [record patterns](language_data.html#record-updates-and-patterns).
