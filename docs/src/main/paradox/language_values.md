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

Use braces for dictionary literals and comprehensions with `String` keys.

```bosatsu
ages = {"mammoth": 4000, "dog": 12}
name_lengths = {name: length_String(name) for name in favorite_animals}
```

Bosatsu inserts entries in order, just like chained `add_key` calls.
When two keys have the same value, the later entry replaces the earlier
one. A comprehension follows iteration order and skips entries rejected
by an `if` filter. All three examples map `"k"` to `2`.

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
