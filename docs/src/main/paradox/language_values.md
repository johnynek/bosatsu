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

To add or remove a whole list at once, use `add_all_Dict` and
`remove_all_Dict`. Each gives the same result as a chain of `add_key` or
`remove_key` calls. Removing a key that has no entry changes nothing.

```bosatsu
more_ages = ages.add_all_Dict([("cat", 5), ("dog", 13)])
fewer_ages = more_ages.remove_all_Dict(["mammoth", "emu"])
# fewer_ages.items() is [("cat", 5), ("dog", 13)]
```

`ages.length_Dict()` is the number of entries. A dictionary keeps its
length, so asking for it takes constant time.

Import the other dictionary functions from
[`Bosatsu/Dict`](generated/core_alpha/Bosatsu/Dict.html). These read or
filter one dictionary.

```bosatsu
from Bosatsu/Dict import (keys_Dict, values_Dict, contains_Dict, get_or_Dict,
  filter_Dict, union_Dict, intersection_Dict, difference_Dict,
  symmetric_difference_Dict, is_subset_Dict, eq_Dict)

animals = ages.keys_Dict()
# animals is ["dog", "mammoth"]
years = ages.values_Dict()
# years is [12, 4000]
has_dog = ages.contains_Dict("dog")
# has_dog is True
emu_age = ages.get_or_Dict("emu", _ -> 0)
# emu_age is 0
ancient = ages.filter_Dict((_, age) -> cmp_Int(age, 100) matches GT)
# ancient.items() is [("mammoth", 4000)]
```

`get_or_Dict` calls its last argument with the key only when the key has
no entry. The rest combine two dictionaries by their keys.

```bosatsu
pets = {"dog": 13, "cat": 5}
all_ages = union_Dict(ages, pets)
# all_ages.items() is [("cat", 5), ("dog", 13), ("mammoth", 4000)]
shared = intersection_Dict(ages, pets)
# shared.items() is [("dog", 12)]
wild = difference_Dict(ages, pets)
# wild.items() is [("mammoth", 4000)]
unshared = symmetric_difference_Dict(ages, pets)
# unshared.items() is [("cat", 5), ("mammoth", 4000)]
wild_is_part = is_subset_Dict(eq_Int)(wild, ages)
# wild_is_part is True
same_entries = eq_Dict(eq_Int)(shared, {"dog": 12})
# same_entries is True
```

For a key in both, `union_Dict` keeps the value of the right dictionary,
like `left | right` in Python. Intersection and difference keep entries of
the left dictionary and look only at the keys of the right one, which may
hold values of another type. `is_subset_Dict` and `eq_Dict` first take an
equality function for the values. They compare keys with the ordering of
the dictionary, so they need no equality function for keys, and the order
in which entries were added does not matter.

Every dictionary carries its own ordering, and the type `Dict[String, Int]`
does not say which one. Give both arguments of these functions the same
ordering. The result always has the ordering of the left argument. If the
orderings differ, the result is still a well-formed dictionary, but the
entries it holds can depend on which argument is larger.

Intersection, difference and `is_subset_Dict` walk the smaller dictionary
and search the larger one. `union_Dict` and `symmetric_difference_Dict`
update the left dictionary once for every entry of the right one, so put
the smaller dictionary on the right.

### Set literals and comprehensions

A `Set[a]` holds items of type `a`, each one at most once, in increasing
order. Write the items in braces with no colons. Like dictionaries, set
literals and comprehensions default to `String` items.

```bosatsu
colors = {"red", "green", "red"}
# colors.set_to_List() is ["green", "red"]
```

Braces hold either entries or items. `{"red": 1, "green"}` does not parse.
`{}` is always the empty dictionary, so start an empty set from
`string_Set`, `int_Set` or `empty_Set`.

A trailing `..base` follows the same rules as in a dictionary. The new set
takes the ordering of the base and keeps its items. For integer items,
start with `int_Set`.

```bosatsu
primes = {2, 3, 5, 7, ..int_Set}
more_primes = {11, 13, ..primes}
evens = {i for i in range(10) if eq_Int(mod_Int(i, 2), 0), ..int_Set}
# evens.set_to_List() is [0, 2, 4, 6, 8]
```

Pass an `Order` to `empty_Set` to choose your own ordering. `char_Set`,
`int64_Set` and `float64_Set` are exported beside the empty dictionaries
above.

```bosatsu
countdown = {1, 2, 3, ..empty_Set(descending)}
# countdown.set_to_List() is [3, 2, 1]
```

A literal adds its items in order, like chained `add_Set` calls. When the
ordering compares two items as equal, the set keeps the later one.

These functions are available from Predef. Each returns a new value and
leaves `primes` unchanged.

```bosatsu
has_five = primes.contains_Set(5)
# has_five is True
count = primes.length_Set()
# count is 4
with_eleven = primes.add_Set(11)
odd_primes = primes.remove_Set(2)
few = primes.remove_all_Set([5, 7, 11])
# few.set_to_List() is [2, 3]
several = few.add_all_Set([5, 5, 13])
# several.set_to_List() is [2, 3, 5, 13]
```

`clear_Set(primes)` gives an empty set with the ordering of `primes`.

Import the functions that combine two sets from
[`Bosatsu/Set`](generated/core_alpha/Bosatsu/Set.html).

```bosatsu
from Bosatsu/Set import (union_Set, intersection_Set, difference_Set,
  symmetric_difference_Set, is_subset_Set, eq_Set, filter_Set)

either = union_Set(primes, evens)
# either.set_to_List() is [0, 2, 3, 4, 5, 6, 7, 8]
both = intersection_Set(primes, evens)
# both.set_to_List() is [2]
only_primes = difference_Set(primes, evens)
# only_primes.set_to_List() is [3, 5, 7]
one_side = symmetric_difference_Set(primes, evens)
# one_side.set_to_List() is [0, 3, 4, 5, 6, 7, 8]
small_primes = filter_Set(primes, p -> cmp_Int(p, 5) matches LT)
# small_primes.set_to_List() is [2, 3]
both_are_prime = is_subset_Set(both, primes)
# both_are_prime is True
same_items = eq_Set({3, 2, ..int_Set}, few)
# same_items is True
```

Sets follow the same rule as dictionaries. Every set carries its own
ordering, and the type `Set[Int]` does not say which one. Give both
arguments of these functions the same ordering. The result always has the
ordering of the left argument. If the orderings differ, the result is
still a well-formed set, but the items it holds can depend on which
argument is larger.

Intersection, difference and `is_subset_Set` walk the smaller set and
search the larger one. `union_Set` and `symmetric_difference_Set` update
the left set once for every item of the right one, so put the smaller set
on the right.

`Bosatsu/Json` has a constructor that is also named `Set`. An import
replaces the Predef name, so a package with `from Bosatsu/Json import Set`
cannot write the type `Set[Int]`. Set literals and the functions above
still work there. To write the type, rename one of the two.

```bosatsu
from Bosatsu/Json import Set as Present
```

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
