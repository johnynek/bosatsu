# Data types and records

Use a struct for a value with several fields, a tuple for a short
group of values and an enum for a choice between alternatives.

## Custom data types

A `struct` has one constructor. An `enum` can have several.
Both the type name and the constructor names begin with a capital letter.

### Structs

A struct constructor has the same name as the type. Here each `File`
has four fields, including a `HashResult`.

```bosatsu
struct HashResult(as_string: String)

struct File(name: String, modified_time: Int, size: Int, hash: HashResult)
```

You can call a constructor as a function or give it named fields.
The positional call `HashResult("...")` is easy to read with one field.
For `File`, prefer a record so readers can distinguish the two integers.

```bosatsu
my_file = File {
  name: "readme.txt",
  modified_time: 1540951025,
  size: 10240,
  hash: HashResult("b9f32037daab5a0aff8e437ff1dd0f0d")
}
```

Use one form per constructor call. You can nest a positional call
inside a record, as with `HashResult` above. See
[when to name fields](idiomatic_bosatsu.html#prefer-records-for-large-structs)
for examples of choosing between positional and record syntax.

### Default fields

Struct and enum constructors can give fields default values.

```bosatsu
struct Rec(a: Int, b: Int = 10)
```

Defaults are only applied when using record syntax (`Rec { ... }`), and only for
omitted fields. Positional constructor calls (`Rec(...)`) do not fill defaults.

The compiler checks two rules for defaults.

1. A field with a default must have an explicit type annotation.
1. A default expression may only reference imports, or top-level values defined
earlier in the same file (including earlier defaults). It may not reference
constructor parameters, including earlier parameters.

Here `Rec { a: 3 }` gives `b` its default of `10`. Writing `Rec {}`
would leave `a` missing. You can use empty braces when **every**
field has a default. The name `Rec` by itself refers to the constructor
function. `Rec()` is not constructor syntax.

### Field shorthand

If a value is already in scope with the same name as a field, write
the name once.

```bosatsu
name = "readme.txt"
size = 10240
hash = HashResult("b9f32037daab5a0aff8e437ff1dd0f0d")

my_file_rec = File { name, modified_time: 1540951025, size, hash }
```

## Record updates and patterns

Use `..base` to copy unchanged fields from an existing value.

```bosatsu
base = File {
  name: "readme.txt",
  modified_time: 1540951025,
  size: 10240,
  hash: HashResult("b9f32037daab5a0aff8e437ff1dd0f0d"),
}

smaller = File { size: 4096, ..base }
```

In `File { size: 4096, ..base }`, explicitly listed fields override values from
`base`, and omitted fields are copied from `base`.

These rules apply to record updates.

1. They are written with `..expr` in record construction syntax.
1. `...` is only for patterns (not construction).
1. You must explicitly set at least one field.
1. At least one field must be copied from the base expression.
1. Updates are supported on single-constructor types (for example, `struct`s).

To read a few fields, use a record pattern. Since `File` has just one
constructor, the pattern covers every `File` and works in a binding.

```bosatsu
File { name, size: bytes, ... } = my_file
```

`name` keeps its field name, `size: bytes` binds the size to `bytes`
and `...` ignores all other fields. You can also use positional patterns.
`File(name, ...)` takes the first field, and `File(_, _, bytes, _)`
takes the third. Named patterns save you from counting positions.

Use the same record pattern inside a `match` when there are several
possible shapes.

```bosatsu
def file_name(file: Option[File]) -> String:
  match file:
    case Some(File { name, ... }): name
    case None: "untitled"
```

## Type parameters

An unannotated field introduces its own type parameter. To require
two fields to have the same type, give both the same type variable.

```bosatsu
struct Entry(key, value)

num_str = Entry(1, "1")

struct Pair(fst: a, snd: a)

neg = Pair(1, -1)
```

Bosatsu infers parameters from left to right. List them explicitly to
change the order. Here the type of `snd` comes first.

```bosatsu
struct Tuple[a, b](fst: b, snd: a)
```

## Tuples

A tuple has a fixed size and each position can hold a different type.
You can take a tuple apart in a binding or a pattern.

```bosatsu
triple = (1, "2", ["three"])
(a, b, c) = triple

second = match triple:
  case (_, middle, _): middle
```

The 0-arity tuple is written `()` and has type `Unit`.
Predef provides `Tuple1` through `Tuple32` with fields `item1`, `item2`
and so on. Use a record pattern to select a particular field.

```bosatsu
Tuple3 { item2, ... } = (1, 2, 3)
# now item2 = 2
```

This pattern is handy when you only need specific tuple positions.

## Enums

An `enum` is a sum type, like an enum in Rust or a sealed trait
with subclasses in Scala. Here is the shape of the built-in `Option`.

```bosatsu
enum Option:
  None, Some(get)
```

In this example, we have omitted the type for `get`, so it can be any type.
There is thus one type parameter on `Option` because `Some` requires it.

Constructors in the same enum share type variables. Use the same
name to require the same type in both branches.

```bosatsu
enum GoodOrBad:
  Bad(bad: a), Good(good: a)
```

In the above example, `GoodOrBad` has a single type parameter `a`. So `Bad(1)`
and `Good(1)` are of the same type.

For a type that contains another value of its own type, see
[recursive data types](language_types.html#limited-recursion-in-custom-data-types).
To distinguish constructors, [match on the value](language_patterns.html#pattern-matching-on-custom-types).
