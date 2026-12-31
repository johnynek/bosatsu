# Naming Bosatsu APIs

**Put the type in the name when it helps readers choose between operations
in ordinary code. Leave it out when the import and the call already make
the choice clear.** Two packages can export the same name.

Use `UpperCamelCase` for types and constructors and `snake_case` for values,
functions, parameters and locals. When a type distinguishes an operation,
append an underscore and the full type name, as in `foldl_List`.

## Choosing the word

Bosatsu's syntax follows Python, and many readers know Python first. To
pick the word for an operation, ask these questions in order.

1. **Does Python have a name for it?** Use that name. `any_List` and
   `all_List` take their words from `any` and `all`. `range`, `divmod`,
   `copysign` and `items_Dict` come from Python too, and so do `path_join`
   and `path_sep`, after `os.path.join` and `os.path.sep`.
2. **If not, do functional languages share a name?** Use theirs, as in
   `foldl_List` and `flat_map_List`.
3. **If not, does another widely used language have one?** Rust is the
   usual source for systems work. `black_box` is `std::hint::black_box`,
   `PermissionDenied` is a case of `std::io::ErrorKind`, and `path_parent`,
   `path_file_name` and `is_absolute` are methods of `std::path::Path`.

Spell the word as its source does. Python writes `divmod` and `copysign`
without an underscore, so Bosatsu does too. A name that already matches one
of these sources stays as it is.

The source gives the word, not the whole name. `any_List` takes a predicate
and carries a type suffix, though Python's `any` has neither. The rest of
this page covers those parts.

## Choosing a name

Start with the clearest short name. Write a typical call with its imports.
For a function often passed as an argument, write that use too. Apply these
rules in order.

1. **Is the purpose a conversion?** Name both representations, as in
   `string_to_Int` and `char_List_to_String`. Start the source with a
   lowercase letter and spell the target as its type. `string_to_Int`
   returns `Option[Int]` because parsing can fail. The target is still
   `Int`. Spell out units and encodings where they matter, as in
   `duration_to_nanos` and `read_utf8`.
2. **Is there an established family?** Follow its spelling and argument
   order. A family offers the same contract on related types. A new
   collection follows `foldl_List` and `foldl_Array`, so a left fold on
   `Tree` would be `foldl_Tree(tree, init, fn)`. Equality and comparison
   use `eq_T` and `cmp_T`. Use `length_T` for element counts and `empty_T`
   for empty values. Sharing a verb alone does not make two functions a
   family.
3. **Will the name be available without an import?** Every file sees
   `Bosatsu/Predef`. If a new operation there would make sense on several
   types, include the type, as in `length_List` and `length_String`. Keep
   domain helpers in packages that callers opt into.
4. **Would ordinary callers have to supply the same type distinction
   repeatedly?** Use a suffix if callers routinely need both operations
   together, or if the type selects a function passed on its own. For
   example, `words.map_List(length_String)` says which length to compute.
   Otherwise keep the short name, such as `sleep`, `spawn` or `defer`.

When the choice is close, keep the shorter name for a new operation and
the existing name for a published one. A possible future collision is
weak evidence for a rename.

## Types with a parameter

When a name mentions a type such as `List[Char]`, write the item first and
the container last: `char_List`, `int_Array`. The outermost type comes last.

- A value name starts lowercase, so the first letter of the whole name is
  lowered and nothing else is: `char_List_to_String`, `string_to_Char_List`,
  `get_le64_Array_Bytes`.
- Name the item only when the function fixes it. `list_to_Array` works for
  any item. `int_List_to_Bytes` needs a `List[Int]`.
- A qualifier that is not a type stays lowercase and goes before the type it
  describes: `string_to_utf8_Bytes`, `bytes_to_hex_String`,
  `string_to_code_point_List`.

## Names with a fixed shape

These families have one spelling each. `T` is the type the function reads
or builds.

| Name | Meaning | Example |
| --- | --- | --- |
| `get_T` | Read one item as an `Option`. | `get_Dict(dict, key)` |
| `get_or_T` | Read one item, with a plain value for a miss. | `get_or_Dict(dict, key, 0)` |
| `get_or_else_T` | Read one item, with a function called on a miss. It takes the key or index that missed, or nothing when there is none. | `get_or_else_Array(ary, idx, _ -> 0)` |
| `get_map_T` | Read one item and transform the hit or the miss, without building an `Option`. | `get_map_Bytes(bytes, idx, _ -> 0, byte_fn)` |
| `or_else_T` | Keep the value, or use another of the same type. | `or_else_Option(opt, () -> other)` |
| `concat_T` | Join two. | `concat_List(front, back)` |
| `concat_all_T` | Join a list of them. | `concat_all_String(parts)` |
| `any_T`, `all_T` | Test the items with a predicate. | `all_List(xs, is_even)` |

A name with `or` uses a plain value on a miss. The caller passes it, as in
`get_or_Dict` and `get_le32_or_Bytes`, or the name states it, as in
`set_or_self_Array` and `tail_or_empty_String`. A name with `or_else` takes
a function, so its cost is paid only on a miss.

A few names follow a pattern of their own.

- **Empty collections with a key type.** A `Set` or `Dict` needs an order
  for its keys. The ready-made empty values are named for the key type and
  the collection: `int_Set`, `string_Dict`, `char_Set`. A literal ends with
  one, as in `{2, 3, ..int_Set}`, so the name reads like a type there.
  `string_Order` names an order the same way.
- **Functions for `<-`.** Name a function meant for
  [left-apply syntax](language_functions.html#left-apply-syntax) for how
  the line reads: `x <- prog.await()`, `x <- opt.if_Some()`.
- **`Float64` arithmetic.** Add `f` to the word: `addf`, `mulf`,
  `sumf_Array`. Bosatsu has no other floating-point type, so the letter is
  enough.
- **Open handles in `Bosatsu/IO/File`.** A plain name takes a path. `_at`
  takes a directory handle and a name inside it. `_handle` acts on the
  handle itself. So there are `stat`, `stat_at` and `stat_handle`, and
  `list_dir` and `list_dir_handle`.

## Choosing Int or Int64

For a worked example at the signed limit and the index types in each
core version, see [Idiomatic Bosatsu](idiomatic_bosatsu.html#choose-between-int-and-int64).

`Int` is exact at any size. `Int64` wraps at 64 bits. On the C backend,
`Int64` occupies one machine word. Arithmetic and bitwise operations on
those words require no allocation. Checked conversions can allocate a
`Some`, conversions to `Int` can allocate a large integer, and Python
boxes `Int64` values. Use the same rule when choosing between them.

1. **Use `Int` unless the next rule applies.** Bare integer literals
   have type `Int`. List and String lengths, counts passed to IO
   and any number whose cost is small next to the call around it stay
   `Int`.
2. **Use `Int64` where callers need that guarantee.** This covers values
   that are 64-bit words by nature, such as hashes, bit masks, float bits
   and wire words. It also covers the flat containers `Array` and `Bytes`:
   their indexes and lengths, and the bytes that `Bytes` reads and writes.
3. **A loop does not change type.** Write the obvious loop over a proposed
   signature and count the conversions in its body. There should be none.
   A fold over `Bytes` hands each byte to the callback as `Int64`, so a
   checksum adds with `add_Int64` and never builds an `Int`. `shift_left_Int64`
   takes its count as `Int64` and `popcount_Int64` returns one, because both
   sit between other `Int64` operations.
4. **A function that crosses says so in its name.** `int64_to_Int`,
   `int_to_Int64` and `int_List_to_Bytes` name both sides, following the
   conversion rule above. Convert once at the edge of the loop, not inside
   it.

The compiler folds `int_low_bits_to_Int64` and `int_to_Int64` applied to
an `Int` literal. It also folds `float64_bits_to_Int64` and
`int64_bits_to_Float64` applied to a literal, except for a NaN other than
`.NaN`. The C backend emits the raw word for `1i64`. Building
an `Option` or boxing the result can still cost an allocation.

A loop over indexes can [recur on the `Int64` index](language_recursion.html#counting-with-int64)
directly. A fold can also keep the byte and accumulator in the same type.

```bosatsu
from Bosatsu/Bytes import Bytes, foldl_Bytes
from Bosatsu/Num/Int64 import Int64, add_Int64

def sum_Bytes(bytes: Bytes) -> Int64:
  foldl_Bytes(bytes, 0i64, add_Int64)
```

## When two names meet

A directory listing gives an ordinary reason to use two kinds of mapping
in one expression. The outer call transforms the program's result. The
inner call transforms each path in the list.

```bosatsu
from Bosatsu/IO/File import list_dir
from Bosatsu/IO/Path import path_display
from Bosatsu/Prog import map

def display_entries(dir):
  list_dir(dir).map(paths -> paths.map_List(path_display))
```

Most files using `Bosatsu/Eval` or `Bosatsu/Prog` only need one of their
two `map` functions. A file that needs both can choose which one to
rename locally. The same rule works for constructors.

```bosatsu
from Bosatsu/Prog import map
from Bosatsu/Eval import map as map_Eval
from Bosatsu/IO/File import Other as OtherKind
from Bosatsu/IO/Error import Other as OtherError
```

Use a more precise word if the difference is in behavior. For example,
`open_file_follow` tells the reader how the final symlink is handled. A
type suffix could not convey that distinction.

## Reviewing a proposed name

Show the closest existing API and one realistic use. Try removing the
suffix. Can you point to a conversion, a family convention, a shared
Predef name or a distinction the reader loses? If none applies, use the
short name.

For a proposed rename motivated by a clash, look for callers that need
**both names**, including callers that already use aliases. Importing both
packages is insufficient evidence. If one caller has an unusual combination,
put the alias there.

For a signature that takes or returns a number, say which rule of
[Choosing Int or Int64](#choosing-int-or-int64) picks its type. If it is
`Int64`, show the loop and confirm its body converts nothing.

For a new word, say which question of [Choosing the word](#choosing-the-word)
picks it and name the Python, functional or Rust source.

When a name changes, remove the old one in the same release. Do not leave
the old name behind as a forwarder. Removing it later is a second breaking
change for the same rename.
