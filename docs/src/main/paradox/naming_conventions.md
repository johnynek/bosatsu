# Naming Bosatsu APIs

**Put the type in the name when it helps readers choose between operations
in ordinary code. Leave it out when the import and the call already make
the choice clear.** Two packages can export the same name.

Use `UpperCamelCase` for types and constructors and `snake_case` for values,
functions, parameters and locals. When a type distinguishes an operation,
append an underscore and the full type name, as in `foldl_List`.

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

## Choosing Int or Int64

For a worked example at the signed limit and the index types in each
core version, see [Idiomatic Bosatsu](idiomatic_bosatsu.html#choose-between-int-and-int64).

`Int` is exact at any size. `Int64` wraps at 64 bits. On the C backend,
`Int64` occupies one machine word. Arithmetic and bitwise operations on
those words require no allocation. Checked conversions can allocate a
`Some`, conversions to `Int` can allocate a large integer, and Python
boxes `Int64` values. Use the same rule when choosing between them.

1. **Use `Int` unless the next rule applies.** Literals, patterns and
   recursion work on `Int`. List and String lengths, counts passed to IO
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
an `Int` literal. The C backend emits the raw word for `i64(1)`. Building
an `Option` or boxing the result can still cost an allocation.

Recursion is checked on `Int`, so rule 3 does not ban `Int` from a loop. A
loop that walks indexes recurs on an `Int` count of the steps left and
carries its `Int64` index beside it. What the body must not do is convert
one into the other.

```bosatsu
from Bosatsu/Bytes import Bytes, foldl_Bytes
from Bosatsu/Num/Int64 import Int64, add_Int64, int_low_bits_to_Int64 as i64

def sum_Bytes(bytes: Bytes) -> Int64:
  foldl_Bytes(bytes, i64(0), add_Int64)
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
