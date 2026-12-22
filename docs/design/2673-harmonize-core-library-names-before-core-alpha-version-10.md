---
issue: 2673
priority: 2
touch_paths:
  - docs/design/2673-harmonize-core-library-names-before-core-alpha-version-10.md
  - docs/src/main/paradox/naming_conventions.md
  - docs/src/main/paradox/index.md
  - docs/src/main/paradox/language_guide.md
  - docs/src/main/paradox/generating_protobuf.md
  - docs/src/main/paradox/files_and_directories.md
  - core/src/main/resources/bosatsu/predef.bosatsu
  - core/src/main/scala/dev/bosatsu/Predef.scala
  - core/src/main/scala/dev/bosatsu/PredefName.scala
  - core/src/main/scala/dev/bosatsu/SourceConverter.scala
  - core/src/main/scala/dev/bosatsu/Matchless.scala
  - core/src/main/scala/dev/bosatsu/OperatorHints.scala
  - core/src/main/scala/dev/bosatsu/ReservedPackage.scala
  - core/src/main/scala/dev/bosatsu/codegen/python/PythonGen.scala
  - core/src/main/scala/dev/bosatsu/protobuf/ProtoToBosatsu.scala
  - core/.jvm/src/main/scala/dev/bosatsu/PredefIoCorePlatform.scala
  - core/.js/src/main/scala/dev/bosatsu/PredefIoCorePlatform.scala
  - core/.jvm/src/test/scala/dev/bosatsu/ReservedNamesTest.scala
  - core/.jvm/src/test/scala/dev/bosatsu/library/LibConfigJvmTest.scala
  - c_runtime/bosatsu_ext_Bosatsu_l_Collection_l_Array.c
  - c_runtime/bosatsu_ext_Bosatsu_l_IO_l_Bytes.c
  - c_runtime/bosatsu_ext_Bosatsu_l_IO_l_Core.c
  - c_runtime/bosatsu_ext_Bosatsu_l_Num_l_Int64.c
  - c_runtime/bosatsu_ext_Bosatsu_l_Bytes.h
  - c_runtime/bosatsu_array_internal.h
  - c_runtime/bosatsu_runtime.h
  - core/src/main/scala/dev/bosatsu/Int64Intrinsics.scala
  - core/src/main/scala/dev/bosatsu/matchless/OptionExpr.scala
  - core/src/main/scala/dev/bosatsu/matchless/SimplifyKnownConditions.scala
  - test_workspace/ProgExt.py
  - test_workspace/Prog.bosatsu_externals
  - test_workspace/core_alpha_conf.json
  - test_workspace/Bosatsu/Collection/Array.bosatsu
  - test_workspace/Bosatsu/IO/Bytes.bosatsu
  - test_workspace/Bosatsu/IO/Path.bosatsu
  - test_workspace/Bosatsu/IO/Time.bosatsu
  - test_workspace/Bosatsu/IO/File.bosatsu
  - test_workspace/Bosatsu/IO/Handle.bosatsu
  - test_workspace/Bosatsu/IO/Process.bosatsu
  - test_workspace/Bosatsu/IO/Random.bosatsu
  - test_workspace/Bosatsu/IO/System.bosatsu
  - test_workspace/Bosatsu/IO/Error.bosatsu
  - test_workspace/Bosatsu/Eval.bosatsu
  - test_workspace/Bosatsu/Proto/Wire.bosatsu
  - test_workspace/Bosatsu/Json.bosatsu
  - test_workspace/Char.bosatsu
  - test_workspace/Prog.bosatsu
  - test_workspace/Bosatsu/IO/Std.bosatsu
  - test_workspace/Bosatsu/String.bosatsu
  - test_workspace/Int.bosatsu
  - test_workspace/Int64.bosatsu
  - test_workspace/List.bosatsu
  - test_workspace/Option.bosatsu
depends_on: []
estimated_size: L
generated_at: 2026-12-17T00:00:00Z
---

# Naming the core library for core_alpha 10

[Issue #2673](https://github.com/johnynek/bosatsu/issues/2673) · [Naming Bosatsu APIs](../src/main/paradox/naming_conventions.md)

**Include the type when an ordinary caller needs it to choose an operation.**
Use `as` when the clash belongs to one caller. A repeated name across packages
is fine.

The `IO/Core` split already requires [core_alpha 10.0.0](../../test_workspace/core_alpha_conf.json).
Use that release to make conversions predictable, align related collection
operations and remove redundant exports. Publish a small List and Option API.
Keep the shared constructors, the `path_*` family and Eval's `map` and
`flat_map`.

There are three independent decisions.

| When | Scope |
|---|---|
| [Before 10](#before-10) | Breaking library changes, including moving `if_Some` into Option. Publish the first List and Option exports together. |
| [Compatible additions](#compatible-additions) | Add operations that unlock opaque values, remove repeated work or give an everyday task a reliable contract. These can ship after 10. |
| [Compiler migration](#compiler-migration) | Change the eight Predef names on a compiler release schedule. Pinning an older library cannot protect a program from changes to Predef. |

This document decides the API. Correctness reports and their fixes are tracked separately.

## Deciding when to name the type

Use `UpperCamelCase` for types and constructors and `snake_case` for values.
Start with a typical call and its imports. Include a use as a function argument
when that is how people choose the operation. Apply the first rule that settles
the choice. The [user guide](../src/main/paradox/naming_conventions.md) is the
reference for future reviews.

1. **Conversion.** Identify both representations with `source_to_Target`.
   Start the source with a lowercase letter and keep full type names in
   compound representations, as in `int_List_to_Bytes`. A checked conversion
   still names its successful result, as in `string_to_Int`. Spell out units
   and encodings, as in `duration_to_nanos` and `string_to_utf8_Bytes`.
2. **Existing family.** Match the closest contract, including argument order.
   Use `eq_T`, `cmp_T`, `length_T`, `empty_T` and `foldl_T` for peers.
   A shared verb alone is weak evidence. Specify behavior in words when
   that is the distinction, as in `open_file_follow`.
3. **Predef.** Every file sees the name. Include the type on a new operation
   there if it would make sense for several types. Prefer an explicit package
   for domain helpers.
4. **Ordinary use.** Add `_Type` if callers repeatedly need to distinguish
   operations in one scope or select a function by type, as in
   `words.map_List(length_String)`. Otherwise use the short name, such as
   `sleep` or `spawn`.

On a tie, use the shorter new name or keep the existing published name.
For a rename, show what readers lose when the suffix is removed. For a clash,
show a caller that needs both names and try a local alias first.

```bosatsu
from Bosatsu/IO/File import list_dir
from Bosatsu/IO/Path import path_display
from Bosatsu/Prog import map

def display_entries(dir):
  list_dir(dir).map(paths -> paths.map_List(path_display))
```

The outer `map` transforms the program result and the inner `map_List` visits
each path. The same distinction motivates `map_Option` for a program returning
`Option[String]`, such as `get_env("USER")`. In a file combining Prog and Eval
one can write `from Bosatsu/Eval import map as map_Eval`.

### Evidence from imports

At [ffc8ff495](https://github.com/johnynek/bosatsu/tree/ffc8ff495b012a59f303ba48df608a2a7a5810a5),
21 exported packages have 356 named values and 13 operator exports. Predef
adds 66 named values. Of those 422 named exports, 189 are externals. This
counts each re-export in its own package and excludes constructors.

The table counts explicit imports in the 84 tracked Bosatsu files under
`test_workspace`, including examples and tests. Aliases count toward the
original name.

| Pair under review | Files importing both packages | Files importing both names | Decision |
|---|---:|---:|---|
| `IO/File.Other` and `IO/Error.Other` | 6 | 0 | Keep both. Use `Other as OtherKind` or `Other as OtherError` locally. |
| `IO/Process.Null` and `Json.Null` | 0 | 0 | Keep both. A process caller can use `Null as DevNull`. |
| `Eval.map` and `Prog.map` | 0 | 0 | Keep both. Prog exposes `await` for bind, so Eval's `flat_map` has no public Prog counterpart. |
| `Num/Int64` and `Num/Float64`, both `operator +` | 2 | 0 | Keep both. Choose the operator in the importing file. |

For example, [LsExample](../../test_workspace/LsExample.bosatsu) imports both
File and Error but only one `Other`. These counts describe repository callers.
A common downstream example would also be good evidence.

## Before 10

### Package moves

| Current location | Destination | Reason and migration cost |
|---|---|---|
| `Bosatsu/Collection/Array` | `Bosatsu/Array` | Put pure collections alongside List. Six tracked Bosatsu files name the old package. |
| `Bosatsu/IO/Bytes` | `Bosatsu/Bytes` | Wire and Path use Bytes as data. Twelve tracked Bosatsu files name the old package. |
| `IO/Process.get_env` and `env_names` | `IO/System` | Both query the host. Four workspace files explicitly import `get_env` and one imports `env_names`. Terminal can drop its Process dependency. |

Move imports, `exposes` declarations and external registrations together.
A package move changes the generated C symbols for **every** external in
that package, including functions whose own names stay the same. Keep
`Num/Int64` and `Num/Float64` in the numeric family.

### Library renames

Of the original 33 proposals, adopt 17 unchanged, revise the two Int64
bounds, keep six Path and Eval names, and schedule eight Predef changes
separately. Add three renames from the audit for the Char bound and Prog
error helpers. That gives 22 spelling changes, including 13 externals.

Counts here and in the compiler table are whole-word matches in all 174 tracked
`.bosatsu` files at the audit revision. They include declarations, tests,
comments and unrelated names, so they estimate editing effort. The import
counts above answer a different question about caller overlap.

| Package after moves | Current | Version 10 | External | Matches |
|---|---|---|---|---:|
| Bytes | `from_List_Int` | `int_List_to_Bytes` | yes | 46 |
| Bytes | `to_List_Int` | `bytes_to_Int_List` | yes | 19 |
| Bytes | `from_Array_Int` | `int_Array_to_Bytes` | yes | 4 |
| Bytes | `to_Array_Int` | `bytes_to_Int_Array` | yes | 4 |
| Bytes | `hex_String` | `bytes_to_hex_String` | yes | 9 |
| Bytes | `utf8_bytes_from_String` | `string_to_utf8_Bytes` | yes | 34 |
| Bytes | `utf8_bytes_to_String` | `utf8_Bytes_to_String` | yes | 23 |
| Bytes | `size_Bytes` | `length_Bytes` | yes | 17 |
| Array | `from_List_Array` | `list_to_Array` | yes | 32 |
| Array | `to_List_Array` | `array_to_List` | yes | 40 |
| Array | `size_Array` | `length_Array` | yes | 7 |
| Num/Int64 | `min_i64` | `min_value_Int64` | yes | 14 |
| Num/Int64 | `max_i64` | `max_value_Int64` | yes | 6 |
| Char | `max_Char` | `max_value_Char` | no | 7 |
| Char | `utf8_len` | `utf8_length` | no | 6 |
| IO/Time | `duration_from_nanos` | `nanos_to_Duration` | no | 30 |
| IO/Time | `duration_from_millis` | `millis_to_Duration` | no | 11 |
| IO/Time | `duration_from_seconds` | `seconds_to_Duration` | no | 9 |
| IO/File | `posix_mode` | `int_to_PosixMode` | no | 4 |
| Eval | `from_Lazy` | `lazy_to_Eval` | no | 3 |
| Prog | `map_err` | `map_error` | no | 19 |
| Prog | `ignore_err` | `ignore_error` | no | 4 |

#### Applying the rule

- `min_value_T` and `max_value_T` denote bounds. Reserve `min_Int64(x, y)`
  and `max_Int64(x, y)` for binary operations, matching `min_Int` and
  `max_Int`. The same distinction applies to Char.
- `length_T` counts elements, just as `length_List` and `length_String` do.
  `utf8_length(c)` counts encoded bytes for one scalar. Keep `FileStat.size_bytes`,
  `TerminalSize` and `terminal_size` for physical sizes and dimensions.
- The integer conversions into Bytes keep the low eight bits. The inverse
  returns unsigned values. UTF-8 decoding and `int_to_PosixMode` remain
  checked. Show truncation and failure in their examples.
- `map_error` and `ignore_error` align with `raise_error` and `show_error`.
  Use `on_scope_error` for the callbacks currently called `map_error` in
  `with_command` and `with_process` so a parameter cannot hide the import.

| Keep | Declined rename | Reason |
|---|---|---|
| `path_join`, `path_parent`, `path_file_name`, `path_display` | `join_Path`, `parent_Path`, `file_name_Path`, `display_Path` | Moving the same word changes 45, 17, 11 and 10 matches respectively without helping callers choose. Keep this family with `path_sep`. Diagnostic display serves a different purpose from the checked `path_to_String` conversion. |
| Eval's `map`, `flat_map` | `map_Eval`, `flat_map_Eval` | Zero and one explicit workspace imports respectively. The import review found no recurring clash. Leave compiler references alone. |

Keep `to_digit` and `from_digit` as radix operations, `error_to_String` for
IO errors and `random_hex` for temporary names.

### Collection contracts that change

These are source migrations beyond the 22 spelling changes. The four
current entry points are externals.

| Current API | Version 10 | Matches |
|---|---|---:|
| `foldr_Array(xs, init, fn)` | `foldr_Array(xs, fn, init)`, with `fn(item, acc)` like `foldr_List` | 4 |
| `get_or_Bytes(bs, i, default)` | On a miss call `default(i)` with the requested `Int64` index | 3 |
| `get_map_Bytes(bs, i, default, fn)` | Same fallback. On a hit call `fn(byte)` only | 3 |
| `find_Bytes(bs, needle, start)` | `index_of_Bytes(bs, needle, start) -> Option[Int64]` | 9 |

Use `foldl_T(xs, init, fn)` with `fn(acc, item)` and `foldr_T(xs, fn, init)`
with `fn(item, acc)`. Keep `foldl_List`, `foldl_Array`, `foldl_Bytes` and
`foldl_with_index_Array` as they are. Follow the right-fold convention
when next touching the private `range_foldr`.

`get_or_Array` and `get_map_Array` already pass the original index to a
fallback. Preserve Array's
[deliberate Int64 indexing](2307-leverage-int64-in-array.md), give Bytes
the same indexing, and use `Int` for List. [Int and Int64](#int-and-int64)
gives the rule. A constant Bytes fallback changes from `() -> value` to
`_ -> value`. A failed lookup on a slice passes the caller's index even if
the backing storage has a different offset.

`index_of_Bytes` returns an index while `find_List` returns an element. Clamp
the start to `[0, length_Bytes(bs)]` and return that position for an empty
needle. Translate the native −1 sentinel to `None` behind the package
boundary. Update Path's sentinel check to match on the option.

### Int and Int64

The C backend stores `Int64` in one word and performs arithmetic and
bitwise operations on raw words without allocating. Checked conversions
can allocate, and Python boxes `Int64` values. `Int` is simpler to reason
about because it never wraps. The library needs both, so
[the naming guide](../src/main/paradox/naming_conventions.md#choosing-int-or-int64)
states one rule for choosing between them. `Int` is the default. `Int64`
is for values that are 64-bit words by nature and for the hot path of the
flat containers Array and Bytes. A loop over a proposed signature must not
convert between the two in its body.

Version 9 applied that rule to Array and not to Bytes, which is a flat
array of one-byte items. Zafu shows the cost. Of 217 lines that call an
index-typed Array function, 90 convert between `Int` and `Int64` on the
same line and 46 of those convert a value that is not a literal. Its hash
map converts the result of `popcount_Int64` back to `Int64` before every
child lookup.

| Area | Version 9 | Version 10 | Rule |
|---|---|---|---|
| `length_Bytes`, `slice_Bytes`, `index_of_Bytes`, `utf8_Char_at`, `index_in_range_Bytes` | `Int` index and length | `Int64` index and length | 2: Bytes is a flat container, indexed like Array |
| `get_or_Bytes`, `get_map_Bytes`, `get_Bytes`, `foldl_Bytes` | `Int` index and `Int` byte | `Int64` index and `Int64` byte, from 0 through 255 | 3: a checksum or decoder combines bytes with `Int64` operations |
| `tabulate_Bytes(n, fn)` | none | `n: Int64`, `fn: Int64 -> Int64`, keeping the low eight bits of each result | 3: build Bytes without a list of `Int` |
| `foldr_Bytes(bs, fn, init)` | none | `fn: (Int64, a) -> a`, in the argument order of `foldr_Array` | 3: Bytes has the folds Array has |
| `get_le32_or_Bytes`, `get_be32_or_Bytes` | none | `(Bytes, Int64, default: Int64) -> Int64`. A read is 0 through `0xffffffff`, so a default outside that range marks a miss, and the default need not be a function | 2: a fixed-width field is a wire word. A decoder read it a byte at a time, with an `Option` for each byte. |
| `get_le64_map_Bytes`, `get_be64_map_Bytes` | none | `(Bytes, Int64, default: Int64 -> a, fn: Int64 -> a) -> a`. Every `Int64` is a possible read, so a miss cannot be an `Int64` | 2, as above |
| `int_List_to_Bytes`, `bytes_to_Int_List`, `int_Array_to_Bytes`, `bytes_to_Int_Array` | `Int` | unchanged | 4: the name says the items are `Int` |
| `shift_left_Int64`, `shift_right_Int64`, `shift_right_unsigned_Int64`, `<<`, `>>` | `Int` count | `Int64` count | 3: the count comes from other `Int64` arithmetic |
| `popcount_Int64` | returns `Int` | returns `Int64` | 3: the count indexes an Array |
| `float64_bits_to_Int64`, `int64_bits_to_Float64` | none | added to `Num/Int64` | 2: float bits are a 64-bit word. The `Int` pair in `Num/Float64` stays for unsigned values. |
| Array indexes and lengths | `Int64` | unchanged | 2 |
| List and String lengths and indexes | `Int` | unchanged | 1 |
| `read_bytes`, `read_all_bytes`, `copy_bytes`, `random_bytes`, `seek`, `truncate` | `Int` | unchanged | 1: the system call dominates the cost |
| Protobuf field numbers | `Int` | unchanged | 1 |

`int_to_Int64` and `int_low_bits_to_Int64` applied to an `Int` literal
compile to a constant on every backend, including a literal that reaches
the call only after inlining. A constant written `i64(3)` therefore costs
what an `Int64` literal would. Lowering folds a call it can see, and the
shared Matchless cleanup folds one that inlining exposes, so the
interpreter and the code generators all receive the constant.

Recursion is checked on `Int`. A loop that walks indexes therefore keeps an
`Int` count of the steps left beside its `Int64` index, and converts once
before the loop. `last_component` in `Bosatsu/IO/Path` and the readers in
`Bosatsu/Proto/Wire` are written this way.

Single-element updates on Array complete the same hot path. Zafu's hash
map and vector build each insert, removal and append from slices and
`concat_all_Array`, which allocates about ten, six and seven objects where
two suffice. Add `insert_or_self_Array(xs, i, item)`,
`remove_or_self_Array(xs, i)` and `append_Array(xs, item)`. The first two
return `xs` for an index out of range, like `set_or_self_Array`. An insert
accepts `length_Array(xs)` as its index. The checked `insert_Array` and
`remove_Array` return an `Option` like `set_Array`. All four fixed-width
reads also have checked wrappers returning `Option[Int64]`. The 64-bit
`_map` fallbacks receive the original index on a miss.

A result too long for the runtime to represent is a failure to allocate,
not an empty value. `tabulate_Array`, `tabulate_Bytes`, `flat_map_Array`,
`concat_all_Array`, `concat_all_Bytes` and the single-element inserts
report the length and the limit and stop the program, as String operations
do. A count of zero or less still gives the empty value. The C runtime
stores an Array or Bytes length as a `size_t`, so that its limit is
available memory, which also removes the empty result that
`string_to_utf8_Bytes` gave for a String over 2^31 bytes. The JVM and
JavaScript evaluator keeps its limit of 2^31 - 1 items, and Python has
none.

In the C runtime an Array and a Bytes are each a two-word header: a
pointer to the first item and a length. A slice points at its first item
inside the storage it shares, so there is no offset to add on each read.
The header takes the collector's smallest cell of 16 bytes, as it did in
version 9 with two 32-bit fields, where a 64-bit offset and length would
take 32. The collector has to honor a pointer into the middle of an
allocation, which is its default and was already needed by a Bytes made
from a String slice. `BSTS_GC_INIT()` now asks for it.

The generated C records the required `BSTS_RUNTIME_ABI` in a static
assertion. The runtime uses that version in its initialization symbol,
so a stale archive fails to link even with the right headers. Bump the
number in `bosatsu_runtime.h` and `ClangGen` when breaking the contract.

The two layouts, declared in `bosatsu_ext_Bosatsu_l_Array.h` and
`bosatsu_ext_Bosatsu_l_Bytes.h`, are part of the runtime's interface.
Generated code may read the pointer and the length, which keeps open
compiling a fold or a map over a known function to a loop over the items,
without a change to the runtime. Both `data` pointers are `const`: the
items are never written once Bosatsu code can see the value. The header
is the only form of an Array. A Bytes has a second one, described below.

A String that is not an immediate has the same two-word header, a pointer
to its bytes and a length. Version 9 used three words: a length with a
flag bit, then either an offset and a pointer or 16 bytes held inline.
The offset goes for the reason it went from Array and Bytes. Without it
the inline form could hold 8 bytes, and a String of up to 5 is already an
immediate, so the inline form goes too. A String the runtime builds puts
its bytes straight after its header, in one allocation that the collector
does not scan. On the collector built for releases:

| String | Version 9 | Version 10 |
|---|---|---|
| Built, 6 to 15 bytes | 32 bytes, one allocation | 32 bytes, one allocation |
| Built, 16 bytes | 32 bytes, one allocation | 48 bytes, one allocation |
| Built, 17 to 31 bytes | 64 bytes, two allocations | 48 bytes, one allocation |
| Built, 64 bytes | 112 bytes, two allocations | 96 bytes, one allocation |
| Substring of 16 bytes or more | 32 bytes | 16 bytes |
| Static literal over 5 bytes | 24 bytes and the text | 16 bytes and the text |

Building a 24-byte String takes about 16 ns where it took 26, and a
million of them fill 67 MiB of heap where they filled 83. A substring of
at most 15 bytes is still copied, so that a few bytes do not keep a large
String alive.

A Bytes of at most 5 bytes is an immediate, with the encoding of a tiny
String. Parsers and encoders make many such values: a field key, a
length prefix, the four bytes of a number. Each one took a 16-byte
header, and the empty value took one too. On the release collector:

| Operation | Before | Now |
|---|---|---|
| `slice_Bytes` of 4 bytes | 16 bytes, 7.0 ns | no allocation, 2.5 ns |
| `string_to_utf8_Bytes` of 3 bytes | 32 bytes, 18 ns | no allocation, 1.6 ns |
| `concat_all_Bytes` of 1 and 2 bytes | 32 bytes, 19 ns | no allocation, 9.7 ns |
| `get_or_Bytes` on 1 KiB | 0.50 ns | 0.55 ns |
| `foldl_Bytes` over 1 KiB | 965 ns | 969 ns |

A short String and its UTF-8 bytes are the same word, so converting
between them costs a validity check and nothing else. C code that reads
a Bytes takes its bytes with `bsts_bytes_view`, which handles both forms.
For an immediate the view points into the variable that holds the word,
so IO code that writes over several steps takes the view again at each
step and does not keep the pointer.

The rule all three layouts rest on is in `bosatsu_runtime.h` under
"Pointers into the middle of an allocation": nothing turns the collector's
interior-pointer mode off, storage that a slice can point into does not
come from the collector's `ignore_off_page` allocators, and a header never
holds the address just past a buffer's last item.

`Int64` arithmetic follows the laws of `Int`. `div_Int64` is floor
division and `a = b * div_Int64(a, b) + mod_Int64(a, b)` in wrapping
arithmetic. Dividing by zero gives zero with a remainder of `a`, and
`min_value_Int64` divided by -1 wraps to `min_value_Int64` with a
remainder of zero. In C every `Int64` external but the two checked
conversions is an inline function in the package's header, so `add_Int64`,
`sub_Int64` and `mul_Int64` compile to one instruction and the others to
a short sequence with no call.

### Move or retire exports

| Existing export | Migration | Matches |
|---|---|---:|
| `Proto/Wire.if_Some` | Move to `Bosatsu/Option` as the single option bind for `<-`. Wire and Json import it. Remove Json's local copy. | 17 |
| `Char.is_digit` and `is_hex` | Use `is_ascii_digit` and `is_ascii_hex`. The accepted characters are identical and the scope is explicit. | 6, 7 |
| `Eval.true_Eval`, `false_Eval`, `zero_Eval`, `one_Eval` and `unit_Eval` | Use `done(value)`. Keep allocation sharing private. No workspace caller imports these constants. | 2, 2, 3, 2, 3 |
| `IO/Std.read_stdin_utf8_bytes(n)` | Use `read_utf8(stdin, n)` for positive `n`. Code relying on the wrapper should map a zero limit to one and `None` at EOF to `""`. Keep `read_line` and `read_all_stdin`. | 2 |

Keep `read_utf8(h, max_chars)`. A positive limit bounds the number of
Unicode scalars. One scalar can take four bytes. Short reads are legal,
and a caller reading the whole stream must loop until `None`. The initial
buffer sizes differ across backends. Neither a byte limit nor a fixed
8192-byte cap belongs in the public contract.

### Keep distinct entry points

- Keep `spawn` for inherited settings. Add `command(program, args)` for an
  inherited working directory and environment. Define `spawn` in Bosatsu as
  `spawn_command(command(program, args), stdio)` and retire the extra native
  entry point in all four runtimes. Keep `with_process` for an `IOError`
  callback and `with_command` for callers distinguishing launch and cleanup.
- Keep the distinct ownership and cancellation contracts of the scoped File,
  Handle and Concurrent helpers. Keep the specialized Float64 Array reductions
  with their tested prefix and signed-zero semantics. Json's `Optional` and
  `Nullable` distinguish an absent field from an explicit null.
- Retain the Float64 forwards (`addf`, `subf`, `mulf`, `divf`, `cmp_Float64`,
  `eq_Float64`) and Char forwards (`char_to_Int`, `int_to_Char`, `cmp_Char`).
  New packages export their own operations. Callers can select Predef names
  directly, including `from Bosatsu/Predef import add as operator +`.

### First public List and Option packages

Use the [export allowlist](2224-remove-unneeded-packages-from-exports.md).
An operation earns a place if it unlocks an opaque value, replaces work
repeated across unrelated packages, or gives an everyday operation a single
reliable contract. Prefer an equally clear and efficient expression in the
language when one exists. Keep Nat, the Bool helpers, generic traversal
machinery, alternative collections and test utilities private.

#### Bosatsu/List

| Existing or proposed operation | Decision |
|---|---|
| `eq_List`, `get_List`, `set_List` | Export unchanged. Seven workspace files import `eq_List`. Invalid indices return `None` for get and set. |
| `exists`, `for_all`, `zip` | Export as `exists_List`, `for_all_List`, `zip_List`. Short-circuit the predicates. Zip stops at the shorter input. |
| `find_List` | Return the first matching element as an option and stop there. |
| `split_at_List(xs, n)`, `take_List`, `drop_List` | Clamp counts to the endpoints. Split in one pass, share the suffix and let drop skip allocating the discarded prefix. |
| `partition_List(xs, pred)` | Return matches first and the rest second, preserving order in both. `partition_String` keeps its separator contract. |
| `sort(ord, xs)` | Publish `sort_List(xs, cmp)` with the same plain `(a, a) -> Comparison` argument as `sort_Array`. Use a stable merge sort. |
| `size` | Drop the Nat-valued export and the corresponding `exposes` declaration. Use Predef's `length_List`. |
| `any` → `any_List` | Export a short-circuiting check for `List[Bool]`, with `False` for an empty list. |
| `sum` → `sum_List` | Omit. Use `xs.foldl_List(0, add)`. Migrate the existing `sum` import in `Euler/Two`. |
| `head` → `head_List`, `uncons` → `uncons_List`, `filter_List` | Omit. A list pattern handles empty and nonempty cases. A comprehension handles filtering. |
| `last_List`, `zip_with_index_List` | Defer until repeated callers justify specialized traversal or avoiding an intermediate index list. |

Implement sort in List. The existing first-pivot sort does quadratic work
on sorted and all-equal input. Array currently imports List for its tests,
so a List implementation through Array would also introduce a package cycle.

#### Bosatsu/Option

| Export | Contract |
|---|---|
| `eq_Option(eq)(left, right)` | Keep the existing curried equality. |
| `cmp_Option(cmp)(left, right)` | Order `None` before every `Some` and compare two present values with `cmp`. |
| `map_Option(opt, fn)`, `if_Some(opt, fn)` | Map a present value or chain an option-returning function. Skip the callback on `None`. `if_Some` already covers flat-map. |
| `get_or_Option(opt, default: () -> a) -> a` | Evaluate the default only for `None`. |
| `or_else_Option(opt, alternative: () -> Option[a]) -> Option[a]` | Apply the same rule to a fallback option. |

The thunk makes the guarantee part of the API. Inlining and moving an
expression into a branch are conditional optimizations. A fallback here
takes unit because there is no requested index to pass.

## Compatible additions

Start with timestamps, equality and reads. These let callers do things
they cannot express through an opaque type or would otherwise have to
implement repeatedly. Each group can ship independently.

### Time, paths and equality

- Add `instant_to_epoch_nanos`, `epoch_nanos_to_Instant`, `cmp_Instant` and
  `duration_between(start, end)`. The conversions round-trip signed epoch
  nanoseconds. The difference is end minus start. `FileStat` and `now_wall`
  already produce opaque instants.
- Add `cmp_Duration` and `sub_Duration(end, start)` for `now_mono` readings.
  Follow with `add_Duration` and `mul_Duration(d, factor: Int)` for combining
  and scaling delays in nanoseconds. Defer `duration_to_millis` until the
  rounding rule for negative fractional milliseconds is specified.
- Export `eq_Array(eq)` from the existing implementation. Derive `eq_Bytes`
  from `cmp_Bytes` and `eq_Path` from `cmp_Path`. Path equality is lexical.
  Use `same_file` on open handles for file identity. Export `is_absolute`
  with the host-specific Path rules.

### Programs, streams and files

| Package | Add | Contract |
|---|---|---|
| Prog | `traverse(items, fn) -> Prog[e, List[b]]` and `for_each(items, fn) -> Prog[e, Unit]` | Run sequentially in input order and stop at the first error. Collect results only for traverse. [LsExample](../../test_workspace/LsExample.bosatsu) writes this loop by hand. |
| IO/Handle | `read_all_utf8(h) -> Prog[IOError, String]` and `read_line_utf8(h) -> Prog[IOError, Option[String]]` | Borrow the handle. Read to EOF or return one optional line, leaving the next line available. Raise `InvalidUtf8` on invalid input. |
| IO/File | `read_file_bytes(path) -> Prog[IOError, Bytes]` and `read_file_utf8(path) -> Prog[IOError, String]` | Use `with_file(path, Read, ...)` to scope the handle, including on failure. Use `read_all_bytes` or `read_all_utf8`. |

Have `IO/Std.read_line` and `read_all_stdin` delegate to the Handle helpers.
Preserve the current handling of CRLF, an unterminated last line and EOF
before any input. Use a buffered implementation only if switching readers
preserves the next unread byte.

Defer `write_file_utf8` and `write_file_bytes`. `replace_file` already takes
an explicit `CreationMode`. Replacing a private file under
`DefaultPermissions` can change its permissions. Any future shortcut must
make the creation policy explicit. Also defer `default_capture_limits`.
An appropriate deadline and output budget depend on the child and caller.

### Bosatsu/String

| Decision | Names and rationale |
|---|---|
| Add splitting and joining | `split_String(s, sep)` preserves empty fields, including trailing ones, for Path. Define an empty separator to return `[s]`. `join_String(items, sep)` returns `""` for an empty list. |
| Add line handling | `lines_String` recognizes LF and CRLF. Preserve internal blank lines and a final unterminated line. Empty input yields `[]`. A final newline adds no extra line. |
| Add predicates and ASCII transforms | `starts_with_String` and `ends_with_String` match Bytes. `to_ascii_lower_case_String` and `to_ascii_upper_case_String` extend the Char pair. Replace the duplicate ASCII lowering in Path and System. |
| Defer whitespace policy | `trim_String`, `trim_start_String` and `trim_end_String` need a named whitespace set. Json accepts a narrower set than `is_ascii_whitespace`. |
| Defer conveniences | `contains_String` is expressible with `partition_String` for nonempty needles. Revisit `replace_String` with an empty-target and overlap policy. `repeat_String` can use `replicate_List` and `concat_String`. |

### Bosatsu/Num/Int

Add `lt_Int`, `lte_Int`, `gt_Int`, `gte_Int`, `min_Int`, `max_Int`, `abs_Int`
and `negate_Int`. Char, Json and Wire repeat inclusive comparisons. The
remaining operations complete the comparison and sign families and are
useful as function arguments. Keep Predef's existing arithmetic. Omit
duplicate `+`, `-`, `*` and `/` exports here since callers can already
alias `add`, `sub`, `mul` and `div` at import.

## Compiler migration

Predef ships with the compiler. Keep the following names valid throughout
the core 10 work. Introduce the target spellings in a separate compiler
release, retain the old spellings as forwarding definitions for one compiler
release and announce their removal. If coexistence cannot be supported,
defer the migration. None of these names is an external.

| Predef today | Target | Matches | Reason |
|---|---|---:|---|
| `concat` | `concat_List` | 8 | Distinguish list concatenation from `concat_String`. |
| `reverse` | `reverse_List` | 56 | Match `reverse_Array`. |
| `reverse_concat` | `reverse_concat_List` | 5 | Keep the fused list operation in the same family. |
| `items` | `items_Dict` | 51 | Identify the source of the ordered key/value pairs. |
| `add_key` | `set_Dict` | 5 | Name insertion or replacement, including overwriting a binding. |
| `get_key` | `get_Dict` | 6 | Match the optional lookup family. |
| `remove_key` | `remove_Dict` | 4 | Use the same key vocabulary as get and set. |
| `string_Order` | `order_String` | 2 | Name the ordering instance by the type it orders. |

`set_Dict` always returns a dictionary. Indexed updates can return `None`
for a missing position. Keep `range` as the familiar integer entry point
alongside `range_Array` and `range_Char`. Leave the established arithmetic,
logic, `trace`, `build_List` and string-pattern helpers in place.

Consider `length_Dict` and a key-ordered `foldl_Dict` in the compiler work.
Check cached counts against traversal before promising constant time.
[DictTools.merge](../../test_workspace/dicttools.bosatsu) could fold directly
without allocating `items`. Derive keys and values as projections for now.
Leave `eq_Dict` private until its contract specifies whether iteration order
affects equality.

## Implementation and acceptance

1. **Publish the rule.** Link [Naming Bosatsu APIs](../src/main/paradox/naming_conventions.md)
   from the documentation index and language guide. A review should show a
   realistic use, the closest API, and the result of trying a local alias.
2. **Migrate the library.** Apply package and external changes together across
   the JVM, Node, Python and C. Check compiler registrations, generated symbols,
   `exposes` declarations and example imports. Run `ReservedNamesTest` and
   the four runtime suites. Test a noncommutative fold, both bounds on slices,
   empty needles, absent matches and UTF-8 reads split across scalar boundaries.
   For each `Int64` signature test both ends of the 64-bit range as an index
   or count.
3. **Publish the exports.** Update the [allowlist test](../../core/.jvm/src/test/scala/dev/bosatsu/library/LibConfigJvmTest.scala)
   and configuration. At this stage List and Option are public, Nat stays
   private and only Option exports `if_Some`. Migrate workspace consumers.
   Exercise sort stability, empty and uneven splits, short-circuiting, and
   fallback evaluation with optimizations enabled and disabled.
4. **Compile downstream examples.** Update [ProtoToBosatsu](../../core/src/main/scala/dev/bosatsu/protobuf/ProtoToBosatsu.scala)
   for the Bytes package and UTF-8 conversions. Remove `if_Some` from the
   Wire import candidates and import it from Option only when emitted.
   Compile regenerated examples. Update the protobuf and file guides, and
   replace the language guide's local `if_Some` definition with the import.
5. **Release 10.** Publish the package, name, signature and removal tables in
   the migration notes. Test both shared names with `as` in one client.
   No permanent compatibility aliases are needed for the library changes.
   Schedule compatible additions independently.
6. **Migrate Predef separately.** Update `PredefName`, `Matchless` and
   `OperatorHints` references. Replace `SourceConverter`'s literal strings
   for `string_Order` and `add_key` with checked names. Update generated
   `reverse` and `reverse_concat` calls. Exercise dictionary syntax, list
   splices, operator hints and generated clients with both spellings during
   the transition. Publish the compiler migration table before removal.
