# Migrating to core_alpha 10

Use the matching compiler, core library and runtime. Rebuild generated C and
Python code and [regenerate protobuf bindings](generating_protobuf.html).
The C runtime ABI is now 3. Regenerate external headers and update native
definitions and provider manifests that use the default C symbol prefix.
It changed from `___bsts_g_` to `bsts_glob_` for every package, including
Predef, because C reserves names beginning with two underscores. For
example, `___bsts_g_Bosatsu_l_Prog_l_pure` becomes
`bsts_glob_Bosatsu_l_Prog_l_pure`. The compiler uses `bsts_c_` for private
helpers. Custom C symbols must avoid that prefix and leading underscores.

Generated C checks `BSTS_RUNTIME_ABI` in `bosatsu_runtime.h` at compile
time. `BSTS_GC_INIT()` calls a versioned symbol, so linking against an
incompatible runtime archive also fails. Recompile native externals with
the matching installed headers. A C main must call `BSTS_GC_INIT()` before
using Bosatsu values. Use `bsts_string_alloc(len, &out)` to build a fresh
String and finish writing its UTF-8 bytes before sharing it.

Include `bosatsu_runtime.h` to access all value layouts, constructors and
typed callers. Include a package header when calling its external functions.
The runtime includes `bosatsu_decls_generated.h` for you. The allocator
implementations in `bosatsu_generated.h` are private.

- Read multi-field structs and boxed tagless variants as arrays of `BValue`.
  A one-field struct is erased. A one-field variant such as `Some(x)`
  still has its own cell.
- Read a boxed tagged variant through `BSTS_Enum.tag` and `BSTS_Enum.fields`.
  Use the arity of the active variant. The tag occupies the first word.
- Use `call_fnN` at the known arity for any function value. All function
  values point to a `BSTS_Closure`. A function without captures has zero
  slots. For a known C function, declare
  `static const BSTS_Closure step_fn = BSTS_STATIC_FN_INIT(2, step);`
  and pass `BSTS_VALUE_FROM_PTR(&step_fn)`. Static storage keeps the
  pointer valid if the callee saves it. For a function pointer chosen at
  runtime, `alloc_boxed_pure_fnN` allocates a zero-slot closure.
  Remove `BSTS_BOX_PURE_FUNCTIONS` from build flags.
- For a capturing callback, `BSTS_NEW_CLOSURE(arity, count, function)`
  returns a heap-allocated `BSTS_Closure*`. Fill its `count` slots before
  passing it with `BSTS_VALUE_FROM_PTR`. Keep the function pointer and slot
  count fixed. When calling the same callback in a loop, you can prepare
  `const BSTS_Call step = bsts_prepare_call(fn);` once and use
  `call_prepared2(step, acc, item)` for each item. Store or return the
  original function value when it needs to escape.
- The callback passed to `alloc_external` now receives the original payload
  pointer. The garbage collector owns the wrapper.

## Update imports

| Previous import | New import |
|---|---|
| `Bosatsu/Collection/Array` | `Bosatsu/Array` |
| `Bosatsu/IO/Bytes` | `Bosatsu/Bytes` |
| `get_env`, `env_names` from `IO/Core` or `IO/Process` | `Bosatsu/IO/System` |
| `if_Some` from `Bosatsu/Proto/Wire` | `Bosatsu/Option` |

Update `exposes` declarations too. See [Files and directories](files_and_directories.html)
for the rest of the `Bosatsu/IO/Core` split. Use `command(program, args)` to
inherit the working directory and environment. `spawn(program, args, stdio)`
now calls `spawn_command` with those settings.

## Rename calls

The package column omits the `Bosatsu/` prefix.

| Package | Old name | New name |
|---|---|---|
| Bytes | `from_List_Int` | `int_List_to_Bytes` |
| Bytes | `to_List_Int` | `bytes_to_Int_List` |
| Bytes | `from_Array_Int` | `int_Array_to_Bytes` |
| Bytes | `to_Array_Int` | `bytes_to_Int_Array` |
| Bytes | `hex_String` | `bytes_to_hex_String` |
| Bytes | `utf8_bytes_from_String` | `string_to_utf8_Bytes` |
| Bytes | `utf8_bytes_to_String` | `utf8_Bytes_to_String` |
| Bytes | `size_Bytes` | `length_Bytes` |
| Array | `from_List_Array` | `list_to_Array` |
| Array | `to_List_Array` | `array_to_List` |
| Array | `size_Array` | `length_Array` |
| Num/Int64 | `min_i64` | `min_value_Int64` |
| Num/Int64 | `max_i64` | `max_value_Int64` |
| Char | `max_Char` | `max_value_Char` |
| Char | `utf8_len` | `utf8_length` |
| IO/Time | `duration_from_nanos` | `nanos_to_Duration` |
| IO/Time | `duration_from_millis` | `millis_to_Duration` |
| IO/Time | `duration_from_seconds` | `seconds_to_Duration` |
| IO/File | `posix_mode` | `int_to_PosixMode` |
| Eval | `from_Lazy` | `lazy_to_Eval` |
| Prog | `map_err` | `map_error` |
| Prog | `ignore_err` | `ignore_error` |

Byte conversions keep the low eight bits of each integer. Decoding UTF-8
and constructing a POSIX mode can fail. The `FileStat.posix_mode` field
keeps its name.

```bosatsu
from Bosatsu/Bytes import int_List_to_Bytes, bytes_to_Int_List, utf8_Bytes_to_String
from Bosatsu/IO/File import int_to_PosixMode

data = int_List_to_Bytes([-1, 256])
unsigned = bytes_to_Int_List(data)
invalid = utf8_Bytes_to_String(data)
bad_mode = int_to_PosixMode(4096)

test = Assertion(
  (unsigned, invalid, bad_mode) matches ([255, 0], None, None),
  "low bytes, invalid UTF-8 and invalid mode"
)
```

## Adjust protobuf values

Regenerate bindings and update callers of `Bosatsu/Proto/Wire`. Integer fields,
enum numbers and raw numeric bits now use `Int64` from `Bosatsu/Num/Int64`.
Use `int_to_Int64` for checked signed values or `int_low_bits_to_Int64` to keep
the low 64 bits. The [numeric field table](generating_protobuf.html#numeric-fields)
covers unsigned values and 32-bit conversions. Field numbers still use `Int`.
A length-delimited payload may contain at most `0x7fffffff` bytes. Encoding
a larger payload stops with a length error before concatenation. Decoding
an out-of-range length returns `None`.

## Adjust arguments and results

| Previous call | Replacement |
|---|---|
| `foldr_Array(xs, init, fn)` | `foldr_Array(xs, fn, init)`. The callback takes the item first and accumulator second. |
| `get_or_Bytes(bs, i, () -> value)` | `get_or_Bytes(bs, i, _ -> value)`. The fallback receives the requested `Int64` index, even on a slice. |
| `get_map_Bytes(bs, i, default, fn)` | On a miss call `default(i)`. On a hit call only `fn(byte)`. |
| `find_Bytes(bs, needle, start)` | `index_of_Bytes(bs, needle, start)` returns `Some(index)` or `None` for a miss. An empty needle matches at `start` clamped to the range from zero through `length_Bytes(bs)`. |

## Index Bytes with Int64

Bytes now uses `Int64` wherever Array does, and for each byte it reads or
builds. [Choosing Int or Int64](naming_conventions.html#choosing-int-or-int64)
gives the rule. Shift counts and `popcount_Int64` follow it too.

| Function | Change |
|---|---|
| `length_Bytes(bs)` | Returns `Int64`. |
| `get_Bytes`, `get_or_Bytes`, `get_map_Bytes`, `utf8_Char_at`, `index_in_range_Bytes` | Take an `Int64` index. A byte is an `Int64` from 0 through 255. |
| `foldl_Bytes(bs, init, fn)` | Calls `fn(acc, byte)` with an `Int64` byte. |
| `foldr_Bytes(bs, fn, init)` | New. Calls `fn(byte, acc)` from the last byte to the first, like `foldr_Array`. |
| `get_le32_Bytes`, `get_be32_Bytes`, `get_le64_Bytes`, `get_be64_Bytes` | Return `Option[Int64]`. A negative index or too few bytes gives `None`. |
| `get_le32_or_Bytes`, `get_be32_or_Bytes`, `get_le64_map_Bytes`, `get_be64_map_Bytes` | New. Read 4 or 8 bytes at an `Int64` index as one `Int64`. See below. |
| `slice_Bytes(bs, start, end)` | Takes `Int64` bounds. |
| `index_of_Bytes(bs, needle, start)` | Takes an `Int64` start and returns `Option[Int64]`. |
| `shift_left_Int64`, `shift_right_Int64`, `shift_right_unsigned_Int64`, `<<`, `>>` | Take an `Int64` count. |
| `popcount_Int64(x)` | Returns `Int64`. |

Import `int_low_bits_to_Int64 as i64` and write a constant index as
`i64(0)`. The compiler turns that call into a constant. Convert a computed
`Int` once, outside the loop, with `int_to_Int64` or `int_low_bits_to_Int64`,
and convert a result back with `int64_to_Int`.

```bosatsu
from Bosatsu/Bytes import int_List_to_Bytes, get_or_Bytes, length_Bytes
from Bosatsu/Num/Int64 import int_low_bits_to_Int64 as i64, int64_to_Int

data = int_List_to_Bytes([7, 8, 9])
last = get_or_Bytes(data, i64(2), _ -> i64(0))

test = Assertion(
  (int64_to_Int(length_Bytes(data)), int64_to_Int(last)) matches (3, 9),
  "Int64 length and byte"
)
```

`get_le32_or_Bytes(bs, i, default)` reads the four bytes that start at
`i` as one number, with the byte at `i` the least significant.
`get_be32_or_Bytes` reads the byte at `i` as the most significant. Both
give a number from 0 through `0xffffffff`, or `default` when the bytes
are not all in range. `default` is an `Int64`, not a function, so a value
outside that range, such as `i64(-1)`, marks a miss.

Eight bytes are the bits of an `Int64`, and every `Int64` is a possible
read, so no `Int64` can mark a miss.
`get_le64_map_Bytes(bs, i, default, fn)` and `get_be64_map_Bytes` return
`fn` of the number on a hit and `default(i)` on a miss. The fallback
receives the original index, even for a slice. For a checked read use
`get_le64_Bytes(bs, i)` or `get_be64_Bytes(bs, i)`.

```bosatsu
from Bosatsu/Bytes import (
  int_List_to_Bytes,
  get_le32_or_Bytes,
  get_be32_or_Bytes,
  get_le64_map_Bytes,
)
from Bosatsu/Num/Int64 import int_low_bits_to_Int64 as i64, int64_to_Int

header = int_List_to_Bytes([1, 2, 3, 4, 5, 0, 0, 0, 0])
little = get_le32_or_Bytes(header, i64(0), i64(-1))
big = get_be32_or_Bytes(header, i64(0), i64(-1))
# only three bytes are left at index 6
missing = get_le32_or_Bytes(header, i64(6), i64(-1))

def le64(bs, i): get_le64_map_Bytes(bs, i, _ -> None, bits -> Some(int64_to_Int(bits)))

read_test = Assertion(
  (int64_to_Int(little), int64_to_Int(big), int64_to_Int(missing)) matches (0x04030201, 0x01020304, -1),
  "32-bit reads"
)

wide_test = Assertion(
  (le64(header, i64(1)), le64(header, i64(2))) matches (Some(0x05040302), None),
  "64-bit reads"
)
```

`tabulate_Bytes(n, fn)` builds Bytes from an index function and keeps the
low eight bits of each result. `float64_bits_to_Int64` and
`int64_bits_to_Float64` in `Bosatsu/Num/Int64` convert float bits without
going through `Int`. `insert_or_self_Array`, `remove_or_self_Array` and
`append_Array` copy an Array once for a single-element change.
`insert_Array` and `remove_Array` return `None` for invalid indexes, as
`set_Array` does. Inserting at the length appends. For equality, use
`eq_Array(eq_item)(left, right)` or `eq_Bytes(left, right)`.

A result too long for the runtime to represent now stops the program with
a message that names the function, the length and the limit, as running
out of memory does. Before, `tabulate_Array`, `flat_map_Array`,
`concat_all_Array`, `concat_all_Bytes` and `string_to_utf8_Bytes` could
return an empty value instead, depending on the runtime. `range_Array`
and `range_from_Array` also reject positive counts beyond the `Int64`
range. Counts of zero or less still give an empty array.

Recursion is still checked on `Int`. A loop that walks a Bytes or an Array
by index keeps an `Int` count of the steps left and an `Int64` index side
by side, so its body converts nothing:

```bosatsu
from Bosatsu/Bytes import Bytes, get_or_Bytes, length_Bytes, int_List_to_Bytes
from Bosatsu/Num/Int64 import (
  Int64, add_Int64, eq_Int64, int64_to_Int, int_low_bits_to_Int64 as i64,
)

# The index of the first zero byte, or the length when there is none.
def first_zero(bytes: Bytes) -> Int64:
  def go(left: Int, idx: Int64) -> Int64:
    loop left:
      if cmp_Int(left, 0) matches GT:
        if eq_Int64(get_or_Bytes(bytes, idx, _ -> i64(0)), i64(0)): idx
        else: go(left.sub(1), add_Int64(idx, i64(1)))
      else: idx
  go(int64_to_Int(length_Bytes(bytes)), i64(0))

test = Assertion(
  int64_to_Int(first_zero(int_List_to_Bytes([5, 6, 0, 7]))) matches 2,
  "first zero"
)
```

## Replace retired exports

| Previous export | Replacement |
|---|---|
| `Char.is_digit`, `Char.is_hex` | `is_ascii_digit`, `is_ascii_hex` |
| `Eval.true_Eval`, `false_Eval`, `zero_Eval`, `one_Eval`, `unit_Eval` | `done(True)`, `done(False)`, `done(0)`, `done(1)`, `done(())` |
| `IO/Std.read_stdin_utf8_bytes(n)` | `read_utf8(stdin, n)` from `Bosatsu/IO/Handle` for positive `n`. To preserve the wrapper behavior, pass one for zero and map `None` at EOF to `""`. |

A positive `read_utf8` limit counts Unicode scalars. A scalar takes one to four
bytes. A short read can precede more data, so keep reading until `None`.

## Use List and Option

`Bosatsu/List` exports `eq_List`, `get_List`, `set_List`, `zip_List`,
`any_List`, `exists_List`, `for_all_List`, `find_List`, `take_List`,
`drop_List`, `split_at_List`, `partition_List` and `sort_List`.
`any_List` stops at the first `True` in a `List[Bool]` and returns `False`
for an empty list. Counts clamp to the list endpoints. Partition preserves
order on each side. Sort is stable and takes a comparison function, as in
`sort_List(xs, cmp_Int)`. Use Predef's `length_List` for the element count.

`Bosatsu/Option` exports `eq_Option`, `cmp_Option`, `map_Option`, `if_Some`,
`get_or_Option` and `or_else_Option`. `None` orders before every `Some`.
The two fallback functions evaluate their thunk only for `None`.

```bosatsu
from Bosatsu/List import find_List
from Bosatsu/Option import if_Some, get_or_Option

def first_limit(texts):
  text <- find_List(texts, s -> not(eq_String(s, ""))).if_Some()
  string_to_Int(text)

limit = get_or_Option(first_limit(["", "12"]), () -> 1)
```

Use a [local alias](naming_conventions.html) when two imports collide, for
example `from Bosatsu/IO/Process import Null as DevNull` alongside
`from Bosatsu/Json import Null`.

## Use Set

Predef adds `Set`, an immutable set kept in increasing order, with
[literals and comprehensions](language_values.html#set-literals-and-comprehensions)
such as `{2, 3, ..int_Set}`. Braces with bare items did not parse before,
so no existing literal changes meaning. `{}` is still the empty dictionary.

[`Bosatsu/Set`](generated/core_alpha/Bosatsu/Set.html) exports `union_Set`,
`intersection_Set`, `difference_Set`, `symmetric_difference_Set`,
`is_subset_Set`, `eq_Set` and `filter_Set`. Give both sets the same
ordering. The result has the ordering of the left one. `char_Set`,
`int64_Set` and `float64_Set` come from the packages that export the
matching empty dictionaries.

A package that imports the `Set` constructor of `Bosatsu/Json` hides the
new type name, though literals still work. To write `Set[a]` there, import
one of the two [under another name](language_values.html#set-literals-and-comprehensions).

## Use Dict

Predef adds `add_all_Dict` and `remove_all_Dict`, which add a list of
entries or remove a list of keys in one call, and `length_Dict`, which
counts the entries in constant time.

[`Bosatsu/Dict`](generated/core_alpha/Bosatsu/Dict.html) is a new export
with [functions on one or two dictionaries](language_values.html#dictionary-literals-and-comprehensions):
`keys_Dict`, `values_Dict`, `contains_Dict`, `get_or_Dict`, `filter_Dict`,
`union_Dict`, `intersection_Dict`, `difference_Dict`,
`symmetric_difference_Dict`, `is_subset_Dict` and `eq_Dict`. The functions
on two dictionaries follow the rule for sets: give both the same ordering,
and the result has the ordering of the left one.

`eq_Dict` takes an equality function for the values only, as in
`eq_Dict(eq_Int)(left, right)`. It compares keys with the ordering of the
dictionaries, so the direction of that ordering does not change the
result.
