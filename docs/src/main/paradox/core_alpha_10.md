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
  `call_prepared2(step, acc, item)` for each item. In an external defined
  inline in a header, prepare it before the first call the C compiler cannot
  see into, such as an allocation: where the caller has just created the
  closure, the compiler can then inline it into the loop. Store or return
  the original function value when it needs to escape.
- The callback passed to `alloc_external` now receives the original payload
  pointer. The garbage collector owns the wrapper.

Twenty-seven names are now written in Bosatsu, so the package headers no
longer declare a C symbol for them. Bosatsu callers do not change. Native C
that called one must call the function it is defined with, or the runtime
function behind it, such as `bsts_integer_not` or `bsts_integer_equals`.

| Package | Function | Defined with |
|---|---|---|
| Predef | `not_Int` | `sub` |
| Predef | `eq_Int`, `eq_Float64`, `eq_Char` | `cmp_Int`, `cmp_Float64` and `cmp_Char` matching `EQ` |
| Predef | `cmp_Char` | `cmp_Int` of `char_to_Int` |
| Predef | `subf` | `addf` and `mulf` |
| Predef | `gcd_Int` | A loop over `mod_Int` |
| Predef | `uncons_String`, `tail_or_empty_String` | A string pattern |
| Array | `empty_Array` | `list_to_Array([])` |
| Array | `array_to_List` | `foldr_Array` |
| Array | `get_or_else_Array` | `get_map_Array` |
| Array | `sumf_Array`, `sumsqf_Array`, `dotf_Array` | `zip_sumf_Array` |
| Array | `append_Array` | `insert_or_self_Array` |
| Bytes | `bytes_to_Int_List` | `foldr_Bytes` |
| Bytes | `get_or_else_Bytes` | `get_map_Bytes` |
| Num/Float64 | `copysign` | The bits of both arguments |
| Num/Float64 | `abs` | `copysign` |
| Num/Float64 | `is_nan` | `eq_Float64` |
| Num/Float64 | `is_infinite` | `abs` and `float64_bits_to_Int64` |
| Num/Float64 | `int_bits_to_Float64` | `int64_bits_to_Float64` |
| Num/Int64 | `or_Int64`, `xor_Int64` | `add_Int64`, `sub_Int64` and `and_Int64` |
| Num/Int64 | `not_Int64` | `sub_Int64` |
| IO/Process | `poll` | `wait_timeout` with a duration of zero |

Compiled to C, `sumsqf_Array` and `dotf_Array` now round each product
before adding it, as the other backends always did. On a machine with a
fused multiply-add, such as arm64, the last bit of a result can differ from
core_alpha 9.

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

The package column omits the `Bosatsu/` prefix. No old name is kept as an
alias. The [naming guide](naming_conventions.html) gives the rules behind
the new names.

| Package | Old name | New name |
|---|---|---|
| Predef | `add_key` | `add_Dict` |
| Predef | `get_key` | `get_Dict` |
| Predef | `remove_key` | `remove_Dict` |
| Predef | `items` | `items_Dict` |
| Predef | `reverse` | `reverse_List` |
| Predef | `reverse_concat` | `reverse_concat_List` |
| Predef | `concat` | `concat_List` |
| Predef | `concat_String` | `concat_all_String` |
| Predef | `div_mod` | `divmod` |
| Bytes | `from_List_Int` | `int_List_to_Bytes` |
| Bytes | `to_List_Int` | `bytes_to_Int_List` |
| Bytes | `from_Array_Int` | `int_Array_to_Bytes` |
| Bytes | `to_Array_Int` | `bytes_to_Int_Array` |
| Bytes | `hex_String` | `bytes_to_hex_String` |
| Bytes | `utf8_bytes_from_String` | `string_to_utf8_Bytes` |
| Bytes | `utf8_bytes_to_String` | `utf8_Bytes_to_String` |
| Bytes | `size_Bytes` | `length_Bytes` |
| Bytes | `utf8_Char_at` | `get_utf8_Char_Bytes` |
| Array | `from_List_Array` | `list_to_Array` |
| Array | `to_List_Array` | `array_to_List` |
| Array | `size_Array` | `length_Array` |
| Array | `string_to_Int_Array` | `string_to_code_point_Array` |
| Array | `int_Array_to_String` | `code_point_Array_to_String` |
| Num/Int64 | `min_i64` | `min_value_Int64` |
| Num/Int64 | `max_i64` | `max_value_Int64` |
| Char | `max_Char` | `max_value_Char` |
| Char | `utf8_len` | `utf8_length` |
| Char | `to_ascii_lower_case` | `to_ascii_lower` |
| Char | `to_ascii_upper_case` | `to_ascii_upper` |
| Char | `string_to_Int_List` | `string_to_code_point_List` |
| Char | `int_List_to_String` | `code_point_List_to_String` |
| Num/Float64 | `copy_sign` | `copysign` |
| IO/Time | `duration_from_nanos` | `nanos_to_Duration` |
| IO/Time | `duration_from_millis` | `millis_to_Duration` |
| IO/Time | `duration_from_seconds` | `seconds_to_Duration` |
| IO/File | `posix_mode` | `int_to_PosixMode` |
| IO/Error | `AccessDenied` | `PermissionDenied` |
| Json | `parse_Json` | `string_to_Json` |
| Json | `render_Json` | `json_to_String` |
| Json | `Set`, the constructor of `Optional` | `Present` |
| Eval | `from_Lazy` | `lazy_to_Eval` |
| Prog | `map_err` | `map_error` |
| Prog | `ignore_err` | `ignore_error` |
| Prog | `observe` | `black_box` |
| Prog | `update` | `modify` |
| Prog | `modify` | `update` |
| Proto/Wire | `encode_varint_u64` | `varint_to_Bytes` |
| Proto/Wire | `encode_fixed32` | `fixed32_to_Bytes` |
| Proto/Wire | `encode_fixed64` | `fixed64_to_Bytes` |
| Proto/Wire | `encode_fixed32_bits`, `encode_fixed64_bits`, `encode_sfixed32_bits`, `encode_sfixed64_bits`, `encode_double_bits`, `encode_float_bits` | The same name without `_bits`, such as `encode_fixed32` |

Four old names now belong to a different function. A call you miss does
not type check.

- In `Bosatsu/Prog`, `update` and `modify` trade names, so rename one of
  them through a temporary name. `update(v, fn)` now takes `fn: a -> a` and
  returns `()`. `modify(v, fn)` takes `fn: a -> (a, b)` and returns the `b`.
- In `Bosatsu/Proto/Wire`, rename `encode_fixed32` and `encode_fixed64`
  before the names that end in `_bits`. The functions that return `Bytes`
  are now `fixed32_to_Bytes` and `fixed64_to_Bytes`. `encode_fixed32` and
  `encode_fixed64` return the `Int64` bits for `field_fixed32` and
  `field_fixed64`.

`concat_List` joins two lists and `concat_all_String` joins a list of
strings. Predef adds `concat_all_List`, which joins a list of lists.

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
| `get_or_Bytes(bs, i, () -> value)` | `get_or_Bytes(bs, i, value)` when the fallback is a plain `Int64`, or `get_or_else_Bytes(bs, i, _ -> value)` to compute it only on a miss. The function receives the requested `Int64` index, even on a slice. |
| `get_or_Array(xs, i, _ -> value)` | `get_or_Array(xs, i, value)` when the fallback is a plain value, or `get_or_else_Array(xs, i, fn)` to keep the function. |
| `range_from_Array(start, n)` | `range_from_Array(start, add(start, n))`. The second argument is now the end, which the result leaves out, as in Python's `range(start, stop)`. The types are the same as before, so the compiler does not report an old call. |
| `get_map_Bytes(bs, i, default, fn)` | On a miss call `default(i)`. On a hit call only `fn(byte)`. |
| `find_Bytes(bs, needle, start)` | `index_of_Bytes(bs, needle, start)` returns `Some(index)` or `None` for a miss. An empty needle matches at `start` clamped to the range from zero through `length_Bytes(bs)`. |

## Index Bytes with Int64

Bytes now uses `Int64` wherever Array does, and for each byte it reads or
builds. [Choosing Int or Int64](naming_conventions.html#choosing-int-or-int64)
gives the rule. Shift counts and `popcount_Int64` follow it too.

| Function | Change |
|---|---|
| `length_Bytes(bs)` | Returns `Int64`. |
| `get_Bytes`, `get_or_Bytes`, `get_or_else_Bytes`, `get_map_Bytes`, `get_utf8_Char_Bytes`, `index_in_range_Bytes` | Take an `Int64` index. A byte is an `Int64` from 0 through 255. |
| `foldl_Bytes(bs, init, fn)` | Calls `fn(acc, byte)` with an `Int64` byte. |
| `foldr_Bytes(bs, fn, init)` | New. Calls `fn(byte, acc)` from the last byte to the first, like `foldr_Array`. |
| `get_le16_Bytes`, `get_be16_Bytes`, `get_le32_Bytes`, `get_be32_Bytes`, `get_le64_Bytes`, `get_be64_Bytes` | Return `Option[Int64]`. A negative index or too few bytes gives `None`. |
| `get_le16_or_Bytes`, `get_be16_or_Bytes`, `get_le32_or_Bytes`, `get_be32_or_Bytes` | Read 2 or 4 bytes as an unsigned number. A miss returns the supplied `Int64`. |
| `get_le64_map_Bytes`, `get_be64_map_Bytes` | Read 8 bytes as an `Int64`. Call one function on a hit and another on a miss. |
| `get_le64_Array_Bytes`, `get_be64_Array_Bytes` | Read up to a given number of complete 8-byte words into an `Array[Int64]`. |
| `slice_Bytes(bs, start, end)` | Takes `Int64` bounds. |
| `index_of_Bytes(bs, needle, start)` | Takes an `Int64` start and returns `Option[Int64]`. |
| `shift_left_Int64`, `shift_right_Int64`, `shift_right_unsigned_Int64`, `<<`, `>>` | Take an `Int64` count. |
| `popcount_Int64(x)` | Returns `Int64`. |

Write a constant index as `0i64`. Convert a computed
`Int` once, outside the loop, with `int_to_Int64` or `int_low_bits_to_Int64`,
and convert a result back with `int64_to_Int`.

```bosatsu
from Bosatsu/Bytes import int_List_to_Bytes, get_or_Bytes, length_Bytes
from Bosatsu/Num/Int64 import int64_to_Int

data = int_List_to_Bytes([7, 8, 9])
last = get_or_Bytes(data, 2i64, 0i64)

test = Assertion(
  (int64_to_Int(length_Bytes(data)), int64_to_Int(last)) matches (3, 9),
  "Int64 length and byte"
)
```

The index `i` counts bytes from the start of `bs`, even on a slice.
`get_le16_or_Bytes(bs, i, default)` reads two bytes with the least
significant byte first. `get_be16_or_Bytes` reads the most significant
byte first. Both give a number from 0 through `0xffff`.
`get_le32_or_Bytes` and `get_be32_or_Bytes` read four bytes and give
0 through `0xffffffff`. All four functions return `default` if any byte
is out of range, so `-1i64` marks a miss without building an `Option`.

Eight bytes are the bits of an `Int64`, and every `Int64` is a possible
read, so no `Int64` can mark a miss.
`get_le64_map_Bytes(bs, i, default, fn)` and `get_be64_map_Bytes` return
`fn` of the number on a hit and `default(i)` on a miss. The fallback
receives the original index, even for a slice. For a checked read use
`get_le64_Bytes(bs, i)` or `get_be64_Bytes(bs, i)`.

```bosatsu
from Bosatsu/Bytes import (
  int_List_to_Bytes,
  get_le16_or_Bytes,
  get_be16_or_Bytes,
  get_le32_or_Bytes,
  get_be32_or_Bytes,
  get_le64_map_Bytes,
)
from Bosatsu/Num/Int64 import int64_to_Int

header = int_List_to_Bytes([1, 2, 3, 4, 5, 0, 0, 0, 0])
little = get_le32_or_Bytes(header, 0i64, -1i64)
big = get_be32_or_Bytes(header, 0i64, -1i64)
# only three bytes are left at index 6
missing = get_le32_or_Bytes(header, 6i64, -1i64)

def le64(bs, i): get_le64_map_Bytes(bs, i, _ -> None, bits -> Some(int64_to_Int(bits)))

short_test = Assertion(
  (get_le16_or_Bytes(header, 1i64, -1i64), get_be16_or_Bytes(header, 1i64, -1i64)) matches (0x0302i64, 0x0203i64),
  "16-bit reads at byte offset 1"
)

read_test = Assertion(
  (int64_to_Int(little), int64_to_Int(big), int64_to_Int(missing)) matches (0x04030201, 0x01020304, -1),
  "32-bit reads"
)

wide_test = Assertion(
  (le64(header, 1i64), le64(header, 2i64)) matches (Some(0x05040302), None),
  "64-bit reads"
)

tests = TestSuite("Word reads", [short_test, read_test, wide_test])
```

Use `get_le64_Array_Bytes(bs, offset, max_words)` or
`get_be64_Array_Bytes(bs, offset, max_words)` to read consecutive 64-bit
words. The offset counts bytes from the start of `bs` and may be unaligned.
The limit counts words. For example, a 19-byte input with offset `2i64`
and limit `3i64` gives two words and skips the final byte. An invalid
offset, a nonpositive limit or fewer than eight bytes left gives an empty
array. These functions keep the same bits as the single-word readers and
avoid building an `Option` for each word.

For 16- or 32-bit words, count the complete words left after the byte
offset, then cap that count before calling `tabulate_Array`. This avoids
overflow even when `max_words` is the largest `Int64`. An invalid offset,
a nonpositive limit or less than one complete word gives an empty array.

```bosatsu
from Bosatsu/Array import Array, array_to_List, empty_Array, tabulate_Array
from Bosatsu/Bytes import Bytes, get_le16_or_Bytes, index_in_range_Bytes, int_List_to_Bytes, length_Bytes
from Bosatsu/Num/Int64 import Int64, cmp_Int64, operator +, operator -, operator *, operator /

def le16_words(bs: Bytes, offset: Int64, max_words: Int64) -> Array[Int64]:
  if index_in_range_Bytes(bs, offset):
    available = (length_Bytes(bs) - offset) / 2i64
    count = max_words if cmp_Int64(max_words, available) matches LT else available
    tabulate_Array(count, i -> get_le16_or_Bytes(bs, offset + i * 2i64, -1i64))
  else:
    empty_Array

data = int_List_to_Bytes([0, 1, 2, 3, 4, 5])
test = Assertion(
  array_to_List(le16_words(data, 1i64, 3i64)) matches [0x0201i64, 0x0403i64],
  "skip the first byte and ignore the last incomplete word"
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
and `range_from_Array` also reject a range with more items than an `Int64`
can count. A range with no items still gives an empty array.

You can [recur directly on an `Int64` index](language_recursion.html#counting-with-int64).
A guard that checks the index against the length ensures the next index
is strictly larger.

```bosatsu
from Bosatsu/Bytes import Bytes, get_or_Bytes, length_Bytes, int_List_to_Bytes
from Bosatsu/Num/Int64 import Int64, add_Int64, cmp_Int64

# The index of the first zero byte, or the length when there is none.
def first_zero(bytes: Bytes) -> Int64:
  size = length_Bytes(bytes)
  def go(idx: Int64) -> Int64:
    loop idx:
      if cmp_Int64(idx, size) matches LT:
        if get_or_Bytes(bytes, idx, 0i64) matches 0i64: idx
        else: go(add_Int64(idx, 1i64))
      else: idx
  go(0i64)

test = Assertion(
  first_zero(int_List_to_Bytes([5, 6, 0, 7])) matches 2i64,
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
`any_List`, `all_List`, `find_List`, `take_List`, `drop_List`,
`split_at_List`, `partition_List` and `sort_List`. `any_List(xs, pred)` and
`all_List(xs, pred)` test the items with a predicate and stop at the first
item that decides the answer. For an empty list `any_List` is `False` and
`all_List` is `True`. They replace `exists(xs, pred)` and
`for_all(xs, pred)` from version 9, and `any(flags)` becomes
`any_List(flags, flag -> flag)`. Counts clamp to the list endpoints. Partition preserves
order on each side. Sort is stable and takes a comparison function, as in
`sort_List(xs, cmp_Int)`. Use Predef's `length_List` for the element count.

`Bosatsu/Option` exports `eq_Option`, `cmp_Option`, `map_Option`, `if_Some`,
`get_or_Option`, `get_or_else_Option` and `or_else_Option`. `None` orders
before every `Some`. `get_or_Option(opt, value)` takes a plain value.
`get_or_else_Option` and `or_else_Option` take a thunk and call it only
for `None`.

```bosatsu
from Bosatsu/List import find_List
from Bosatsu/Option import if_Some, get_or_Option

def first_limit(texts):
  text <- find_List(texts, s -> not(eq_String(s, ""))).if_Some()
  string_to_Int(text)

limit = get_or_Option(first_limit(["", "12"]), 1)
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

The constructor of `Optional` in `Bosatsu/Json` that was named `Set` is
now `Present`, so importing it no longer hides the new type name.

## Use Dict

Predef adds `add_all_Dict` and `remove_all_Dict`, which add a list of
entries or remove a list of keys in one call, and `length_Dict`, which
counts the entries in constant time.

[`Bosatsu/Dict`](generated/core_alpha/Bosatsu/Dict.html) is a new export
with [functions on one or two dictionaries](language_values.html#dictionary-literals-and-comprehensions):
`keys_Dict`, `values_Dict`, `contains_Dict`, `get_or_Dict`,
`get_or_else_Dict`, `filter_Dict`, `union_Dict`, `intersection_Dict`,
`difference_Dict`, `symmetric_difference_Dict`, `is_subset_Dict` and
`eq_Dict`. `get_or_Dict(dict, key, value)` takes a plain fallback, and
`get_or_else_Dict(dict, key, fn)` calls `fn(key)` for a missing key. The functions
on two dictionaries follow the rule for sets: give both the same ordering,
and the result has the ordering of the left one.

`eq_Dict` takes an equality function for the values only, as in
`eq_Dict(eq_Int)(left, right)`. It compares keys with the ordering of the
dictionaries, so the direction of that ordering does not change the
result.
