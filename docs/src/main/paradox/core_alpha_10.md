# Migrating to core_alpha 10

Use the matching compiler, core library and runtime. Rebuild generated C and
Python code and [regenerate protobuf bindings](generating_protobuf.html).
Every C external in a moved package has a new symbol. Predef names stay the same.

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

## Adjust arguments and results

| Previous call | Replacement |
|---|---|
| `foldr_Array(xs, init, fn)` | `foldr_Array(xs, fn, init)`. The callback takes the item first and accumulator second. |
| `get_or_Bytes(bs, i, () -> value)` | `get_or_Bytes(bs, i, _ -> value)`. The fallback receives the requested `Int` index, even on a slice. |
| `get_map_Bytes(bs, i, default, fn)` | On a miss call `default(i)`. On a hit call only `fn(byte)`. |
| `find_Bytes(bs, needle, start)` | `index_of_Bytes(bs, needle, start)` returns `Some(index)` or `None` for a miss. An empty needle matches at `start` clamped to the range from zero through `length_Bytes(bs)`. |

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
