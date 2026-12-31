# Externals in Predef and core_alpha

An `external` is a name with a type and no Bosatsu definition. Each one is
written by hand for every runtime: the evaluator on the JVM and on
Scala.js, Python and C. The copies have to agree, and no part of the
compiler checks that they do. So an external needs a reason, and this page
records the reason for each of the 221 in
[Predef](https://github.com/johnynek/bosatsu/blob/main/core/src/main/resources/bosatsu/predef.bosatsu)
and [test_workspace](https://github.com/johnynek/bosatsu/tree/main/test_workspace).

`ExternalsDocTest` compares this page with the sources. It fails when an
external is added or removed and the tables below are not updated.

## Reasons

The two counts are the externals a program can reach without `Prog` and
the ones it can reach only through `Prog`. The split is described
[below](#the-externals).

| Reason | Without Prog | With Prog | Meaning |
|---|---|---|---|
| `kernel` | 39 | 0 | A built-in type, or an operation on one that has no definition from the other externals at the same cost in time and memory. |
| `host` | 1 | 62 | A request to the operating system or the host: files, processes, the environment, clocks, the terminal, random bytes. |
| `math` | 18 | 0 | A function of the host's math library, or a conversion between `Float64` and text. |
| `runtime` | 0 | 15 | A constructor of `Prog`, `Var` or `Fiber` that the run loop interprets. |
| `effect` | 4 | 2 | A pure type with an effect behind it: a memo cell, a log line, another thread. |
| `totality` | 1 | 1 | A loop that the recursion checker cannot show to end. |
| `abort` | 2 | 0 | A function that stops the program and never returns. |
| `compiler` | 7 | 0 | Has a definition that compiles to the same code, but the compiler refers to the name. |
| `speed` | 63 | 6 | Has a definition from other externals. It stays external because the definition compiles to slower code. |
| Total | 135 | 86 | |

Only the last two can shrink without a change to the language. What each of
the others would need:

- `kernel`: a way to describe a machine representation in Bosatsu, such as
  a word or a block of memory, with operations on it. That moves the same
  code from the four runtimes into the four backends. The choice of kernel
  is not unique. `mul` could be a loop of additions and `tabulate_Array`
  could go through a list. An operation is in the kernel when any such
  definition changes its cost by more than a constant.
- `host`: nothing removes these. The set can be made smaller by replacing
  several calls with one more general call.
- `math`: a port of a math library and of a shortest round-trip printer to
  Bosatsu. Every backend would then give the same bits, which they do not
  promise today. It would be slower without fused multiply-add and a
  hardware square root.
- `runtime`: `Prog` could be an enum if the variance solver accepted a
  field of type `(a -> Prog[e, r]) -> (a -> Prog[e, r])`, which
  `apply_fix` needs. `Var` and fibers need mutation and threads, which the
  language leaves out on purpose.
- `effect`: these are external by design. `Lazy` needs a cell that is
  written once, `trace` writes a line, `black_box` hides a value from the
  optimizer and `compute` uses another thread.
- `totality`: a termination proof that the checker accepts. For
  `eval_loop` the proof that enough fuel exists is in
  [Lean](https://github.com/johnynek/bosatsu/blob/main/lean_proofs/LeanProofs/EvalFuelExistence.lean)
  and not in Bosatsu. `apply_fix` builds a program that may run forever.
- `abort`: a type with no values that the checker knows about, so that a
  call can stand where any type is expected.

## The externals

In each table a row lists the externals that share a reason. The second
column is one of the reasons above.

### Without Prog

A backend for programs that never create or run a `Prog` value needs at
most these 135. None of them has `Prog` in its type, and none of these
packages imports `Bosatsu/Prog`. A program needs only the externals of the
packages it uses, directly or through another package, and every program
uses Predef.

Of these, 70 have the reason `speed` or `compiler`. If each of those
became a definition, 65 would remain: the other rows of the Without Prog
column above.

| Package | Externals | `speed` or `compiler` |
|---|---|---|
| Bosatsu/Predef | 32 | 10 |
| Bosatsu/Num/Int64 | 22 | 17 |
| Bosatsu/Num/Float64 | 25 | 6 |
| Bosatsu/Array | 23 | 16 |
| Bosatsu/Bytes | 27 | 21 |
| Bosatsu/Lazy | 3 | 0 |
| Bosatsu/Eval | 1 | 0 |
| Bosatsu/Proto/Wire | 1 | 0 |
| Bosatsu/IO/Path | 1 | 0 |

#### Bosatsu/Predef

| External | Reason | Note |
|---|---|---|
| `Int`, `Float64`, `String`, `Char` | kernel | The types of the literals. |
| `add`, `mul`, `div`, `cmp_Int` | kernel | Arithmetic and order on integers of any size. |
| `and_Int`, `shift_left_Int`, `popcount_Int` | kernel | A definition from arithmetic works one bit at a time, or multiplies by a power of two that it has to compute first. |
| `addf`, `mulf`, `divf`, `cmp_Float64` | kernel | |
| `char_to_String`, `char_to_Int`, `int_to_Char`, `concat_all_String` | kernel | String interpolation compiles to `concat_all_String`. |
| `partition_String`, `rpartition_String` | kernel | A pattern can search for a literal only. These search for a string that is a value. |
| `sub` | compiler | `add(a, mul(b, -1))` compiles to the same 11 instructions. The normalizer rewrites that expression to `sub`, so the definition would call itself. |
| `shift_right_Int` | compiler | A division by a power of two. The normalizer rewrites such a division to this name. |
| `mod_Int` | speed | `sub(a, mul(b, div(a, b)))`: 25 → 64 instructions. |
| `divmod` | speed | `(div(a, b), mod_Int(a, b))`: 4 → 66 instructions, and it divides twice. |
| `or_Int`, `xor_Int` | speed | `sub(add(a, b), and_Int(a, b))`, and the same with `and_Int` taken away twice: 4 → 31 and 4 → 48 instructions. |
| `cmp_String` | speed | A loop over both strings one character at a time. The runtime compares bytes. |
| `char_List_to_String` | speed | `concat_all_String` of a list of one-character strings. |
| `int_to_String`, `string_to_Int` | speed | A loop over the digits with `divmod`. |
| `trace` | effect | Writes a line to standard error. |

#### Bosatsu/Num/Int64

| External | Reason | Note |
|---|---|---|
| `Int64` | kernel | |
| `int_low_bits_to_Int64`, `int64_to_Int` | kernel | To and from `Int`. |
| `int64_bits_to_Float64`, `float64_bits_to_Int64` | kernel | The same 64 bits read as the other type. |
| `eq_Int64` | compiler | `cmp_Int64(a, b) matches EQ`: 3 → 3 instructions. |
| `sub_Int64` | compiler | `add_Int64(a, mul_Int64(b, -1i64))`: 2 → 2 instructions. |
| `min_value_Int64`, `max_value_Int64` | compiler | The literals `-9223372036854775808i64` and `9223372036854775807i64`. |
| `mod_Int64` | compiler | `sub_Int64(a, mul_Int64(b, div_Int64(a, b)))`: 17 → 19 instructions, one division in both. |
| `add_Int64`, `mul_Int64`, `div_Int64`, `and_Int64`, `shift_left_Int64`, `shift_right_Int64`, `shift_right_unsigned_Int64`, `popcount_Int64`, `cmp_Int64` | speed | Each is the operation on `Int` between `int64_to_Int` and `int_low_bits_to_Int64`. `Int64` exists to avoid that. |
| `int_to_Int64` | speed | `int_low_bits_to_Int64` and a test that `int64_to_Int` gives the argument back: 14 → 67 instructions. |
| `int64_to_Float64` | speed | `int_to_Float64(int64_to_Int(a))`: 4 → 18 instructions. |
| `float64_to_Int64` | speed | Through `float64_to_Int` and `int_to_Int64`, which is two calls. |

#### Bosatsu/Num/Float64

| External | Reason | Note |
|---|---|---|
| `int_to_Float64` | kernel | |
| `acos`, `asin`, `atan`, `atan2`, `cos`, `cosh`, `exp`, `hypot`, `log`, `log10`, `pow`, `sin`, `sinh`, `sqrt`, `tan`, `tanh` | math | |
| `float64_to_String`, `string_to_Float64` | math | |
| `ceil`, `floor`, `float64_to_Int` | speed | Arithmetic on the exponent and fraction bits. |
| `float64_bits_to_Int` | speed | `int64_to_Int` of the bits, plus 2^64 if negative: 5 → 51 instructions. |
| `float32_bits_to_Float64`, `float64_to_float32_bits` | speed | Arithmetic on the bits, with rounding. |

#### Bosatsu/Array

| External | Reason | Note |
|---|---|---|
| `Array` | kernel | |
| `tabulate_Array`, `list_to_Array`, `length_Array`, `get_map_Array` | kernel | Create, measure and read. |
| `slice_Array` | kernel | Shares the items of its argument, so it takes constant time. |
| `oversized_range` | abort | |
| `foldl_Array`, `map_Array`, `zip_sumf_Array` | speed | Each is its neighbour with an adapter: `foldl_with_index_Array(ary, init, (acc, x, _) -> fn(acc, x))`. See [closures that do not escape](#closures-that-do-not-escape). |
| `foldl_with_index_Array`, `foldr_Array`, `zip_foldl_Array` | speed | A loop of `get_map_Array`. `zip_foldl_Array` as `foldl_with_index_Array` with a read of the other array: 48 → 137 instructions, and two closures allocated for each item. |
| `map_with_index_Array`, `zip_map_Array`, `filter_Array`, `flat_map_Array`, `concat_all_Array`, `char_Array_to_String` | speed | Build a list and convert it, where the runtime fills one buffer. |
| `set_or_self_Array`, `insert_or_self_Array`, `remove_or_self_Array` | speed | `tabulate_Array` over the old array, where the runtime copies memory. `set_or_self_Array`: 5 → 131 instructions. |
| `sort_Array` | speed | A merge sort written with the others. |

#### Bosatsu/Bytes

| External | Reason | Note |
|---|---|---|
| `Bytes` | kernel | |
| `tabulate_Bytes`, `int_List_to_Bytes`, `length_Bytes`, `get_map_Bytes` | kernel | Create, measure and read. |
| `slice_Bytes` | kernel | Shares the bytes of its argument, so it takes constant time. |
| `empty_Bytes` | speed | `int_List_to_Bytes([])`: 2 → 16 instructions. See [constant values](#constant-values). |
| `get_le16_or_Bytes`, `get_be16_or_Bytes`, `get_le32_or_Bytes`, `get_be32_or_Bytes`, `get_le64_map_Bytes`, `get_be64_map_Bytes`, `get64_array_Bytes` | speed | Several reads with `get_map_Bytes`, shifted and joined. 16 bits: 19 → 34 instructions. 32 bits: 19 → 66. |
| `foldl_Bytes`, `foldr_Bytes` | speed | A loop of `get_map_Bytes`. `foldl_Bytes`: 40 → 108 instructions. |
| `cmp_Bytes`, `index_of_Bytes` | speed | A loop that compares one byte at a time, where the runtime compares memory. |
| `starts_with_Bytes`, `ends_with_Bytes` | speed | `cmp_Bytes` of a slice. `starts_with_Bytes`: 31 → 47 instructions, and it allocates the slice. |
| `int_Array_to_Bytes`, `bytes_to_Int_Array`, `concat_all_Bytes`, `bytes_to_hex_String` | speed | `tabulate` over the source, with a call for each item. `bytes_to_Int_Array`: 28 → 149 instructions. `int_Array_to_Bytes`: 28 → 141. |
| `string_to_utf8_Bytes`, `utf8_Bytes_to_String`, `get_utf8_Char_Bytes` | speed | UTF-8 written out with `char_to_Int` and `int_to_Char`. |

#### Bosatsu/Lazy

| External | Reason | Note |
|---|---|---|
| `Lazy`, `lazy`, `get_Lazy` | effect | A cell that is written the first time it is read. |

#### Bosatsu/Eval

| External | Reason | Note |
|---|---|---|
| `eval_loop` | totality | |

#### Bosatsu/Proto/Wire

| External | Reason | Note |
|---|---|---|
| `oversized_payload` | abort | |

#### Bosatsu/IO/Path

| External | Reason | Note |
|---|---|---|
| `path_sep` | host | A `String`, fixed when the program starts. |

### With Prog

These 86 are reached only through `Prog`. Most have `Prog` in their type.
The others are the types `Var`, `Fiber`, `Handle` and `Process` and the
values `stdin`, `stdout` and `stderr`, which only the first kind can use.

#### Bosatsu/Prog

| External | Reason | Note |
|---|---|---|
| `Prog`, `pure`, `raise_error`, `flat_map`, `recover` | runtime | |
| `Var`, `new_var`, `modify` | runtime | |
| `apply_fix` | totality | |
| `black_box` | effect | |
| `get`, `set`, `swap` | speed | Each is a `modify`. See [reads of a Var](#reads-of-a-var). |

#### Bosatsu/Prog/Concurrent

| External | Reason | Note |
|---|---|---|
| `cede`, `Fiber`, `start`, `join_either`, `wait_fiber`, `request_cancel`, `scoped` | runtime | |
| `compute` | effect | Runs a pure function on another thread. |

#### Bosatsu/IO/Handle

| External | Reason | Note |
|---|---|---|
| `Handle`, `stdin`, `stdout`, `stderr`, `read_utf8`, `read_bytes`, `write_bytes`, `flush`, `close` | host | |
| `write_utf8` | speed | `write_bytes(h, string_to_utf8_Bytes(s))`. Not measured. |
| `read_all_bytes`, `copy_bytes` | speed | A loop of `read_bytes` in `Prog`. See [loops of effects](#loops-of-effects). |

#### Bosatsu/IO/File

| External | Reason | Note |
|---|---|---|
| `native_open_file`, `native_open_file_follow`, `native_open_at`, `native_stat`, `native_stat_at`, `native_set_mtime_at`, `native_create_hard_link`, `native_create_hard_link_at`, `native_create_symlink`, `native_create_symlink_at`, `native_read_link`, `native_read_link_at`, `stat_handle`, `same_file`, `canonicalize`, `set_mode`, `set_mtime`, `seek`, `truncate`, `sync`, `native_open_dir`, `native_open_dir_at`, `list_dir`, `list_dir_handle`, `native_create_dir`, `native_create_dir_at`, `native_remove`, `native_remove_at`, `native_rename`, `native_rename_at`, `create_temp_file`, `create_temp_dir` | host | |

#### Bosatsu/IO/Process

| External | Reason | Note |
|---|---|---|
| `Process`, `native_spawn_prepared`, `native_capture_prepared`, `wait`, `terminate`, `kill`, `wait_timeout` | host | |

#### Bosatsu/IO/System

| External | Reason | Note |
|---|---|---|
| `get_env`, `env_names`, `working_dir`, `home_dir`, `hostname`, `process_id`, `available_parallelism`, `native_platform` | host | |

#### Bosatsu/IO/Time

| External | Reason | Note |
|---|---|---|
| `now_wall`, `now_mono`, `sleep` | host | |

#### Bosatsu/IO/Terminal

| External | Reason | Note |
|---|---|---|
| `is_terminal`, `terminal_size` | host | |

#### Bosatsu/IO/Random

| External | Reason | Note |
|---|---|---|
| `random_bytes` | host | |

## Compiler changes that would remove more

Instruction counts on this page are arm64, Apple clang at `-O3 -flto`,
external → Bosatsu definition, measured at commit `ebe184532`. An entry
here is a change that would let the externals it names become definitions
with no loss in C. The last entry is about the evaluator and the Python
backend instead: it would win back part of what a definition costs there.

### Names the compiler refers to

Seven externals have a definition that already compiles to the same code.

- `Int64Intrinsics` lists `eq_Int64`, `sub_Int64`, `min_value_Int64`,
  `max_value_Int64` and `mod_Int64` among the names the recursion checker
  and the constant folder reason about, and it rejects a package that
  defines one of them with `def`. To free them, the checker has to read the
  same facts from a definition: for example by expanding it before a loop
  is lowered to SMT. A loop that counts down with `sub_Int64(n, 1i64)`
  must still pass.
- `TypedExprNormalization` rewrites `add(a, mul(b, -1))` to `sub` and a
  division by a power of two to `shift_right_Int`. To free these two, the
  rewrite has to leave the definition of its own target alone.

Predef's `eq_Int`, `eq_Float64`, `eq_Char` and `cmp_Char` were in the same
position and needed no change. The compiler looks them up by name and does
not ask whether the name is external.

### Closures that do not escape

`foldl_Array(ary, init, fn)` could be
`foldl_with_index_Array(ary, init, (acc, x, _) -> fn(acc, x))`. When `fn`
is a lambda or a top-level function, the callers already compile to the
same code. When `fn` is a variable, the adapter is a closure on the heap:

| External | Instructions | Allocation sites |
|---|---|---|
| `foldl_Array` | 40 → 58 | 0 → 1 |
| `map_Array` | 95 → 100 | 2 → 3 |
| `zip_sumf_Array` | 66 → 67 | 0 → 1 |

The closure does not outlive the call. The C backend cannot know that
about an external. It needs a way to say that an external does not keep its
callback, and then it can put the closure on the stack.

### Reads that cannot miss

`get_map_Array(ary, i, default, fn)` takes one function for an index in
range and one for an index out of range. A loop from zero to
`length_Array(ary)` never takes the second. It still builds both, with an
allocation for each item when `fn` captures a variable, and it still tests
the index. The test of the loop already bounds the index, but Matchless
does not use that.

With it, `get_map_Array` and `get_map_Bytes` could compile to one load.
That frees the folds and comparisons that are loops of reads:
`foldl_with_index_Array`, `foldr_Array`, `zip_foldl_Array`, `foldl_Bytes`,
`foldr_Bytes`, `cmp_Bytes`, `starts_with_Bytes`, `ends_with_Bytes`,
`index_of_Bytes`, and the seven fixed-width reads of `Bosatsu/Bytes`.

There is a second cost. `map_with_index_Array` cannot be
`tabulate_Array(length_Array(ary), i -> get_map_Array(ary, i, ..., fn))`,
because the function for a miss has to return a value of the result type
and has none. Today the definition has to build a list.

### Building without a list or a call for each item

The runtime builds an array or a byte string by filling a buffer or
copying memory. A definition calls a closure for each item through
`tabulate_Array`, or builds a list and converts it. Compiling `tabulate`
with a known function to a loop over a fresh buffer would let clang turn
the plain copies into `memcpy`. That covers `set_or_self_Array`,
`insert_or_self_Array`, `remove_or_self_Array`, `map_with_index_Array`,
`zip_map_Array`, `filter_Array`, `flat_map_Array`, `concat_all_Array`,
`concat_all_Bytes`, `int_Array_to_Bytes`, `bytes_to_Int_Array`,
`char_Array_to_String` and `char_List_to_String`.

### Constant values

A top-level value is built on first use. Each later use loads it and
compares it with a marker. `empty_Bytes` as an external is a constant the
C compiler sees, so `int_List_to_Bytes([])` costs 2 → 16 instructions. A
value whose expression the compiler can evaluate could be emitted as static
data.

`empty_Array` went the other way. The external made a new array on each
use, so the definition, which is built once, is the faster one.

### Integers that fit in a word

`or_Int`, `xor_Int`, `mod_Int` and `divmod` each have a definition of two
or three operations on `Int`. Every operation tests for a small integer
and has its own path for a large one, and the C compiler cannot join them.
The same holds for `Int64` arithmetic written through `Int`, and for
`int_to_Int64`, `int64_to_Float64` and `float64_bits_to_Int`. A range
analysis that keeps a value in a register across several operations would
help all of them. It is a large change for a small gain.

### A literal argument of a definition

Matchless folds an operation on `Int` or `Int64` whose operands are
literals. It also folds `float64_bits_to_Int64` and `int64_bits_to_Float64`
on a literal, and writes an `Int64` or `Float64` literal in their place. It
folds what is next to the literal and no further. `abs(x)` is
`copysign(x, 0.0)`, and the two operations on the bits of `0.0` are
inside `copysign`, which is not inlined into `abs`: the inliner counts no
benefit for a literal argument that reaches an operation it could fold.

If it did, and if `add_Int64(a, 0i64)` were reduced to `a`, `abs` would be
three operations on the bits of `x` and not six. The C compiler does all of
this already. The evaluator and the Python backend run each operation as a
call, so they are where it would show. PythonGen could then lower those
three operations to Python's `abs`, where today it goes by the name
`copysign`.

## Not a matter for the compiler

### Reads of a Var

`get(v)` is `modify(v, x -> (x, x))`, and `set` and `swap` are similar.
The runtime interprets `modify` by calling the function, building the pair
and storing the result with a compare-and-swap that can retry. It reads a
`Var` with one atomic load. The difference is in the runtime.

### Loops of effects

`read_all_bytes` and `copy_bytes` could be loops of `read_bytes` and
`write_bytes` in `Prog`. The C runtime runs the whole copy as one effect.
A loop in `Prog` goes through the run loop once for each chunk.

## Checking a candidate

1. Search the compiler for the name: `BuiltinCompareDomain`,
   `Int64Intrinsics`, `TypedExprRecursionCheck`, `TypedExprNormalization`,
   `FoldConstants` and `SourceConverter`.
2. Write the definition next to the external in a scratch package of
   `test_workspace`, with one caller of each. Generate the C with
   `./bosatsuj test --outdir <dir> --emitmode all`, mark the scratch
   functions `noinline`, build at `-O3 -flto` and compare the instructions
   of each pair. Try a caller that reads its argument from memory and one
   that has just computed it.
3. Replace the external. Remove it from `Predef.scala`, `PythonGen.scala`,
   `ProgExt.py`, `Prog.bosatsu_externals` and the C runtime. Build the
   library's object again and compare every function with `main`. Deleting
   an external changes what clang inlines elsewhere.
4. Measure the evaluator and the Python backend. They run a definition as
   written, so a loop there is several times slower than the external was.
   Where a definition is far slower in Python, PythonGen can lower one
   shape of call to it. It does that for `copysign` of `Bosatsu/Num/Float64`
   with a positive literal as the sign, which is how `abs` reaches it, and
   emits Python's `abs`.
5. Update the tables on this page and the list in
   [Migrating to core_alpha 10](core_alpha_10.html).
