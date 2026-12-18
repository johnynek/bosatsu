---
issue: 2673
priority: 2
touch_paths:
  - docs/design/2673-harmonize-core-library-names-before-core-alpha-version-10.md
  - docs/src/main/paradox/naming_conventions.md
  - docs/src/main/paradox/index.md
  - docs/src/main/paradox/language_guide.md
  - docs/src/main/paradox/generating_protobuf.md
  - core/src/main/resources/bosatsu/predef.bosatsu
  - core/src/main/scala/dev/bosatsu/Predef.scala
  - core/src/main/scala/dev/bosatsu/ReservedPackage.scala
  - core/src/main/scala/dev/bosatsu/codegen/python/PythonGen.scala
  - core/src/main/scala/dev/bosatsu/protobuf/ProtoToBosatsu.scala
  - core/.jvm/src/main/scala/dev/bosatsu/PredefIoCorePlatform.scala
  - core/.js/src/main/scala/dev/bosatsu/PredefIoCorePlatform.scala
  - c_runtime/bosatsu_ext_Bosatsu_l_Collection_l_Array.c
  - c_runtime/bosatsu_ext_Bosatsu_l_IO_l_Bytes.c
  - c_runtime/bosatsu_ext_Bosatsu_l_IO_l_Core.c
  - c_runtime/bosatsu_ext_Bosatsu_l_Num_l_Int64.c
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
  - test_workspace/Int64.bosatsu
  - test_workspace/List.bosatsu
  - test_workspace/Option.bosatsu
depends_on: []
estimated_size: L
generated_at: 2026-12-17T00:00:00Z
---

# Issue #2673 Design: Harmonize core library names before core_alpha version 10

_Issue: #2673 (https://github.com/johnynek/bosatsu/issues/2673)_

## Summary

`core_alpha` goes from 9.0.2 to 10.0.0 because the `IO/Core` split already broke compatibility. This design uses that release to adopt one written naming rule, rename the 33 public names that break it, settle `length` versus `size` and the fold argument order, move two packages and two functions, and decide the names of the everyday helpers we want to add (`Bosatsu/List`, `Bosatsu/Option`, `Bosatsu/Num/Int`, `Bosatsu/String`, whole-file UTF-8 IO).

The work splits in two. Part A is every breaking change, and all of it must land before version 10. Part B is additions. They can land later without a major version, but their names are fixed here so they follow the rule from the start.

## Context

The audit compared `origin/main` (ffc8ff495) with v0.0.71.

- 21 packages are exported, up from 13. `IO/Core` became `File`, `Handle`, `Path`, `Process`, `Random`, `System`, `Terminal` and `Time`, and `Prog/Concurrent` is new.
- Those packages and Predef export 422 values, of which 189 are `external`.
- Predef is unchanged since v0.0.71. It ships with the compiler, not with `core_alpha`, so a Predef rename breaks every program whatever the library version.
- Each renamed `external` changes in four runtimes: the JVM evaluator, Node, Python and C. The C symbol is derived from the package and the name.
- Bosatsu has no qualified access. A program that wants `map` from two packages must alias one with `as`. Today 74 of 1,037 imported names in the repository use `as`, so the exported name is nearly always the name people read.

## Goals

1. One short naming rule that the existing code mostly follows already.
2. Every public name follows it at version 10.
3. The rule is published in the user documentation so new code is reviewed against it.
4. Helpers that almost every small program needs have a home and a decided name.

## Non-goals

1. Changing behavior, except the two argument orders and the validation noted below.
2. Exporting `Bosatsu/Num/Nat`. Recursion on `Int` is checked now, so `Nat` is a special case and stays private.
3. A qualified-import feature in the language.
4. Keeping the old names as deprecated aliases. See the open questions.

## The naming rule

This section is the text for the new user-facing page (see Documentation).

1. **Case.** Types and constructors are `CamelCase`. Values and functions are `snake_case`.
2. **A type in a function name goes last, spelled as the type.** Add it only when the verb is generic, meaning it applies to many types: `map`, `foldl`, `get`, `set`, `length`, `empty`, `cmp`, `eq`, `concat`, `slice`, `sort`, `range`, `reverse`. Examples: `foldl_List`, `length_Bytes`, `cmp_Path`.
3. **A name that already says its domain stays bare.** `open_file`, `list_dir`, `spawn`, `sleep`, `is_ascii_digit`, `sin`. Most functions in the effect packages (`Prog`, `Prog/Concurrent`, `IO/*`) are of this kind.
4. **Conversions are `<source>_to_<Target>`, never `from_`.** The source is lowercase only because an identifier must start lowercase. This is the one place a type is lowercased. A compound type reads as it is written: `char_List_to_String`, `int_Array_to_Bytes`. A target that is a unit or an encoding, not a type, is lowercase: `duration_to_nanos`, `bytes_to_hex_String`.
5. **Predef follows point 2 strictly**, because every file imports it. Only the names behind operators and logic stay bare: `add`, `sub`, `mul`, `div`, `div_mod`, `addf`, `subf`, `mulf`, `divf`, `and`, `or`, `not`, `xor`, `implies`, `trace`. `range` also stays bare, because it matches the Python builtin.
6. **One word for one idea.** `length`, not `size` or `len`. `cmp_T` and `eq_T` for comparison. `empty_T` for the empty value.
7. **Folds differ on purpose.** `foldl_T(container, init, fn)` where `fn` is `(acc, item) -> acc`, and `foldr_T(container, fn, init)` where `fn` is `(item, acc) -> acc`. The two calls have different types, so the type checker catches a mix-up.
8. **A type's home package may re-export Predef functions for that type.** `Bosatsu/Num/Float64` exports `addf` so that a reader sees one grouped import, such as `from Bosatsu/Num/Float64 import addf as operator +`. Two names for one function inside the same package are not allowed.
9. **Name the encoding.** Text IO says `utf8`, so another encoding can be added later without renaming.

### Rules considered and rejected

| Rule | Names renamed | Externals | Use sites in `.bosatsu` files | Why not |
|---|---|---|---|---|
| Bare names outside Predef, alias with `as` | about 120 | 70 | about 1,500 in 34 files | With no qualified access the suffix returns at every import, spelled differently in each file. |
| No capitals in function names | 157 | 99 | about 2,350 in 74 of 174 files | Largest change, loses the cue that separates type from verb, and does not fix the prefix or suffix position. |

## Part A: breaking changes before version 10

### A1. Package placement

| Change | Reason | Cost |
|---|---|---|
| `Bosatsu/Collection/Array` becomes `Bosatsu/Array` | It is the only exported `Collection`, and none is planned. It then matches `Bosatsu/Lazy` and `Bosatsu/Eval`. | 29 files, 139 occurrences, including the C runtime file names |
| `Bosatsu/IO/Bytes` becomes `Bosatsu/Bytes` | `Bytes` is pure data. `Proto/Wire` and `IO/Path` use it without doing IO. | 41 files, 130 occurrences, including the C runtime file names |
| `get_env` and `env_names` move from `IO/Process` to `IO/System` | They describe the host, like `working_dir` and `home_dir`. `IO/Terminal` imports `IO/Process` only for `get_env`. | 2 externals, 19 uses in `.bosatsu` files |
| `Bosatsu/List` and `Bosatsu/Option` become exported | See Part B. | Additive |

`Bosatsu/Num/Float64` and `Bosatsu/Num/Int64` stay where they are. `Bosatsu/Num/Int` joins them (Part B).

### A2. Renames

Use counts are whole-word matches in `.bosatsu` files on `origin/main`. For the Predef names they are upper bounds, because `items` and `reverse` are also ordinary words. The package column uses the names after A1.

| Package | Old name | New name | External | Uses |
|---|---|---|---|---|
| Predef | `concat` | `concat_List` | no | 8 |
| Predef | `reverse` | `reverse_List` | no | 56 |
| Predef | `reverse_concat` | `reverse_concat_List` | no | 5 |
| Predef | `items` | `items_Dict` | no | 51 |
| Predef | `add_key` | `set_Dict` | no | 5 |
| Predef | `get_key` | `get_Dict` | no | 6 |
| Predef | `remove_key` | `remove_Dict` | no | 4 |
| Predef | `string_Order` | `order_String` | no | 2 |
| `Bytes` | `from_List_Int` | `int_List_to_Bytes` | yes | 46 |
| `Bytes` | `to_List_Int` | `bytes_to_Int_List` | yes | 19 |
| `Bytes` | `from_Array_Int` | `int_Array_to_Bytes` | yes | 4 |
| `Bytes` | `to_Array_Int` | `bytes_to_Int_Array` | yes | 4 |
| `Bytes` | `hex_String` | `bytes_to_hex_String` | yes | 9 |
| `Bytes` | `utf8_bytes_from_String` | `string_to_utf8_Bytes` | yes | 34 |
| `Bytes` | `utf8_bytes_to_String` | `utf8_Bytes_to_String` | yes | 23 |
| `Bytes` | `size_Bytes` | `length_Bytes` | yes | 17 |
| `Array` | `from_List_Array` | `list_to_Array` | yes | 32 |
| `Array` | `to_List_Array` | `array_to_List` | yes | 40 |
| `Array` | `size_Array` | `length_Array` | yes | 7 |
| `Num/Int64` | `min_i64` | `min_Int64` | yes | 14 |
| `Num/Int64` | `max_i64` | `max_Int64` | yes | 6 |
| `IO/Path` | `path_join` | `join_Path` | no | 45 |
| `IO/Path` | `path_parent` | `parent_Path` | no | 17 |
| `IO/Path` | `path_file_name` | `file_name_Path` | no | 11 |
| `IO/Path` | `path_display` | `display_Path` | no | 10 |
| `IO/Time` | `duration_from_nanos` | `nanos_to_Duration` | no | 30 |
| `IO/Time` | `duration_from_millis` | `millis_to_Duration` | no | 11 |
| `IO/Time` | `duration_from_seconds` | `seconds_to_Duration` | no | 9 |
| `IO/File` | `posix_mode` | `int_to_PosixMode` | no | 4 |
| `Char` | `utf8_len` | `utf8_length` | no | 6 |
| `Eval` | `from_Lazy` | `lazy_to_Eval` | no | 3 |
| `Eval` | `map` | `map_Eval` | no | not counted |
| `Eval` | `flat_map` | `flat_map_Eval` | no | not counted |

Totals: 33 names, 13 of them externals, about 540 use sites plus the two `Eval` verbs.

Notes:

- The compiler names `concat` and `reverse` (through `PredefName.value`) and `Eval`'s `flat_map`. Those references change in the same commit, and `ReservedNamesTest` checks them.
- `Eval` and `Prog` both export `map`. It is the only real collision between two exported packages. `Eval` is a data type, so it takes the suffix. `Prog` is the ambient effect and stays bare under point 3.
- `range` stays (rule point 5). `range_Array` and `range_Char` keep their suffixes, since they are not in Predef.
- `path_sep` stays. It is a `String` constant and reads as the English phrase "path separator", not as a function on `Path`.
- `error_to_String` stays. `IOError` has no natural lowercase spelling, and the package name already says which error.
- The Dict names could instead keep the word `key` (`add_key_Dict`, `get_key_Dict`). `set_Dict` and `get_Dict` were chosen to match `set_Array` and `get_Array`.

### A3. `length`, not `size`

`length_List` and `length_String` are in Predef and stay. `size_Array`, `size_Bytes` and `utf8_len` change as listed above. `len` was considered because it is what Python uses, but the names are already long and are not Python's exactly, so the full word reads better.

Not affected: the field `FileStat.size_bytes`, `TerminalSize` and `terminal_size`. These are sizes of things, not element counts.

### A4. Fold argument order

`foldl_List(list, init, fn)` and `foldr_List(list, fn, init)` differ on purpose (rule point 7).

| Function | Today | Version 10 |
|---|---|---|
| `foldl_Array` | `(ary, init, fn)` | unchanged |
| `foldl_with_index_Array` | `(ary, init, fn)` | unchanged |
| `foldl_Bytes` | `(bytes, init, fn)` | unchanged |
| `foldr_Array` | `(ary, init, fn)` | `(ary, fn, init)` |

`foldr_Array` is an external with 4 uses in `.bosatsu` files. The private `range_foldr` in `Bosatsu/Loops` should follow when it is next touched.

### A5. Exports removed or moved

| Name | Package | Change | Reason |
|---|---|---|---|
| `if_Some` | `Proto/Wire` | Move to `Bosatsu/Option` | A generic `Option` helper. `Json` has a private copy and the language guide defines a third. `ProtoToBosatsu.scala` changes the import it generates. |
| `is_digit`, `is_hex` | `Char` | Remove | `to_digit` is ASCII-only, so these are the same functions as `is_ascii_digit` and `is_ascii_hex` (rule point 8). |
| `true_Eval`, `false_Eval`, `zero_Eval`, `one_Eval`, `unit_Eval` | `Eval` | Stop exporting | They exist to share one allocation, but nothing outside `Eval` uses them and there is no measurement. Removing an export later is breaking and adding one is not, so they come back when a benchmark asks for them. |
| `size` | `Bosatsu/List` | Remove | It returns `Nat`, which would force `Nat` to be exported. `length_List` exists. |

### A6. Names reviewed and kept

- **Predef re-exports in `Num/Float64` and `Char`.** `addf`, `subf`, `mulf`, `divf`, `cmp_Float64`, `eq_Float64`, `char_to_Int`, `int_to_Char` and `cmp_Char` stay (rule point 8).
- **`random_hex`.** A common utility, used by `IO/File` for temporary names.
- **`read_stdin_utf8_bytes`.** The name is right and the documentation is wrong. `read_utf8(h, max_chars)` is documented as a limit in Unicode scalars, but the JVM, Python and C runtimes all read at most `min(n, 8192)` bytes and then finish a split scalar. So `n` is a byte budget, which is cheap to count in bulk, and a scalar is 1 to 4 bytes. Change: rename the parameter of `read_utf8` to `max_bytes`, fix its comment, and document the 8192 cap.
- **`spawn` and `with_process`.** See the next section.

### A7. `spawn` and `with_process`

They are not redundant, and both stay.

- `spawn(cmd, args, stdio)` is `spawn_command` with the working directory and environment inherited. In the repository's own tests `spawn` has 14 uses and `spawn_command` has 2, and `with_process` has 10 uses against 13 for `with_command`. The short forms are what people reach for.
- `with_process` also gives a simpler error contract. Its `map_error` takes a plain `IOError`, where `with_command` makes the caller handle `LaunchFailed` and `CleanupFailed`.

Two things should change:

1. `spawn` is its own `external`, so each runtime has two launch paths, and only `spawn_command` rejects an empty program or a NUL byte before launch. Define `spawn` in Bosatsu as `spawn_command(command(cmd, args), stdio)`. That removes one external from four runtimes and gives both forms the same validation. `with_process` is already such a wrapper.
2. Add `command(program, args)` (Part B), so the full form does not need three constructor imports for the common case.

### A8. Constructor collisions

Two constructor names are exported by two packages that programs import together.

| Constructor | Today | Proposed |
|---|---|---|
| `Other` | `IOError.Other(context, code, message)` and `FileKind.Other` | `OtherError(...)` and `OtherKind`, following `OtherOs` and `OtherArch` in `IO/System` |
| `Null` | `Stdio.Null` and `Json.Nullable.Null` | `Stdio.DevNull`; `Nullable.Null` stays because the JSON commands know it |

## Part B: additions

None of these break anything. They are listed so their names follow the rule. Each new package exports the Predef functions for its type as well (rule point 8), so one import line can name everything a file uses for that type.

### B1. `Bosatsu/List` (export the existing package)

Existing functions are renamed before the first export, so nothing public breaks.

| Today (private) | Exported as |
|---|---|
| `any` | `any_List` |
| `exists` | `exists_List` |
| `for_all` | `for_all_List` |
| `head` | `head_List` |
| `uncons` | `uncons_List` |
| `sum` | `sum_List` |
| `zip` | `zip_List` |
| `sort(ord: Order[a], list)` | `sort_List(list, fn: (a, a) -> Comparison)`, matching `sort_Array` |
| `get_List`, `set_List`, `eq_List` | unchanged |

New:

- `filter_List`, `find_List`, `last_List`, `zip_with_index_List`.
- `take_List(list, count)` and `drop_List(list, count)`.
- `split_at_List(list, count) -> (List[a], List[a])`, which is `take_List` and `drop_List` in one pass.
- `partition_List(list, fn: a -> Bool) -> (List[a], List[a])`, with the items where `fn` is `True` first and the rest second. Both lists keep their order.

`partition_List` splits by a predicate, as in Scala and Haskell. Predef's `partition_String` splits at a separator, as Python's `str.partition` does. The two share a word and not a meaning. Each matches what users of that type expect, so both keep the name.

`sort` keeps using `Nat` internally. A private import does not force an export, so the `exposes Bosatsu/Num/Nat` line goes away with `size`.

### B2. `Bosatsu/Option`

- `eq_Option(eq)(left, right)`, existing.
- `cmp_Option(cmp: (a, a) -> Comparison)(left, right) -> Comparison`, curried like `eq_Option`. `None` sorts before every `Some`.
- `if_Some`, moved from `Proto/Wire`. It is the name the language guide teaches for `<-`.
- `map_Option(opt, fn)`.
- `get_or_Option(opt: Option[a], default: a) -> a`.
- `or_else_Option(opt, alternative: Option[a]) -> Option[a]`.

`get_or_Option` takes a plain value, not a thunk `() -> a`. A thunk would spare an expensive default when the option is `Some`, but it makes every call site noisier. The optimizer can give the same result. `get_or_Option` is a small pure function, so Matchless global inlining turns the call into an `if`/`else`, and `sinkBranchOnlyLets` then moves a default that only the `else` branch uses into that branch. Both passes exist today. A test must show it: the final Matchless for `get_or_Option(opt, expensive(x))` evaluates `expensive(x)` only in the `None` branch. If the test cannot be made to pass, the signature changes to a thunk before the package is exported. `or_else_Option` follows the same reasoning.

This gives a rule for defaults. A helper written in Bosatsu takes the value. An `external` cannot be inlined, so `get_or_Array` and `get_or_Bytes` keep their thunks.

### B3. `Bosatsu/Num/Int` (new)

`lt_Int`, `lte_Int`, `gt_Int`, `gte_Int`, `min_Int`, `max_Int`, `abs_Int`, `negate_Int`. `lte_Int` and `gte_Int` are written by hand in three files today. The package also exports the Predef `Int` functions and `operator +`, `-`, `*`, `/`, as `Num/Int64` and `Num/Float64` do.

### B4. `Bosatsu/String` (new)

`split_String(s, sep)`, `join_String(items, sep)`, `lines_String`, `trim_String`, `trim_start_String`, `trim_end_String`, `starts_with_String`, `ends_with_String`, `contains_String`, `replace_String(s, target, replacement)`, `repeat_String(s, count)`, `to_ascii_lower_case_String`, `to_ascii_upper_case_String`.

`starts_with` and `ends_with` match the `Bytes` names. `IO/Path` and `IO/System` each have a private ASCII lowercase function, `IO/Path` has a private splitter, and `IO/Std` has a private trailing-CR trim. They switch to this package.

### B5. Whole-file and whole-stream UTF-8 IO

There is one family, and every name says `utf8` or `bytes`:

```
# Bosatsu/IO/Handle
def read_all_utf8(h: Handle) -> Prog[IOError, String]
def read_line_utf8(h: Handle) -> Prog[IOError, Option[String]]

# Bosatsu/IO/File
def read_file_utf8(path: Path) -> Prog[IOError, String]
def read_file_bytes(path: Path) -> Prog[IOError, Bytes]
def write_file_utf8(path: Path, text: String) -> Prog[IOError, Unit]
def write_file_bytes(path: Path, bytes: Bytes) -> Prog[IOError, Unit]
```

Invalid input raises `InvalidUtf8`. The writers go through `replace_file` with `DefaultPermissions`, so a failed write leaves the old file intact. `IO/Std`'s `read_line` and `read_all_stdin` become calls to the `Handle` functions. `read_line` reads one scalar per call today, so `read_line_utf8` may need an external to be fast.

### B6. Smaller additions

- **`Prog`:** `traverse(items, fn) -> Prog[e, List[b]]` and `for_each(items, fn) -> Prog[e, Unit]`. `LsExample` writes this loop by hand.
- **`IO/Time`:** `instant_to_epoch_nanos`, `epoch_nanos_to_Instant`, `cmp_Instant`, `cmp_Duration`, `add_Duration`, `sub_Duration`, `mul_Duration(d, factor: Int)`, `duration_to_millis`, `duration_between(start, end)`. `Instant` is opaque with no accessor today, so a modification time can be neither printed nor compared.
- **`IO/Process`:** `command(program, args) -> Command` with inherited directory and environment, and `default_capture_limits`.
- **`IO/Path`:** export the existing private `is_absolute`, and add `eq_Path`.

## Documentation

Add `docs/src/main/paradox/naming_conventions.md` with the nine points above and a short table of examples, link it from `index.md`, and reference it from the library section of `language_guide.md`. The language guide's own `if_Some` definition becomes an import from `Bosatsu/Option`. `generating_protobuf.md` is updated for the new import.

The release notes for version 10 carry the full old-to-new table from A2, A4, A5 and A8.

## Implementation plan

Each step is one pull request that keeps every backend green.

1. **Rule page.** Add `naming_conventions.md`. No code changes.
2. **Pure renames.** `IO/Path`, `IO/Time`, `IO/File`, `Eval`, `Char`, and the constructor renames in A8. No runtime changes except the `Eval` name in `ReservedPackage.scala`.
3. **External renames.** `Bytes`, `Array` and `Num/Int64`, including `length_` and the `foldr_Array` order, across the JVM, Node, Python and C runtimes.
4. **Package moves.** `Bosatsu/Array`, `Bosatsu/Bytes`, and `get_env` and `env_names` into `IO/System`.
5. **Predef renames.** The eight names, the compiler's references to `concat` and `reverse`, and every use in the repository.
6. **Export changes.** Export `Bosatsu/List` and `Bosatsu/Option` with the renames in B1 and B2, move `if_Some`, remove the exports in A5, redefine `spawn`, fix the `read_utf8` parameter and comment.
7. **Release.** Set the allowlist test to the new export set and publish 10.0.0.
8. **Additions.** B3 to B6, each in its own pull request, before or after the release.

Steps 2 to 6 are independent of each other, except that step 6 uses the names from steps 3 and 5.

## Acceptance criteria

- Every value exported by Predef and by `core_alpha` follows the nine points, or is named in A2's notes or A6 as a reviewed exception.
- `naming_conventions.md` is published and linked from the index.
- No exported package uses `size_` for an element count, and `foldr_Array` takes `(ary, fn, init)`.
- `Bosatsu/Array` and `Bosatsu/Bytes` exist, and `Bosatsu/Collection/Array` and `Bosatsu/IO/Bytes` do not. `get_env` and `env_names` are exported by `IO/System` only.
- `Bosatsu/List` and `Bosatsu/Option` are exported, and `Bosatsu/Num/Nat` is not.
- `if_Some` is exported by `Bosatsu/Option` only, and generated protobuf code compiles against it.
- A Matchless test shows that a non-trivial default passed to `get_or_Option` is evaluated only in the `None` branch.
- No constructor name is exported by two packages of `core_alpha`.
- `ReservedNamesTest`, the export allowlist test, and the JVM, Node, Python and C test suites pass.

## Risks

1. **Every downstream program breaks on the Predef renames**, most visibly `reverse` and `items`. Mitigation: one release, a complete table in the release notes, and the compiler's "unknown name" error. See the first open question.
2. **A runtime keeps an old external name.** Mitigation: `ReservedNamesTest` already compares the names the compiler registers with the sources, and the C build fails to link on a missing symbol.
3. **The `foldr_Array` change is silent where `init` and `fn` could unify.** They cannot: one is a function of two arguments and the other is the accumulator, so a stale call is a type error.
4. **The scope grows.** Mitigation: Part B is explicitly not required for version 10.

## Open questions

1. Should the eight old Predef names stay for one release as deprecated aliases? The design says no, because they are exactly the generic words we want out of the shared namespace.
2. `set_Dict`, `get_Dict`, `remove_Dict`, or keep the word `key`?
3. Should `sort_List` and `sort_Array` both take a plain `(a, a) -> Comparison`, as proposed, or both take `Order[a]`?
4. Should every home package re-export all Predef functions for its type (B1 to B4), or only `Num/Int` for the operator imports?
5. Are `OtherError`, `OtherKind` and `DevNull` the right replacements in A8?
