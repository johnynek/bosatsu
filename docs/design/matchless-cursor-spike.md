# Matchless string cursors

The [three string instructions](matchless-optimization-tasks.md#string-instructions)
are `StringFind`, `StringNext` and `StringSlice`. The sole cursor constant,
`CursorZero` (`str/zero`), represents the start of any string. All other
cursors come from successful searches or character steps on that string.
Matchless treats them as opaque. C can keep raw byte offsets in a `BValue`
while Value and Python use their own native indices.

The instructions preserve the bounded search and retry order of the
six-node spike. An exact character match checks the end as part of the step. Its benchmark function shrinks from
27 to 17 Matchless nodes. No public externals or intermediate `Option`
values are needed.

The goal is for generated C to run within a few percent of a good
hand-written implementation of each pattern. The
[native comparison](#native-comparison) measures all eleven fixtures,
including guarded and capturing patterns. The
[JSON benchmark](#json-parser) measures the complete parser. Its performance
is still far from the target even though the individual patterns are close.

The [backend guide](matchless-optimization-tasks.md#using-the-plans-in-an-external-backend)
describes how to reuse these optimizations outside this repository.

## Reproduce

From the repository root, with sbt, Python 3, Clang with LTO, and
`pkg-config` entries for `bdw-gc` and `libuv`, run

```sh
python3 scripts/cursor_spike.py target/cursor-spike
python3 scripts/cursor_spike.py target/cursor-spike --reuse --native-runs 11
```

String patterns always lower to cursor operations, including in raw Matchless.
Simple patterns that reduce to literal equality, a variable or a wildcard
need no scan. There is no runtime or compiler switch for the matcher.

The [driver](../../scripts/cursor_spike.py) compiles the
[Bosatsu fixtures](../../core/src/test/scala/dev/bosatsu/matchless/CursorFixtures.scala)
and writes `probe.edn`, `probe.c`, `probe.py` and the native benchmark under
`cursor`. Use `--reuse` to repeat C and Python checks without regenerating them.

Run the [String and List laws](matchless-optimization-tasks.md#23-check-equivalent-patterns-with-scalacheck)
and [code generation tests](../../core/src/test/scala/dev/bosatsu/matchless/CursorCodegenTest.scala)
in the instrumented JVM with the following command.

```sh
sbt 'coreJVM/testOnly dev.bosatsu.matchless.SequencePatternLawsTest dev.bosatsu.matchless.CursorCodegenTest'
```

Each JVM run checks 60 general cases and 60 delimiter retries plus a
shared replay sample. For each case, the compiler type checks the source
with optimizations on and off. The Value interpreter checks both raw and
optimized Matchless against the same oracle.
The code generation tests also check the C and Python for the shared
fixtures, including bounded searches, overlapping retries and captures.

The Python driver above writes `laws.bosatsu`, `laws.c` and `laws.py`
for the same replay sample. It passes the subjects to generated functions
at runtime and checks the selected branch and every capture against the
Scala oracle. A failing backend reports the representation and zero-based
index into the corresponding list in `laws.bosatsu`.

To include the Matchless, evaluation and backend suites, run

```sh
sbt 'coreJVM/testOnly example.backend.* dev.bosatsu.matchless.* dev.bosatsu.EvaluationTest dev.bosatsu.codegen.clang.ClangGenTest dev.bosatsu.codegen.python.PythonGenTest'
```

The tables comparing cursor and pre-cursor builds below are historical.
Use the drivers at `0fb6b3b5d` in a separate checkout to run both versions
of the matcher with the same compiler.

The initial three-node version was `a1b3193e1`, before tuning against
hand-written C. The six-node baseline is `11b5804aa`. To repeat that
comparison, use its own checkout with its matching C header and generated code checks.
Apply just the `one` and `one_miss` timing additions in the Scala, C and
Python drivers to that checkout. Both drivers already define the same
`one` function. Compare `probe.bosatsu` and `laws.bosatsu` across checkouts
before timing. The earlier synthetic-call spike is at `d1a92e14c`.

## What changed

- [SequencePlan](../../core/src/main/scala/dev/bosatsu/matchless/SequencePlan.scala)
  still separates interior runs from an anchored final run. The string and
  list lowerings share this decision. Lists visit the last cell in traversal
  order. Strings can check the end first.
- [StringMatcher](../../core/src/main/scala/dev/bosatsu/matchless/StringMatcher.scala)
  emits `StringFind` with a static anchor. Prefix, suffix and first-match
  searches all use the same half-open range and optional start and end
  outputs. `StringNext` either advances one character or requires that
  character to exhaust the input. Both predicates write only on success.
  `StringSlice` materializes glob captures after the structural tests pass.
  A mixed run checks its leading character or searches for its leading
  literal, then tests the rest at that boundary. Unguarded searches commit
  to the earliest complete run. A guard can reject a complete binding, so
  it runs inside the search. Retry starts one code point after the start
  of the innermost candidate, preserving overlapping matches.
- The [C helpers](../../c_runtime/bosatsu_runtime.h) receive UTF-8 literals
  with byte lengths, constant modes and optional output pointers. Clang
  can specialize each call. A character is a tiny UTF-8 string. The next
  step reads the leading byte, packs the requested bytes and advances by
  that width. On arm64 the linked segmented predicate calls only `memchr`.
  Prefix and suffix make no calls. The exact character predicate takes a
  direct equality path on tiny strings and supports heap strings too.
  Cursors fit in an unsigned 63-bit offset.
- [StringWindow](../../core/src/main/scala/dev/bosatsu/matchless/StringWindow.scala)
  recognizes a common sequence of searches on one immutable subject.
  A single C helper tests the combined minimum width, checks the anchors,
  then searches the bounded interior. It can publish either the final
  gap or both sides of the delimiter. A pattern too wide for an immediate
  can reject one before reading any bytes. A character step can return its
  tail from the same view. Whole-string character capture followed solely
  by equality with a literal becomes string equality. Longer searches,
  different owners and observable intermediate writes take the general path.
- Python emits `startswith`, `endswith`, `in`, bounded `find`, indexing
  and slices. A search writes both endpoints from one `find`. For a step
  known to succeed under `Always`, Python can skip the length test.
- [Value](../../core/src/main/scala/dev/bosatsu/matchless/ToValue.scala)
  calls native UTF-16 operations. Allocating normal mutable cells for every
  temporary position made the first implementation slower. For straight-line
  searches [CursorBlock](../../core/src/main/scala/dev/bosatsu/matchless/CursorBlock.scala)
  assigns private cursor slots at compile time. The interpreter uses one
  small integer array per evaluation. Captured values and escaping
  positions still use ordinary cells. Unsupported shapes use the ordinary
  interpreter. No mutable scratch storage is shared between calls.
- [StringLoop](../../core/src/main/scala/dev/bosatsu/matchless/StringLoop.scala)
  recognizes an `Advance` step followed by a slice of the same subject
  beginning at its output cursor. This preserves the existing C optimization
  for folds whose only use of the tail is the next iteration. A `RequireEnd`
  test would impose an additional constraint and cannot use that rewrite.
  When the fold uses the character, the C backend reuses
  the lead byte for ASCII and decodes a multibyte character from the
  original string. This also works across counting block boundaries.

For `"p${_}a${_}b"`, the generated predicate checks the prefix and suffix
before looking for `a`. A missing `b` rules out every split. The final
`find` needs no output.

```clojure
(fn [s]
  (if (let-mut [!26]
        (and (str/find? :prefix s str/zero nil "p" nil !26)
             (let-mut [!27]
               (and (str/find? :suffix s !26 nil "b" !27 nil)
                    (str/find? :anywhere s !26 !27 "a" nil nil)))))
    true
    false))
```

For `"p${_}aa${mid}ab"` on `paab`, the suffix exists but overlaps the
only `aa`. Bounding the find by the suffix start rejects the input. On
`paaab`, the result is an empty capture. A guard rejecting a candidate
in `aaa` can retry the delimiter `aa` at its second occurrence by advancing
one code point from the first match's start.

A first guard test of `rest matches "!"` in `"${_}👋👋${rest}"` fixes
the delimiter position. A successful string must end in `👋👋!`.
An empty literal guard works the same way, even with overlapping matches
in `aaa`. The compiler binds the prefix and the known trailing value for
the continuation. If the trailing capture is private and unread, cleanup
drops its assignment. The two guarded predicates in the probe each shrink
from 76 Matchless nodes to seven. Other guards can still require retries.

For `"$.{c}"`, the test is `(str/next? :require-end s str/zero !0 nil)`.
The C helper compares the leading UTF-8 width with the available bytes
before packing the character. Python checks `len(s) == 1` before indexing.
Value checks the UTF-16 width of the first code point. No backend needs a
second cursor, a separate end lookup or a cursor comparison instruction.

## Measurements

### Native comparison

The [C driver](../../scripts/cursor_spike.c) compiles generated functions and
hand-written references into one executable. Both receive the same `BValue`
and return the same kind of result, including tuples and slices. References
use byte operations and the runtime representation directly. For instance,
the hand-written segmented predicate checks the length and both ends before
a single `memchr`. The guarded references check just the suffix. The
character reference compares directly with the tiny string literal.

Each process warms both implementations and alternates their order over
nine timed pairs per case. The table reports medians across 11 processes
using Apple Clang 21 on arm64 with `-O3 -flto`. Times are ns/call. The
percentage is the median of the paired differences relative to hand C,
computed separately from the two timing medians. Positive means slower.
The three mixed tests cycle through 1,024 deterministic inputs of zero to
256 bytes, varying inline and heap storage, lengths, hits, misses and
delimiter positions. Other tests reuse one input. Construction of inputs
and reference checks take place outside the timed loops.

The largest median overhead was **1.8%**, for the bounded capture.
The mixed cases ranged from 1.7% faster to even. The fixed cases below
use the 256-byte padding described later, except the two character cases.
Segmented hits and misses also ran at 64 and 128 bytes with 0.0% median
paired overhead at both sizes.

| Pattern and input | Generated | Hand C | Paired difference |
| --- | ---: | ---: | ---: |
| Exact character hit | 0.88 | 0.88 | 0.0% |
| Exact character miss | 1.41 | 1.41 | 0.0% |
| Prefix hit or miss | 0.88 | 0.88 | 0.0% |
| Suffix hit or miss | 1.17 | 1.17 | 0.0% |
| Containment miss | 7.91 | 8.24 | −3.5% |
| Containment late hit | 7.91 | 8.20 | −3.6% |
| Segmented miss | 1.46 | 1.46 | 0.0% |
| Segmented hit | 3.35 | 3.35 | 0.0% |
| Bounded capture after the first `aa` | 5.25 | 5.16 | +1.8% |
| Guarded `aa` with empty rest | 1.22 | 1.22 | 0.0% |
| Guarded `👋👋` with `!` rest | 1.17 | 1.17 | 0.0% |
| Unicode head and tail | 10.14 | 13.03 | −18.3% |
| First `=` split | 14.74 | 14.54 | +0.6% |
| Equivalent list hit | 293.05 | 292.75 | +0.1% |
| Prefix, mixed | 1.25 | 1.25 | 0.0% |
| Segmented, mixed | 2.01 | 2.04 | −1.6% |
| Split, mixed | 12.34 | 12.38 | −1.7% |

The linked segmented functions each have 36 arm64 instructions and one
call to `memchr`. Both split functions have 115 instructions. The bounded
capture uses more code (108 versus 86 instructions) to support searching
later positions with `memchr`. This input finds the delimiter immediately.
The head/tail timings varied substantially during development. Treat the
measured advantage there as provisional.

Tiny predicates include the same indirect call on each side. Branch layout,
clock speed and garbage collection affect the results, particularly for
allocating functions. Use the timing comparison for local review and keep
deterministic code shape and semantic checks in the tests. These fixtures
do not establish performance for arbitrary patterns or complete parsers.

### JSON parser

The loop and end-to-end measurements below used a combined build with the
parser changes and a separate C optimization for nonescaping loop-carried
enums. Both the cursor-off and cursor-on builds included that optimization.
The paired results measure the combined change. They do not isolate the
effect of enum splitting.

On three repository documents, the [Bosatsu parser](../../test_workspace/Bosatsu/Json.bosatsu)
compiled to C takes **4.13–9.78×** as long as [hand-written C](../../scripts/json_cursor_spike.c)
with the spike off and **2.35–3.45×** with it on. The full parser is still
well outside the goal of a few percent.

#### Parser loop

At checkpoint `edffed500`, each transition built a `ParseMode` and wrapped
it in a `ParseStep`. The state crossed function boundaries before the next
iteration inspected it. The new parser uses one tail-recursive loop over
the remaining budget, input, container stack and an `Option[Json]`.
`None` requests a value. `Some(value)` attaches it to the current frame
or finishes at the root. A recursive `ParseStack` links each frame directly
to its parent, so there is no separate list cell for the link.

A continuing step consumes a value, an opening delimiter, a comma or a
closing delimiter. Each consumes at least one code point. The document
length plus one therefore suffices, including the final check for trailing
input. The stack still supports arbitrary nesting subject to available
memory. No parser-specific compiler rule is needed.

In the combined build, the C backend's [SplitProducts](../../core/src/main/scala/dev/bosatsu/matchless/SplitProducts.scala)
pass follows copies between loop arguments and the temporaries that stage
tail calls. When every input is a known constructor or copy and every
other read is a tag check or projection of the same family, it stores
the tag and payload in separate locals. It uses the existing limit of
eight fields, including the tag. Assignments evaluate all fields before
overwriting the old state. Shorter variants clear unused slots. An opaque
input, whole-value use, shadowed binding or mismatched family keeps the
group boxed. This leaves the shared Matchless syntax and the public
calling convention unchanged.

In both C builds the parser has one loop. In a separate instrumented
run over the 167 inputs with the spike enabled, `parse_Json` allocated
exactly one `Some` for each successful parse and none for failures.
This count excludes helper functions. The source also eliminates the
two transition wrappers in the other backends. Only C applies this
extra enum optimization.

#### Effect of the loop changes

The table compares paired rounds with the cursor spike enabled. Positive
percentages mean less time per parse. Allocation is GC KiB per parse.

| Input | Time saved | Faster rounds | Checkpoint KiB | Updated KiB |
| --- | ---: | ---: | ---: | ---: |
| Dependencies | 12.2% | 8/10 | 20.3 | 16.7 |
| Library config | 13.7% | 7/10 | 26.5 | 20.2 |
| Code plan | 6.7% | 6/10 | 30.7 | 24.4 |
| 16 compact records | 16.8% | 6/10 | 95.5 | 74.2 |
| 512 integers | 28.1% | 9/10 | 308.8 | 220.6 |
| 512 short strings | 25.4% | 9/10 | 240.2 | 151.9 |

With the spike disabled, paired time fell by 2–4% on the three documents,
but several synthetic inputs were slower. Allocation decreased in both
modes. On 512 short strings with the spike on, the single loop alone
reduced GC allocation to 176 KiB. Splitting the pending option saved
another 8 KiB and linking the frames directly saved 16 KiB more.

#### Earlier parser changes

- `drop_ws` consumes just the four JSON whitespace characters at the
  front of the input. It returns the remaining string as soon as the next
  character is something else. Previously, calling it between tokens in a
  1,025-byte compact array rebuilt suffixes totaling 526,849 bytes.
- `parse_Json` counts the document's code points once to bound its explicit
  stack machine. Both string loops recurse on strict suffixes. The outer
  loop splits at the next quote. The inner loop consumes backslash escapes
  within that chunk. A final unpaired backslash means the quote was escaped,
  so the outer loop continues. Hex digits and surrogate pairs are checked
  before conversion. Each new scan stays within the current chunk or starts
  after the last quote.
- A string without escapes can reuse its matched slice. The parser checks
  each plain run for control characters with a fold. C iterates over the
  original UTF-8 bytes and handles ASCII directly in both compiler modes.
  Escaped strings collect runs and decoded escapes in reverse order and
  concatenate once. Number parsing also avoids concatenating a single
  digit or an empty sign.
- No new Matchless nodes, externals or unchecked Bosatsu operations were
  needed. The parser keeps its stack-safe state machine and integer and
  floating-point conversions.

At `45dec9a72` the enabled parser took 232–585× the C time on the three
files. A copy changing only whitespace handling took 12–28×. Those runs
used the earlier C reference, which accepted raw DEL. The comparison below
matches the existing Bosatsu `is_ascii_control` rule on both sides. Raw
DEL is rejected and escaped `\u007f` is accepted. Treat the older timings as
historical measurements.

To account for clock speed changes, a separate ten-round run interleaved
the original binaries from `45dec9a72` and checkpoint `edffed500` on the same
three documents. Median paired speedups include the parser edits and the
C fold change, holding the spike setting fixed.

| Input | Speedup with spike off | Speedup with spike on |
| --- | ---: | ---: |
| Dependencies | 36.8× | 82.3× |
| Library config | 43.8× | 99.2× |
| Code plan | 160.7× | 227.1× |

In a separate untimed check, counters at entry to the generated
`length_String` recorded one call per parse in both modes on all 167 inputs.
The compact records went from 81 calls covering 49,230 UTF-8 bytes to one
covering 1,162. The array of 512 one-character strings needed one call
covering 2,049 bytes.

#### Reproduce

```sh
python3 scripts/json_cursor_spike.py target/json-cursor --runs 12
python3 scripts/json_cursor_spike.py target/json-cursor --reuse --sanitize
```

To compare against a saved cursor build, run the first command at checkpoint
`edffed500` in a separate worktree. In a worktree with the new parser
and the loop-carried enum change to `SplitProducts`, use the following
command with the absolute path to the checkpoint output directory.

```sh
python3 scripts/json_cursor_spike.py target/json-cursor --compare "$CHECKPOINT_DIR" --runs 10
```

This checks the saved and current binaries on the same corpus before
timing each of them alongside hand-written C. To measure just the parser edits, use the same command
with the original compiler's enum handling.

The [driver](../../core/.jvm/src/test/scala/dev/bosatsu/matchless/JsonCursorSpike.scala)
typechecks the real parser and dependencies. The [runner](../../scripts/json_cursor_spike.py)
verifies the source against the checked-in file and checks the lowering
in the generated C. It saves the source, generated C, inputs and
`samples.json`. Regenerate after changing the compiler or its dependencies.

Each parser takes a Bosatsu UTF-8 string and builds a full `Option[Json]`
with the same GC, constructors, lists and ordered object entries. C uses
recursive descent, a byte pointer, a reusable escape buffer and direct
linking of fresh list cells. It uses the same conversions for big integers,
floats and quoted non-finite numbers. The reference caps recursion at 256
levels. The comparison includes 64 nested arrays. A separate
[Value test](../../core/src/test/scala/dev/bosatsu/BosatsuJsonTest.scala)
exercises 4,096 levels in Bosatsu.

Both builds matched the reference on 167 inputs, including under UBSan.
Checks compare acceptance and `eq_Json` on complete results outside the
timings. The corpus includes malformed input, duplicate keys, surrogate
pairs, escapes, multibyte text, arbitrary-precision integers and 100
seeded examples. A separate differential check compared every quoted
sequence of zero to five fragments drawn from `a`, a quote, a
backslash, `n`, `\u0041`, `\ud834`, `\udd1e`, a raw tab and `👋`.
Both modes agreed with C on all 66,430 strings, including the 4,193
that parsed successfully.

#### End-to-end times

Times are **microseconds per parse** on arm64 with Apple Clang 21 and
`-O3 -flto`. Ten rounds rotate and reverse the order of both checkpoint
binaries, both combined builds and hand C. Each process starts with a
fresh GC heap, warms up and calibrates repetitions per input, then measures
five batches with a monotonic clock.
The table shows medians of the per-process medians. Ratios use paired
times within each round before taking the median. Input construction,
file I/O, comparison and rendering are outside the timed region.

| Input | Bytes | Off | On | Hand C | On / off | On / C |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| [Dependencies](../../c_runtime/deps.json) | 779 | 19.5 | 6.6 | 2.01 | 0.34× | 3.45× |
| [Library config](../../test_workspace/core_alpha_conf.json) | 1,056 | 25.7 | 9.19 | 3.61 | 0.36× | 2.49× |
| [Code plan](../code-plans/2334-scalawasiz3-failure.json) | 5,795 | 45.8 | 23.9 | 10.8 | 0.57× | 2.35× |
| Plain ASCII string | 1,026 | 4.37 | 3.17 | 1.45 | 0.76× | 2.26× |
| Sparse escapes, Greek | 994 | 6.22 | 3.69 | 1.71 | 0.63× | 2.18× |
| Dense escapes, surrogate pairs | 1,022 | 42.4 | 21 | 2.07 | 0.54× | 10.26× |
| Mixed numbers | 1,465 | 91.6 | 47.4 | 7.61 | 0.53× | 6.18× |
| One record | 71 | 4.07 | 1.23 | 0.351 | 0.33× | 3.66× |
| 16 compact records | 1,162 | 62 | 20 | 5.72 | 0.35× | 3.75× |
| 16 indented records | 2,059 | 101 | 28.9 | 6.71 | 0.31× | 4.41× |
| 32 single-digit integers | 65 | 10.3 | 2.63 | 0.504 | 0.27× | 5.30× |
| 32 short strings | 129 | 11.1 | 3.44 | 2.05 | 0.34× | 1.76× |
| 128 single-digit integers | 257 | 40.4 | 10.2 | 2.05 | 0.27× | 5.00× |
| 128 short strings | 513 | 41.4 | 14.1 | 8 | 0.35× | 1.79× |
| 512 single-digit integers | 1,025 | 151 | 41.2 | 7.99 | 0.28× | 5.38× |
| 512 short strings | 2,049 | 151 | 54.7 | 30.2 | 0.35× | 1.75× |

#### Remaining costs

An array or object still needs a new frame after a comma, along with
list cells for its accumulated results. Both 512-item arrays created
512 array frames. The 16 compact records created 64 array and 64 object
frames. One direction to measure next is keeping the active container
in locals and saving a frame only when entering a nested container.
Whitespace and numeric scanning still materialize suffixes, and number
parsing builds token fragments.
The escape-heavy case creates intermediate digit options and decoded
parts. With the spike enabled it uses 82.1 KiB versus 0.19 KiB for
the plain ASCII string. GC measurements use `GC_get_total_bytes` and
exclude the C reference's `malloc` scratch buffer.

### Initial three-node comparison

These historical results compare six nodes with the initial three-node spike.
Times below are median nanoseconds per call over six pairs, alternating
which version ran first. Each process timed five batches after warmup
and reported their median. Each Value measurement used a fresh JVM.
Both versions used the same Bosatsu source and replay cases. The C binary
was built with Apple Clang 21, `-O3 -flto` on arm64. Python ran on CPython
3.9.6 and Value on Java 21. Compare columns within this run because the
host ran at different speeds during the earlier experiments.

The `one` fixture matches `"$.{c}"` and tests whether `c` is `👋`. The
hit uses `👋` and the miss uses `👋a`. The latter lets `RequireEnd` reject
the input before materializing or storing the first character. Other
workloads use the 256-character padding described below.

| Six nodes → three nodes | C | Python | Value |
| --- | ---: | ---: | ---: |
| Exact character hit | 3.92 → 3.26 | 259.5 → 175.3 | 243.5 → 142 |
| Exact character miss | 4.15 → 2.43 | 232.0 → 121.6 | 171.5 → 80.5 |
| Prefix miss | 2.23 → 2.31 | 175.3 → 179.3 | 93.5 → 99 |
| Suffix miss | 1.83 → 1.84 | 174.6 → 183.0 | 115 → 59.5 |
| Containment miss | — | 219.9 → 206.5 | 234 → 226.5 |
| First `=` split | 29.22 → 30.05 | 426.7 → 418.3 | 357.5 → 265.5 |
| Segmented miss | 2.30 → 2.30 | 340.0 → 321.3 | 71.5 → 66 |
| Segmented hit | 5.99 → 5.54 | 594.9 → 566.3 | 225 → 221 |
| Unicode head and tail | 19.90 → 15.61 | 325.7 → 306.4 | 358 → 261 |
| Equivalent list hit | 366.27 → 367.38 | 20,246 → 18,622 | 8,699.5 → 8,879.5 |

The clearest gain is rejecting the extra character. It took less time in
every pair on all three backends. Median latency fell by 41% in C, 48% in
Python and 53% in Value. Exact hits also improved on median, though C
was faster in four of six pairs. Prefix misses cost slightly more on
median across all three backends. Treat small differences cautiously.
Even the unchanged list code varied by up to 8% between medians, and
the Value timings were sensitive to JIT warmup.

At this stage the standalone `one` function drops ten nodes. All ten other
benchmark functions keep their previous node counts. The harness entry point
`main` grows from 52 to 68 nodes because the smaller `one` now qualifies
for inlining into its tuple of functions. Mode fields, like literals,
are compile-time data and do not contribute additional AST nodes.

### Earlier results

The following historical measurements compare the **synthetic-call spike
→ six nodes** in nanoseconds per call. Lower is better. The C and Python
numbers are medians of eight paired runs, alternating which implementation
ran first. Each native batch uses the median of five measurements after a
warmup. The hand-written C values come from the [reference functions](../../scripts/cursor_spike.c)
in the six-node binary. Value uses the median of five batches after two warmups
in a separate JVM for each compiler. Treat small changes cautiously,
especially in Value where JIT warmup varied between runs.

| Case | Structural nodes | C | Hand C | Python | Value |
| --- | ---: | ---: | ---: | ---: | ---: |
| Prefix miss | 13 → 7 | 1.32 → 1.32 | 1.06 | 102 → 101 | 55 → 34 |
| Suffix miss | 13 → 7 | 1.06 → 1.06 | 1.06 | 101 → 100 | 34 → 34 |
| Containment miss | 13 → 7 | — | — | 110 → 110 | 127 → 137 |
| First `=` split | 47 → 40 | 15.24 → 15.58 | 15.54 | 229 → 233 | 193 → 150 |
| Segmented miss | 34 → 22 | 1.32 → 1.33 | 1.32 | 215 → 185 | 29 → 40 |
| Segmented hit | 34 → 22 | 3.18 → 3.44 | 2.65 | 342 → 316 | 150 → 93 |
| Unicode head and tail | 37 → 31 | 15.20 → 8.70 | — | 242 → 178 | 236 → 127 |
| Equivalent list hit | 74 → 74 | 276 → 212 | 211 | 10,830 → 10,804 | 5,150 → 5,021 |

The list lowering is unchanged between spikes. The hand-written list
reference moved with the generated code, so the C difference on that row
is not evidence of a list optimization. Counts include mutable binders and
write targets. A literal stored as an instruction field is not an AST node.

For scale, here is the **old lowering → six nodes** from a single
driver run, including its own warmup and five measured batches.

| Case | Structural nodes | C | Python | Value |
| --- | ---: | ---: | ---: | ---: |
| First `=` split | 120 → 40 | 84.08 → 15.04 | 902 → 242 | 642 → 150 |
| Segmented miss | 158 → 22 | 15,098 → 1.52 | 95,176 → 178 | 89,182 → 40 |
| Segmented hit | 158 → 22 | 127.19 → 3.96 | 877 → 310 | 633 → 93 |
| Unicode head and tail | 37 → 31 | 14.60 → 8.36 | 239 → 178 | 225 → 127 |
| Equivalent list hit | 176 → 74 | 278 → 213 | 11,942 → 10,650 | 14,311 → 5,021 |

The miss input is `p` followed by 256 copies of `a`. The hit appends `b`.
The split replaces the middle byte of the miss with `=`. The character case
prepends `👋` to the miss. Inputs are reused and branch outcomes are
predictable. This particularly favors early rejection and exaggerates its
impact relative to general workloads. Tiny C timings include an indirect
call and are sensitive to clock speed. The search order explains most of
the gain over the old lowering.

## Coverage and limits

The native checks and all 109 replay pairs passed under Clang’s
undefined-behavior sanitizer.
The driver checks 286 Value results, 2,813 Python inputs, native examples,
generated code shapes and EDN round trips. Cases include embedded NULs,
short and heap strings, astral delimiters, overlapping retries and empty
captures. Native checks also cover raw byte offsets, aliased inputs,
empty needles and unchanged destinations on failure. The ScalaCheck EDN
and ordering suites generate the cursor constant, all three operations and all five modes. The
[equivalence suite](../../core/src/test/scala/dev/bosatsu/matchless/SequencePatternLawsTest.scala)
replays 22 boundary cases and 13 seeded ScalaCheck cases on all three
backends, including guard and branch variants. The separate [JSON
benchmark](#json-parser) covers complete parses with the C backend.

The JVM checks an `indexOf` result against the upper bound and can inspect
text past that bound. Guarded retries can still materialize a suffix on each
attempt. Cursor reuse across tokenizer iterations and shared dispatch
across arms remain open.
