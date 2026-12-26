# Matchless cursor spike

The [three string instructions](matchless-optimization-tasks.md#string-instructions)
are `StringFind`, `StringNext` and `StringSlice`. They preserve the bounded
search and retry order of the six-node spike. An exact character match now
checks the end as part of the step. Its benchmark function shrinks from
27 to 17 Matchless nodes. No public externals or intermediate `Option`
values are needed.

The C target is a few percent of a good hand-written implementation for
each pattern. The [native comparison](#native-comparison) measures all
eleven fixtures, including guarded and capturing patterns.

## Reproduce

From the repository root, with sbt, Python 3, Clang with LTO, and
`pkg-config` entries for `bdw-gc` and `libuv`, run

```sh
python3 scripts/cursor_spike.py target/cursor-spike
python3 scripts/cursor_spike.py target/cursor-spike --reuse --only cursor --native-runs 11
```

The [driver](../../scripts/cursor_spike.py) compiles the same
[Bosatsu source](../../core/.jvm/src/test/scala/dev/bosatsu/matchless/CursorSpike.scala)
in separate JVMs. It writes `probe.edn`, `probe.c`, `probe.py` and the native
benchmark to `base` and `cursor`. Only the latter enables
`-Dbosatsu.cursorSpike=true`. Use `--reuse` to repeat C and Python checks
or `--only cursor` to run just the spike. The flag selects the lowering.
Both modes understand the new nodes in an input Matchless tree.

To run only the [String and List laws](matchless-optimization-tasks.md#23-check-equivalent-patterns-with-scalacheck)
in the Value interpreter, use

```sh
for flag in true false
do
  sbt -Dsbt.supershell=false -Dbosatsu.cursorSpike=$flag \
    'coreJVM/testOnly dev.bosatsu.matchless.SequencePatternLawsTest'
done
```

Each run checks 60 general cases and 60 delimiter retries plus a shared
replay sample. Each case runs through the default typed and local
optimizations and through raw Matchless lowering with typed passes off.
The Python driver above writes `laws.bosatsu`, `laws.c` and `laws.py`
for the same replay sample. It passes the subjects to generated functions
at runtime and checks the selected branch and every capture against the
Scala oracle. A failing backend reports the representation and zero-based
index into the corresponding list in `laws.bosatsu`.

The Matchless, evaluation and backend suites passed with both flag settings.
To repeat those checks, run

```sh
for flag in true false
do
  sbt -Dsbt.supershell=false -Dbosatsu.cursorSpike=$flag \
    'coreJVM/testOnly dev.bosatsu.matchless.* dev.bosatsu.EvaluationTest dev.bosatsu.codegen.clang.ClangGenTest dev.bosatsu.codegen.python.PythonGenTest'
done
```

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
  `StringSlice` materializes captures.
- The [C helpers](../../c_runtime/bosatsu_runtime.h) receive UTF-8 literals
  with byte lengths, constant modes and optional output pointers. Clang
  can specialize each call. A character is a tiny UTF-8 string. The next
  step reads the leading byte, packs the requested bytes and advances by
  that width. On arm64 the linked segmented predicate calls only `memchr`.
  Prefix and suffix make no calls. The exact character predicate takes a
  direct equality path on tiny strings and supports heap strings too.
  Cursors fit in an unsigned 63-bit offset.
- [StringWindow](../../core/src/main/scala/dev/bosatsu/codegen/clang/StringWindow.scala)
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
  searches the interpreter assigns private cursor slots at compile time and
  uses one small integer array per evaluation. Captured values and escaping
  positions still use ordinary cells. Unsupported shapes use the ordinary
  interpreter. No mutable scratch storage is shared between calls.
- [StringLoop](../../core/src/main/scala/dev/bosatsu/matchless/StringLoop.scala)
  recognizes an `Advance` step followed by a slice of the same subject
  beginning at its output cursor. This preserves the existing C optimization
  for folds whose only use of the tail is the next iteration. A `RequireEnd`
  test would impose an additional constraint and cannot use that rewrite.

For `"p${_}a${_}b"`, the generated predicate checks the prefix and suffix
before looking for `a`. A missing `b` rules out every split. The final
`find` needs no output.

```clojure
(fn [s]
  (if (let-mut [!26]
        (and (str/find? :prefix s 0 nil "p" nil !26)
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

For `"$.{c}"`, the test is `(str/next? :require-end s 0 !0 nil)`.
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

For scale, here is the **default lowering → six nodes** from a single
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
the gain over the default lowering.

## Coverage and limits

The C checks and all 94 replay pairs passed under Clang undefined-behavior
sanitization with the spike enabled.
The driver checks 286 Value results, 2,813 Python inputs, native examples,
generated code shapes and EDN round trips. Cases include embedded NULs,
short and heap strings, astral delimiters, overlapping retries and empty
captures. Native checks also cover the maximum cursor, aliased inputs,
empty needles and unchanged destinations on failure. The ScalaCheck EDN
and ordering suites generate all three nodes and all five modes. The
[equivalence suite](../../core/src/test/scala/dev/bosatsu/matchless/SequencePatternLawsTest.scala)
replays 17 boundary cases and 13 seeded ScalaCheck cases on all three
backends. These expand to 94 pairs of functions per backend and flag
setting, including the guard and branch variants. Parser benchmarks
remain open.

The spike covers unguarded literal runs with captures, one guarded delimiter
between globs, a single character with an optional tail and lists with ignored
splices between single literals. Other shapes use the existing matcher.
The JVM checks an `indexOf` result against the upper bound and can inspect
text past that bound. Guarded retries can still materialize a suffix on each
attempt. General character runs, nested backtracking, cursor reuse across
tokenizer iterations and shared dispatch across arms remain open. Keep the
lowering opt-in while these workloads and external backends are evaluated.
