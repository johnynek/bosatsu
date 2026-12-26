# Matchless cursor spike

The [six string instructions](matchless-optimization-tasks.md#string-instructions)
keep the search order of the original spike and remove its compiler-only
functions. The segmented predicate shrinks from 34 to 22 structural nodes.
The C split still takes about 15 ns and the Unicode head-and-tail case
improves on all three backends. There are tradeoffs. In this run a segmented
hit takes slightly longer in C and a segmented miss takes longer in Value.

## Reproduce

From the repository root, with sbt, Python 3, Clang with LTO, and
`pkg-config` entries for `bdw-gc` and `libuv`, run

```sh
python3 scripts/cursor_spike.py target/cursor-spike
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

The earlier implementation is at `d1a92e14c`. It needs its own checkout
and matching C header. Its driver covers the original nine fixtures. For
the comparison below, the two additional character fixtures were also run
on that compiler before replacing the synthetic calls. Both used the
general character matcher there.

## What changed

- [SequencePlan](../../core/src/main/scala/dev/bosatsu/matchless/SequencePlan.scala)
  still separates interior runs from an anchored final run. The string and
  list lowerings share this decision. Lists visit the last cell in traversal
  order. Strings can check the end first.
- [StringMatcher](../../core/src/main/scala/dev/bosatsu/matchless/StringMatcher.scala)
  emits `StringPrefix`, `StringSuffix`, `StringFind` and `StringNext` as
  predicates. They write optional results only on success. `StringSlice`
  materializes captures. `StringEnd` supplies the final boundary for an
  exact character match. No synthetic globals, additional source functions,
  failure sentinels in Matchless or extra list nodes are needed.
- The [C helpers](../../c_runtime/bosatsu_runtime.h) receive UTF-8 literals
  with byte lengths and optional output pointers. A character is already
  represented as a tiny UTF-8 string. The next step reads the leading byte,
  packs the requested bytes and advances by that width. On arm64 the linked
  segmented predicate calls only `memchr`. The prefix and suffix predicates
  make no calls. Packing cursors as unsigned 63-bit offsets removed a slow
  path for arbitrary precision integers from the segmented hit.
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
  also recognizes a character step followed by a slice of the same subject
  beginning at its output cursor. This preserves the existing C optimization
  for folds whose only use of the tail is the next iteration.

For `"p${_}a${_}b"`, the generated predicate checks the prefix and suffix
before looking for `a`. A missing `b` rules out every split. The final
`find` needs no output.

```clojure
(fn [s]
  (if (let-mut [!26]
        (and (str/prefix? s 0 "p" !26)
             (let-mut [!27]
               (and (str/suffix? s !26 "b" !27)
                    (str/find? s !26 !27 "a" nil nil)))))
    true
    false))
```

For `"p${_}aa${mid}ab"` on `paab`, the suffix exists but overlaps the
only `aa`. Bounding the find by the suffix start rejects the input. On
`paaab`, the result is an empty capture. A guard rejecting a candidate
in `aaa` can retry the delimiter `aa` at its second occurrence by advancing
one code point from the first match's start.

## Measurements

All times are nanoseconds per call on macOS arm64, Apple Clang 21
(`-O3 -flto`), CPython 3.9.6 and Java 21. Each arrow compares the
**synthetic-call spike → six nodes**. Lower is better. The C and Python
numbers are medians of eight paired runs, alternating which implementation
ran first. Each native batch uses the median of five measurements after a
warmup. The hand-written C values come from the [reference functions](../../scripts/cursor_spike.c)
in the new binary. Value uses the median of five batches after two warmups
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

The C checks also passed under Clang undefined-behavior sanitization.
The driver checks 286 Value results, 2,813 Python inputs, native examples,
generated code shapes and EDN round trips. Cases include embedded NULs,
short and heap strings, astral delimiters, overlapping retries and empty
captures. Native checks also cover the maximum cursor, aliased inputs,
empty needles and unchanged destinations on failure. The ScalaCheck EDN
and ordering suites generate all six nodes. The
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
