# Matchless cursor spike

**Keep the existing `Expr` and `BoolExpr` variants.** The
[shared search plan](matchless-optimization-tasks.md#2-string-and-list-pattern-matching)
can produce efficient code for literal runs, captures and a guarded split.
The largest gain in this experiment came from choosing the order of the
tests. No new Matchless node was needed to express that order.

## Reproduce

Run from the repository root with sbt, Python 3, Clang with LTO, and
`pkg-config` entries for `bdw-gc` and `libuv`.

```sh
python3 scripts/cursor_spike.py target/cursor-spike
```

The [driver](../../scripts/cursor_spike.py) runs the same
[Bosatsu source](../../core/.jvm/src/test/scala/dev/bosatsu/matchless/CursorSpike.scala)
in separate JVMs. It leaves `probe.edn`, `probe.c`, `probe.py` and the native
benchmark in the `base` and `cursor` subdirectories. Only the latter enables
`-Dbosatsu.cursorSpike=true`. Use `--reuse` to repeat the C and Python checks
on existing output. The baseline uses the original lowering after the common
segment builder has been factored out.

## What changed

- [SequencePlan](../../core/src/main/scala/dev/bosatsu/matchless/SequencePlan.scala)
  separates interior runs from an anchored final run. The string and list
  lowerings share this decision. Lists visit the last cell in traversal
  order. Strings can check the end first.
- [StringCursor](../../core/src/main/scala/dev/bosatsu/matchless/StringCursor.scala)
  encodes saturated calls using `App` and a synthetic global. Existing
  `LetBool` and signed Int64 `Compare` test for a miss. The shared extractor
  recognizes the check so Python and Value can omit an unused position.
  All fixtures round-trip through the existing Matchless EDN codec.
- For `"p${_}a${_}b"`, check both anchors before searching for `a`. A missing
  `b` rules out every split. For `"p${_}aa${mid}ab"` on `paab`, the suffix
  exists but overlaps the only `aa`. Limiting the find to the interval
  before the suffix rejects that input. On `paaab`, it returns an empty
  capture. The JVM checks the found position against the limit.
- The [C helpers](../../c_runtime/bosatsu_runtime.h) use length-delimited
  UTF-8 literals, `memchr` and `memcmp`. Inspection of the linked arm64
  release binary showed a single `memchr` call in the segmented predicate
  and no calls in the prefix, suffix or list predicates. The Int64 conversions
  disappear. The split still constructs the two requested strings and pair.
- Python emits `startswith`, `endswith`, `in`, bounded `find` and slices on
  native indices. Value compiles the calls into scoped functions using JVM
  string operations. Both avoid constructing partition results during scans.
- The list fast path handles ignored splices separated by individual literals.
  It uses one mutable tail and existing `WhileExpr` loops. A terminal
  one-item run can stop at the last nonempty cell. The optimized list
  predicate has 74 structural nodes, down from 176. The string predicate
  goes from 158 to 34 and the split from 120 to 47. Prefix and containment
  each grow from 11 to 13 because the calls name the operation and offset.

## Measurements

One local run on macOS arm64 with Apple Clang 21 (`-O3 -flto`), CPython
3.9.6 and Java 21. Values are median nanoseconds per call over five batches
after warmup. Each arrow runs from baseline to spike. The hand-written C
column uses the [reference functions](../../scripts/cursor_spike.c) timed
in the same executable as the spike.

| Case | C | Hand-written C | Python | Value |
| --- | ---: | ---: | ---: | ---: |
| Prefix miss | 5.82 → 1.68 | 1.60 | 185 → 107 | 54 → 27 |
| Suffix miss | 80.32 → 1.27 | 1.27 | 192 → 111 | 314 → 43 |
| First `=` split | 83.38 → 15.54 | 15.44 | 907 → 248 | 788 → 229 |
| Segmented string miss | 14,516 → 1.86 | 1.78 | 96,385 → 215 | 127,530 → 37 |
| Segmented string hit | 149.93 → 4.02 | 3.68 | 866 → 348 | 751 → 148 |
| Equivalent list hit | 274.75 → 256.70 | 246.85 | 12,315 → 11,106 | 15,457 → 5,957 |

The miss input is `p` followed by 256 copies of `a`. The hit appends `b`.
The split replaces the middle byte of the miss with `=`. Inputs are reused
and the branch outcomes are predictable. This particularly favors early
rejection and exaggerates its impact relative to general workloads. Tiny
C timings include an indirect call and are sensitive to clock speed. Compare
the generated code with its paired reference before interpreting ratios.

## Limits and next checks

The driver checks 189 Value results, 2,813 Python inputs and native cases
including embedded NULs, short and heap strings, astral delimiters, repeated
separators and overlapping retries. It also checks generated code shapes.
These examples do not replace the proposed ScalaCheck laws or parser benchmarks.

The spike covers unguarded literal runs with captures, one guarded delimiter
between globs, and the list subset above. Other shapes use the existing
matcher. Guarded retries can still materialize a suffix on each attempt.
Character runs, general nested backtracking, cursor reuse across tokenizer
iterations and sharing dispatch across arms remain open.

Before enabling this by default, verify library dependency handling and
external backends for synthetic globals. Python relies on recognizing the
checked binding to keep positions native. Exercise that invariant across
optimization passes. Measure capture-heavy guards and real parser loops
before considering any new node. A useful comparison would isolate a
specific cost that remains after specialization, such as repeated decoding
or position boxing, and show a faster implementation on the same workload.
