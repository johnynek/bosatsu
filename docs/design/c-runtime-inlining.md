# Inlining the C runtime allocator

Keep the free-list pop in [`bsts_alloc_cell`](../../c_runtime/bosatsu_alloc_internal.h)
eligible for inlining and leave refills in the cold `bsts_alloc_cell_slow`.
The [generated constructors](../../c_runtime/typegen.py) pass a constant
allocation size, so the compiler can specialize the free-list lookup.
Let link-time optimization (LTO) decide which constructors to inline.

## Evidence at Bosatsu `7dfbae842eacd2d6460a9d0b3f3b830ebac7e84a`

Across five [Zafu Game programs](https://github.com/johnynek/zafu/tree/e90f4f64bd53350bb56161852a8a8f5d4304a1b9/src/Zafu/Benchmark/Game),
the default build delivered **4.8% higher throughput** than a build with
only `bsts_alloc_cell` marked `noinline`. The cost was **38.4% more linked
code** (1,056,428 vs 763,328 bytes of Mach-O `__TEXT,__text` summed over
the five executables). Binary Trees, Fannkuch Redux and N-body accounted
for most of the benefit.

The table shows the median change in elapsed time relative to default LTO
within paired rounds. **Positive means slower.** The last column blocks
inlining only at direct calls from generated code to `alloc_struct2`,
leaving the allocator eligible for inlining.

| Program | Input | Rounds | `bsts_alloc_cell` out of line | `alloc_struct2` out of line |
|---|---:|---:|---:|---:|
| Binary Trees | 21 | 3 | +12.1% | +2.0% |
| Fannkuch Redux | 11 | 3 | +7.6% | −2.0% |
| Mandelbrot | 16,000 | 3 | +1.3% | +0.4% |
| N-body | 50,000,000 | 3 | +5.0% | +0.4% |
| Spectral Norm | 5,500 | 10 | −1.3% | −0.9% |

The geometric mean of the five median time ratios gives each program equal
weight. Keeping `alloc_struct2` out of line changed elapsed time by just
−0.04% overall.

We also ran ten rounds at inputs 18, 10, 5,600, 8,000,000 and 5,500 in
table order. Keeping the allocator out of line increased elapsed time by
4.5%. Blocking inlining at direct calls from generated code to all numbered
struct, enum and tagless constructors cost 3.5%. Extending that restriction
to all direct calls into the runtime archive cost 4.6%.

## What to recheck

Results varied across Fannkuch Redux runs. Keeping `alloc_struct2` out of
line saved 4.4% elapsed time in 20 pairs at N=10 and 2.0% at N=11. At the
suite's N=12, a single pair took 13.2% longer but used only 0.4% more
cycles. Core placement and context switches differed enough to make that
pair inconclusive. Repeat at the target input before tuning for this case.

Compare hot code as well as total size when evaluating cache effects. Each default
executable exceeded the M3 performance core's 192 KiB L1 instruction cache,
yet the frequently sampled Bosatsu functions in each spanned under 11 KiB.
That estimate counts whole functions with at least five leaf samples and
excludes shared libraries. We did not measure cache misses directly.

These measurements used an Apple M3, Apple Clang 21.0.0 and `-O3 -flto`.
Zafu's imports and numeric conversions were adapted to the measured Bosatsu
API. Each variant used the same generated C for a given program. Runs
interleaved the builds, timed fresh processes from launch through exit,
and checked that outputs matched byte for byte at each input.
