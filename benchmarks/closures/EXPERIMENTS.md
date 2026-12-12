# Closure calling convention experiments

Both prototypes started from the [same baseline](BASELINE.md), including
the required change to `entry-support.rkt`. Each experiment compares its
own control with a single change. The [combined run](#combined-run)
measures the two changes together in the production compiler. The
[tail helper comparison](#non-escaping-tail-helpers) starts from that compiler.

## Protocol

The [seven workloads](README.md) ran in split mode on the baseline machine.
For each workload the control and prototype alternated first position in fresh
Node processes. Each process discarded two warmups and contributed three timed
batches. The tables use the median of those batch times and sum the seven
medians for the total. `lattice2` dominates the total, so inspect individual
rows as well.

Both comparisons used four process pairs for `lattice2`. For the other six
programs the binary experiment used ten pairs and the direct experiment six.
All timings exclude allocation probes. A separate instrumented build checked
the dynamic counts in five batches for each workload. The checks include full
output comparison with Racket, even for warmups. The allocation tables count
one batch per workload.

WebRacket build time sums per-program medians after a warmup, with six
alternating compile pairs for binary dispatch and four for wider direct calls.
The isolated compiler copies had higher build times than the regular checkout.
Compare within each experiment. Engine time sums the program compile medians
and one shared runtime compile median. Small changes in these measurements
are within observed run-to-run variation.

## Indirect calls with two arguments

The prototype gives ordinary
fixed binary closures a `$BinaryClosureCode` entry in their existing code
field. Generated binary calls pass both operands to a shared helper. If the
code type matches, the helper tail-calls it directly. Otherwise it allocates
`$Args` and uses the original invoker. The runtime can unpack an existing
array after checking arity or selecting a case arm. Direct calls and the
unary helper keep their original calling conventions.

| Workload | Before ms | After ms | Time | Before arrays | After arrays | Arrays | Program bytes added |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| tak | 9.08 | 9.08 | +0.08% | 508,872 | 508,872 | 0.00% | 19 |
| cpstak | 11.47 | 11.29 | -1.62% | 508,880 | 508,880 | 0.00% | 19 |
| scheme-c2 | 7.92 | 7.86 | -0.76% | 352,000 | 352,000 | 0.00% | 17 |
| scheme-i2 | 54.93 | 54.89 | -0.06% | 103,000 | 103,000 | 0.00% | 18 |
| lattice2 | 3,713.44 | 3,415.41 | -8.03% | 102,063,827 | 20,838,485 | -79.58% | 130 |
| mazefun | 70.24 | 70.23 | -0.01% | 870,000 | 801,450 | -7.88% | 215 |
| nfa | 61.05 | 60.82 | -0.39% | 0 | 0 | — | 19 |
| **Total** | 3,928.14 | 3,629.59 | -7.60% | 104,406,579 | 23,112,687 | -77.86% | 437 |

| Metric | Before | After | Change |
| --- | ---: | ---: | ---: |
| WebRacket build, ms | 3,826.50 | 3,842.30 | +0.41% |
| Engine compilation, ms | 4.08 | 3.98 | -2.39% |
| Program bytes | 177,532 | 177,969 | +0.25% |
| Runtime bytes | 1,090,746 | 1,090,885 | +0.01% |
| Combined bytes | 1,268,278 | 1,268,854 | +0.05% |
| Argument slots | 228,735,688 | 66,147,904 | -71.08% |

The paired samples show a
consistent benefit in `lattice2`. All four process pairs improved, with
a median paired change of −7.55%. The program contains seven indirect binary
sites. They avoided 81,225,342 arrays, including 21,284,146 tail calls.
The five sites in `mazefun` avoided 68,550 arrays, with 6,600 generic
fallbacks. The timing change there was negligible. The other five programs
had no indirect binary calls. Their timing changes provide a check on noise.

The total saving was 81,293,892 arrays and 162,587,784 slots. Outside
`lattice2`, the saving was 2.93% of arrays. Program and runtime size together
grew 576 bytes.

## Direct calls with three or four arguments

The second prototype raises
the existing limit on scalar parameters from two to four. It uses the
existing direct-call transformation only when an eligible body, the number
of arguments and the packed operands are known. The checked array adapter
remains available to generic callers. This needs no new runtime type or
indirect dispatch test.

| Workload | Before ms | After ms | Time | Before arrays | After arrays | Arrays | Program bytes added |
| --- | ---: | ---: | ---: | ---: | ---: | ---: | ---: |
| tak | 9.28 | 8.63 | -6.97% | 508,872 | 0 | -100.00% | 24 |
| cpstak | 11.47 | 10.28 | -10.37% | 508,880 | 0 | -100.00% | 61 |
| scheme-c2 | 8.10 | 8.10 | -0.08% | 352,000 | 352,000 | 0.00% | 0 |
| scheme-i2 | 54.83 | 54.93 | +0.18% | 103,000 | 0 | -100.00% | 34 |
| lattice2 | 3,698.29 | 3,689.52 | -0.24% | 102,063,827 | 83,526,140 | -18.16% | 108 |
| mazefun | 69.75 | 68.58 | -1.67% | 870,000 | 87,100 | -89.99% | 240 |
| nfa | 60.97 | 61.26 | +0.48% | 0 | 0 | — | 0 |
| **Total** | 3,912.68 | 3,901.29 | -0.29% | 104,406,579 | 83,965,240 | -19.58% | 467 |

| Metric | Before | After | Change |
| --- | ---: | ---: | ---: |
| WebRacket build, ms | 4,403.62 | 4,304.85 | -2.24% |
| Engine compilation, ms | 4.06 | 4.05 | -0.18% |
| Program bytes | 177,532 | 177,999 | +0.26% |
| Runtime bytes | 1,090,746 | 1,090,746 | 0.00% |
| Combined bytes | 1,268,278 | 1,268,745 | +0.04% |
| Argument slots | 228,735,688 | 166,650,192 | -27.14% |

The direct-call measurements
showed lower times in all six paired processes for `tak`, `cpstak` and
`mazefun`. Removing 103,000 arrays from `scheme-i2` had little effect
on execution time. Direct calls with three arguments saved 19,679,860
arrays and those with four saved 761,479. Together they avoided 20,441,339
arrays and 62,085,496 slots. The measurements show no clear overall
build-time penalty or improvement. The first direct build round overlapped
counter collection for the binary experiment. Timed Node runs were separate.

## Correctness and cost on test-basics

All six `test-basics` chunks matched the existing outputs byte for byte
with and without allocation counters, including the two existing false
assertions. These are fresh size measurements. Constant ordering can vary
between builds.

| Version | Arrays | Saved | Combined bytes | Size change |
| --- | ---: | ---: | ---: | ---: |
| Control | 7,410 | 0 | 3,197,387 | — |
| Binary | 7,405 | 5 (0.07%) | 3,199,748 | +2,361 (0.074%) |
| Direct | 7,152 | 258 (3.48%) | 3,197,831 | +444 (0.014%) |

The focused probes checked both monolithic and split output, including
callbacks, `apply`, case arms, arity failures, evaluation order and deep
tail calls. The initial binary helper duplicated the generated body's
debug invocation tick. The corrected patch leaves it to the body and
preserves the existing unary behavior. Both runtime modes now report the
same invocation counts as the control. This correction affects only builds
with procedure debugging enabled.

## Why cpstak carries four to six captures

The [kernel](kernels/cpstak.sch) nests three callbacks. The current lifted
`tak` takes a closure argument whose only field points back to itself.
Each callback carries this same procedure reference in addition to its data.

| Callback | Captured values | Width now | Without tak |
| --- | --- | ---: | ---: |
| Receives v1 | x, y, z, k, tak | 5 | 4 |
| Receives v2 | x, y, z, k, v1, tak | 6 | 5 |
| Receives v3 | k, v1, v2, tak | 4 | 3 |

The [direct self-binding guard](../../pkgs/webracket-lib/compiler/compiler.rkt#L13648)
conservatively retains the binder when a nested lambda captures it. Replacing
the parent's self field with its `$clos` alone would leave all three callback
widths unchanged. To remove the reference throughout the chain, prove that the
immutable recursive binding occurs only as the operator of exact direct calls,
including in descendants. Verify that the lifted body needs no other environment,
preserve arity diagnostics and debug probes, then use a label-only call and
recompute layouts. Any observable use of the procedure or possible assignment
must block the rewrite.

Each callback is created 127,216 times. This change could move the third
callback into the three-field layout, avoiding 127,216 of 381,648 `$Free`
arrays (33.33%) and 763,296 of 1,908,240 array slots (40.00%) in `cpstak`.
Three slots per affected third callback move inline. This estimate concerns
environment storage. The callbacks themselves still escape to `tak`.

## Candidates for escape analysis

Four local recursive helpers in [lattice2](kernels/lattice2.sch) account
for most ordinary closure allocations. Per-site counters
attribute each allocation to its exact lifted function. In the baseline
Wasm each helper is immediately called directly and recurs by a direct
tail call. None of these four uses requires exposing the helper as a
first-class value.

| Helper | Captures | Closures | Share of lattice2 |
| --- | --- | ---: | ---: |
| `lex-fixed` → `check` | `base`, `fixed` | 18,071,616 | 80.17% |
| `map-and` → `drudge` | `proc` | 1,553,281 | 6.89% |
| `select-map` → `select-a` | `test`, `func` | 310,714 | 1.38% |
| `zulu-select` → `select-a` | `test` | 155,357 | 0.69% |
| **Total** | | **20,090,968** | **89.13%** |

The [tail helper optimization](#non-escaping-tail-helpers) eliminated all
four allocations. The two callbacks supplied to `map-and` in `maps-1` still
require reasoning about how another function uses its parameters.

## Combined run

The [combined measurements](combined.json) reproduce the projection
exactly. Stage 1 eliminated 20,441,339 argument arrays at direct calls.
Stage 2 eliminated another 81,293,892 at indirect binary calls. Every
workload retained the same call counts by arity and tail position, closure
counts by capture width and environment array counts as the [baseline](baseline.json).

| Program | Baseline arrays | Combined arrays | Reduction | Baseline ms | Combined ms |
| --- | ---: | ---: | ---: | ---: | ---: |
| tak | 508,872 | 0 | 100% | 8.84 | 8.88 |
| cpstak | 508,880 | 0 | 100% | 11.46 | 10.44 |
| scheme-c2 | 352,000 | 352,000 | 0.00% | 8.15 | 8.04 |
| scheme-i2 | 103,000 | 0 | 100% | 54.75 | 55.08 |
| lattice2 | 102,063,827 | 2,300,798 | 97.75% | 3,679.44 | 3,506.66 |
| mazefun | 870,000 | 18,550 | 97.87% | 68.54 | 67.92 |
| nfa | 0 | 0 | — | 60.57 | 62.17 |
| **Total** | **104,406,579** | **2,671,348** | **97.44%** | **3,891.75** | **3,719.19** |

| Metric | Baseline | Combined | Change |
| --- | ---: | ---: | ---: |
| Argument slots | 228,735,688 | 4,062,408 | −98.22% |
| Program bytes | 177,532 | 178,435 | +0.51% |
| Runtime bytes | 1,090,746 | 1,090,885 | +0.01% |
| Combined bytes | 1,268,278 | 1,269,320 | +0.08% |
| WebRacket build, ms | 1,313.31 | 1,140.91 | −13.13% |
| Engine compilation, ms | 4.093 | 4.085 | −0.18% |
| Execution, ms | 3,891.75 | 3,719.19 | −4.43% |

Both runs used the [standard suite protocol](README.md) in the regular
checkout. Their timings were collected separately. The execution difference
comes almost entirely from `lattice2`. The paired experiments above give
better evidence for individual speedups. The build-time difference alone
does not establish a compiler speedup.

All six `test-basics` chunks produced identical output to the baseline.
Arrays fell from 7,410 to 7,147 (3.55%) and slots from 10,081 to 9,215
(8.59%). The runtime still allocated 5,464 arrays. The two existing false
assertions were `inexact-real?` and `printer boolean parameters`.

## Non-escaping tail helpers

Compared with `bf747f45b`, the [direct argument pass](../../pkgs/webracket-lib/compiler/runtime-wasm/direct-arguments.rkt)
now passes up to three captures directly to eligible recursive helpers.
Site counters confirmed the four reductions in `lattice2` above, including
all 18,071,616 allocations of `check`. The same rule eliminated all 34,750
allocations of [foldl-aux](kernels/mazefun.sch#L28) in `mazefun`. Every
other site retained its previous count.

| Workload | Closures before | After | Saved | Reduction | Before ms | After ms |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| tak | 0 | 0 | 0 | — | 8.66 | 8.70 |
| cpstak | 381,664 | 381,664 | 0 | 0% | 10.36 | 10.30 |
| scheme-c2 | 116,501 | 116,501 | 0 | 0% | 8.07 | 8.02 |
| scheme-i2 | 1 | 1 | 0 | 0% | 55.31 | 54.85 |
| lattice2 | 22,541,652 | 2,450,684 | 20,090,968 | 89.13% | 3,480.67 | 3,403.81 |
| mazefun | 75,651 | 40,901 | 34,750 | 45.93% | 68.29 | 68.79 |
| nfa | 30,001 | 30,001 | 0 | 0% | 60.51 | 61.33 |
| **Total** | **23,145,470** | **3,019,752** | **20,125,718** | **86.95%** | **3,691.87** | **3,615.80** |

Argument arrays (2,671,348), environment arrays (537,005) and call counts
by source arity and tail position were unchanged. All five batches of every
workload matched Racket, including the instrumented copies.

| Metric | Before | After | Change |
| --- | ---: | ---: | ---: |
| Program bytes | 178,435 | 178,115 | −0.18% |
| Runtime bytes | 1,090,885 | 1,090,885 | 0% |
| Combined bytes | 1,269,320 | 1,269,000 | −0.03% |
| WebRacket build, ms | 3,973.03 | 3,887.68 | −2.15% |
| V8 compilation, ms | 4.053 | 4.197 | +3.56% |
| Execution, ms | 3,691.87 | 3,615.80 | −2.06% |

These measurements used isolated copies of both compilers. Six warm build
rounds rotated the program order and alternated which compiler ran first.
Each workload ran in three fresh Node processes per compiler, retaining
nine samples per mode. Totals sum the workload medians and count the
shared runtime once. Compare build times within this pair, since the
isolated compilation setup has different overhead from the ordinary
checkout. The small timing differences give limited evidence about
compiler speed. The lower `lattice2` execution time held in all three pairs.
The `mazefun` median increased by 0.50 ms (0.74%).

Across the six `test-basics` chunks, one two-capture `remove` helper in
chunk 4 qualified. Including startup and runtime allocations, closure
counts fell from 2,664 to 2,663 (0.04%). Argument arrays remained at 7,147
and environment arrays at 414. Each chunk produced byte-identical output,
including the existing `inexact-real?` and `printer boolean parameters`
failures. The sum of median warm compile times over three alternating
rounds rose from 7,777.19 ms to 7,819.23 ms (0.54%).

One diagnostic build took 397 ms for `top-level-forms` in chunk 4.
Eight additional pairs with `--timings` gave medians of 173.5 ms before
and 171 ms after (−1.44%) for that phase. The direct-call pass rose from
2 ms to 3 ms (+1 ms, with millisecond rounding). The median whole build
in these diagnostic pairs rose from 1,527.15 ms to 1,559.53 ms (+2.12%).
Two of the eight optimized builds spent at least 370 ms in garbage collection,
compared with a median of 191.5 ms. The repeated measurements do not
establish a cause for the original outlier.

## Non-escaping callbacks

Starting at `4a3eb5cb0`, the [callback pass](../../pkgs/webracket-lib/compiler/runtime-wasm/callback-arguments.rkt)
specializes a known receiver and its private tail worker. A worker with
one eligible callback label for a capture count calls that entry directly.
Multiple labels with the same capture count share a loop taking a typed
function reference. A worker must use a single callback arity.

| Workload | Closures before | Closures after | Removed | Reduction | Program bytes before | Program bytes after |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| lattice2 | 2,450,684 | 155,372 | 2,295,312 | 93.66% | 29,408 | 31,259 |
| mazefun | 40,901 | 6,151 | 34,750 | 84.96% | 32,360 | 33,305 |
| Other five | 528,167 | 528,167 | 0 | 0% | 116,347 | 116,347 |
| **Total** | **3,019,752** | **689,690** | **2,330,062** | **77.16%** | **178,115** | **180,911** |

Both `map-and` and `select-map` in `lattice2` share a loop between two
predicates. The single `zulu-select` predicate and two `foldl` callbacks
in `mazefun` use direct calls. The latter capture different numbers of
values. The seven sites therefore need five specialized loops. The hybrid
saves 923 program bytes (0.51%) over direct specialization at every site
and 150 bytes (0.08%) over always passing a code reference. All three
strategies removed the same allocations.

The seven kernels allocated 2,671,348 argument arrays and 537,005
environment arrays in both builds. With closures included, the total
fell from 6,228,105 to 3,898,043 (37.41%). The combined call counts by
source arity and tail position agree. Direct calls rose by 1,615,806
to 73,588,569 (+2.25%). Typed references still count as indirect calls.

| Metric | Before | Hybrid | Change |
| --- | ---: | ---: | ---: |
| Program bytes | 178,115 | 180,911 | +1.57% |
| Runtime bytes | 1,090,885 | 1,090,885 | 0% |
| Combined bytes | 1,269,000 | 1,271,796 | +0.22% |
| WebRacket build, ms | 3,806.48 | 3,824.03 | +0.46% |
| V8 compilation, ms | 4.037 | 4.180 | +3.52% |
| Execution, ms | 3,601.49 | 3,550.35 | −1.42% |

Execution improved in all three pairs. Almost all the difference came
from `lattice2`, which fell from 3,389.15 ms to 3,338.47 ms (−1.50%).
`mazefun` went from 68.14 ms to 68.53 ms (+0.57%). These results describe
the paired run on Node v26.3.1. Independent builds can differ in function
order, and the measurements do not establish a general runtime speedup.

The build comparison used six alternating warm rounds in isolated copies
of the compiler. Totals sum the seven per-program medians. Averaging the
elapsed times of whole build rounds instead gives 3,840.92 ms before and
3,951.55 ms after (+2.88%). Five individual hybrid builds took over 700 ms
compared with one control build. These included programs without eligible
sites. The comparison does not isolate a cause for the longer builds.
Execution uses three fresh Node processes per version and benchmark,
two warmup batches and three measured batches per process. Engine
compilation counts the shared runtime once.

No callbacks qualified in the six `test-basics` chunks. The two compilers
produced byte-identical result trees, including the existing
`inexact-real?` and `printer boolean parameters` failures. Both allocated
2,663 closures, 7,147 argument arrays and 414 environment arrays (10,224
total). Across three alternating warm rounds, the sum of the median
build times fell from 8,285.84 ms to 7,809.75 ms (−5.75%).

To check scaling, a synthetic input doubled the number of registered
sites and the length of one body together. Each result is the median of
seven runs of the callback pass over prebuilt functions. A rejected
worker uses the callback as data late in the loop. A rejected callback
uses its own procedure identity and is supplied to many receivers.

| Sites | Accepted, ms | Rejected worker, ms | Rejected callback, ms |
| ---: | ---: | ---: | ---: |
| 512 | 2.413 | 0.072 | 0.295 |
| 1,024 | 4.380 | 0.176 | 0.549 |
| 2,048 | 8.717 | 0.332 | 1.166 |

The [pass](../../pkgs/webracket-lib/compiler/runtime-wasm/callback-arguments.rkt)
bounds the number of worker templates and caches failed analyses. Its
regression checks that 128 sites targeting one worker through two
receivers emit one loop for a common capture count, whether the sites
use a single label or 128 distinct labels.

## Binary subtraction and single-result checks

Starting from `38829a2df`, the first change passes both operands of binary
`-` directly to `$-/2`. The second omits `$expect-one-value` at single-name
bindings of direct primitives with a reviewed [single-result proof](../../docs/primitive-semantics.md#second-compiler-consumer-single-result-proofs).
The last column compares both changes with the starting compiler.

### Seven closure benchmarks

| Metric | Baseline | Binary minus | Both | Change |
| --- | ---: | ---: | ---: | ---: |
| Pairs | 10,808,179 | 6,982,833 | 6,982,833 | -35.39% |
| Tracked allocations | 14,706,222 | 10,880,876 | 10,880,876 | -26.01% |
| Single-value checks | 807,651,168 | 807,651,168 | 248,496,505 | -69.23% |
| Program bytes | 180,911 | 180,789 | 178,838 | -1.15% |
| Bytes including shared runtime | 1,271,796 | 1,271,674 | 1,269,723 | -0.16% |
| WebRacket build (ms) | 1,091.794 | 1,104.744 | 1,056.439 | -3.24% |
| V8 compilation (ms) | 4.103 | 4.123 | 4.153 | +1.21% |
| Execution (ms) | 3,608.550 | 3,601.987 | 2,899.036 | -19.66% |

Tracked allocations count executed pair, closure, argument-array and
capture-array constructors. The last three counts held at 689,690,
2,671,348 and 537,005. The earlier tables omit pairs from their totals.

| Workload | Pairs removed | Checks removed | Baseline ms | Binary minus ms | Both ms | Change |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| tak | 381,648 | 1,399,407 | 8.595 | 7.864 | 6.370 | -25.88% |
| cpstak | 381,648 | 1,399,407 | 10.304 | 9.654 | 8.031 | -22.06% |
| scheme-c2 | 50,000 | 378,499 | 8.072 | 7.780 | 7.400 | -8.33% |
| scheme-i2 | 50,000 | 6,389,999 | 54.752 | 54.838 | 48.007 | -12.32% |
| lattice2 | 0 | 517,321,553 | 3,397.279 | 3,398.090 | 2,744.470 | -19.22% |
| mazefun | 2,962,050 | 10,655,799 | 67.581 | 62.684 | 49.069 | -27.39% |
| nfa | 0 | 21,609,999 | 61.968 | 61.078 | 35.690 | -42.40% |
| Total | 3,825,346 | 559,154,663 | 3,608.550 | 3,601.987 | 2,899.036 | -19.66% |

### Six test-basics chunks

| Metric | Baseline | Binary minus | Both | Change |
| --- | ---: | ---: | ---: | ---: |
| Pairs | 430,100 | 428,461 | 428,461 | -0.38% |
| Tracked allocations | 440,324 | 438,685 | 438,685 | -0.37% |
| Single-value checks | 130,842 | 130,842 | 63,899 | -51.16% |
| Program bytes | 2,109,332 | 2,109,200 | 2,024,337 | -4.03% |
| Bytes including shared runtime | 3,200,217 | 3,200,085 | 3,115,222 | -2.66% |
| WebRacket build (ms) | 5,607.839 | 5,477.088 | 5,290.043 | -5.67% |
| V8 compilation (ms) | 7.142 | 7.301 | 7.151 | +0.13% |
| Execution (ms) | 163.901 | 164.196 | 156.663 | -4.42% |

All three versions produced byte-identical result trees, including the
existing failures for `inexact-real?` and `printer boolean parameters`.
The six chunks still allocated 2,663 closures, 7,147 argument arrays and
414 capture arrays.

### How to read the measurements

Racket 9.3.0.2 and Node 26.3.1 ran on Apple Silicon. Each compiler built
the programs in three warm rounds with rotating program order. Revisions
were built separately, so small build-time differences may reflect machine
load. Each suite counts the 1,090,885-byte shared runtime once in its
Wasm size and V8 compilation time.

Execution rotated the three versions through fresh Node processes.
The [closure protocol](README.md) uses three processes per program,
each contributing three measured batches after two warmups. For each
test-basics chunk, nine fresh processes timed the Wasm entry call,
including result construction. Totals sum per-program medians. Separate
instrumented copies counted operations in one batch or chunk and checked
the same answers.

## Guarded fixnum arithmetic and comparisons

Baseline `884d91aa1` already passes two arguments to subtraction directly.
The arithmetic version also passes two arguments to addition directly and
specializes fixnums in the shared helpers for `+`, `-`, `add1` and `sub1`.
The final version adds early fixnum comparisons in `=`, `<`, `>`, `<=` and
`>=`. Percentages compare both changes with the baseline.

| Workload | Pairs removed | Baseline ms | Arithmetic ms | Both ms | Change |
| --- | ---: | ---: | ---: | ---: | ---: |
| tak | 0 | 6.043 | 4.637 | 2.978 | -50.72% |
| cpstak | 0 | 7.875 | 6.107 | 5.120 | -34.98% |
| scheme-c2 | 107,000 | 7.257 | 6.500 | 6.600 | -9.06% |
| scheme-i2 | 100,000 | 47.164 | 46.448 | 46.788 | -0.80% |
| lattice2 | 551,822 | 2,694.350 | 2,700.299 | 2,694.059 | -0.01% |
| mazefun | 222,700 | 50.229 | 35.508 | 23.991 | -52.24% |
| nfa | 0 | 35.288 | 34.734 | 34.362 | -2.62% |
| Closure total | 981,522 | 2,848.206 | 2,834.234 | 2,813.898 | -1.20% |
| test-basics | 51,976 | 155.208 | 155.143 | 154.818 | -0.25% |

| Metric | Baseline | Arithmetic | Both | Change |
| --- | ---: | ---: | ---: | ---: |
| Closure suite · Tracked allocations | 10,880,876 | 9,899,354 | 9,899,354 | -9.02% |
| Closure suite · Program bytes | 178,838 | 178,722 | 178,722 | -0.06% |
| Closure suite · Bytes including shared runtime | 1,269,723 | 1,269,799 | 1,269,891 | +0.01% |
| Closure suite · WebRacket build (ms) | 1,121.561 | 1,118.291 | 1,055.738 | -5.87% |
| Closure suite · V8 compilation (ms) | 4.134 | 4.101 | 4.131 | -0.07% |
| test-basics · Tracked allocations | 438,685 | 386,709 | 386,709 | -11.85% |
| test-basics · Program bytes | 2,024,325 | 2,022,893 | 2,022,888 | -0.07% |
| test-basics · Bytes including shared runtime | 3,115,210 | 3,113,970 | 3,114,057 | -0.04% |
| test-basics · WebRacket build (ms) | 5,300.110 | 5,095.544 | 5,230.053 | -1.32% |
| test-basics · V8 compilation (ms) | 6.925 | 7.010 | 7.060 | +1.95% |

The shared runtime grew from 1,090,885 to 1,091,169 bytes (+284 bytes).
Each binary addition avoided two rest pairs. Closure and array counts
stayed the same. All six test-basics chunks matched the baseline output,
including the existing two failures. This comparison used the same
measurement protocol as the preceding experiment. Small timing differences
are sensitive to process order and background load.

`lattice2` accounted for 94.6% of baseline execution time and ran in
nearly the same time with both changes. The other six workloads together
fell from 153.856 ms to 119.839 ms (−22.11%).

## Symbol comparisons, lexical copies and binary helpers

Baseline `b489fcaa0` includes the guarded fixnum operations above.
`deb731bc3` uses Wasm reference equality when either operand of the
core `equal?` is a quoted symbol. The final compiler (`6eee6ea1f`) also
skips repeated value-count checks on lexical copies, passes two operands
directly to `*`, `/`, `min`, `max`, `gcd` and `lcm`, and drops the final
identity operation in even-length bitwise folds. Percentages compare
the final compiler with the baseline.

| Workload | Pairs removed | Baseline ms | Symbols ms | Final ms | Change |
| --- | ---: | ---: | ---: | ---: | ---: |
| tak | 0 | 3.088 | 3.135 | 3.050 | -1.23% |
| cpstak | 0 | 4.913 | 5.045 | 5.005 | +1.87% |
| scheme-c2 | 0 | 6.644 | 5.602 | 5.731 | -13.75% |
| scheme-i2 | 0 | 47.730 | 13.054 | 12.977 | -72.81% |
| lattice2 | 0 | 2,675.125 | 1,097.223 | 932.412 | -65.15% |
| mazefun | 6,000 | 24.377 | 24.274 | 24.209 | -0.69% |
| nfa | 0 | 34.712 | 34.853 | 34.732 | +0.06% |
| Closure total | 6,000 | 2,796.588 | 1,183.186 | 1,018.115 | -63.59% |
| test-basics | 24,989 | 152.733 | 153.053 | 153.391 | +0.43% |
| Total | 30,989 | 2,949.321 | 1,336.239 | 1,171.507 | -60.28% |

| Metric | Baseline | Symbols | Final | Change |
| --- | ---: | ---: | ---: | ---: |
| Closure suite · Tracked allocations | 9,899,354 | 9,899,354 | 9,893,354 | -0.06% |
| Closure suite · Single-value checks | 248,496,505 | 248,496,505 | 137,212,379 | -44.78% |
| Closure suite · Program bytes | 178,722 | 178,879 | 178,838 | +0.06% |
| Closure suite · Bytes including shared runtime | 1,269,891 | 1,270,048 | 1,270,007 | +0.01% |
| Closure suite · WebRacket build (ms) | 1,265.779 | 1,100.712 | 1,072.814 | -15.24% |
| Closure suite · V8 compilation (ms) | 4.160 | 4.096 | 4.194 | +0.82% |
| test-basics · Tracked allocations | 386,709 | 386,709 | 361,720 | -6.46% |
| test-basics · Single-value checks | 63,899 | 63,899 | 55,650 | -12.91% |
| test-basics · Program bytes | 2,022,894 | 2,024,695 | 2,023,820 | +0.05% |
| test-basics · Bytes including shared runtime | 3,114,063 | 3,115,864 | 3,114,989 | +0.03% |
| test-basics · WebRacket build (ms) | 5,322.373 | 5,187.953 | 5,368.587 | +0.87% |
| test-basics · V8 compilation (ms) | 6.937 | 6.932 | 6.929 | -0.12% |
| Total · Tracked allocations | 10,286,063 | 10,286,063 | 10,255,074 | -0.30% |
| Total · Single-value checks | 248,560,404 | 248,560,404 | 137,268,029 | -44.77% |
| Total · Program bytes | 2,201,616 | 2,203,574 | 2,202,658 | +0.05% |
| Total · Bytes including shared runtime | 3,292,785 | 3,294,743 | 3,293,827 | +0.03% |
| Total · WebRacket build (ms) | 6,588.152 | 6,288.665 | 6,441.401 | -2.23% |
| Total · V8 compilation (ms) | 8.480 | 8.381 | 8.495 | +0.17% |

The two hot dispatch functions in `lattice2` had ten symbol comparisons.
Specializing them removed 205,107,813 generic equality calls per batch,
including 93,830,187 identity misses that previously fell through to
structural equality. Four lexical copies removed 111,277,626 of 240,718,235
single-value checks (46.23%). The comparison callback still needs its
original check. Neither arithmetic nor bitwise specialization changed
this program. Its Wasm grew from 30,894 to 30,912 bytes (+0.06%).

Across all thirteen programs, binary arithmetic removed 30,989 rest
pairs. Multiplication accounted for 30,958 (99.90%). Bitwise helper
calls fell from twelve to six in test-basics. Closure, capture-array
and argument-array counts stayed unchanged.

The measurement protocol follows the preceding experiment. Totals sum
program medians and count the 1,091,169-byte runtime once. Each compiler
built programs in three warm rounds. Builds ran sequentially, so the
timings include differences in machine load. Execution used nine samples
per program with rotating revision order. Every closure answer matched
Racket. All six test-basics chunks matched the baseline byte for byte,
including the existing `inexact-real?` and `printer boolean parameters`
failures.

### What remains in lattice2

The final compiler's Node profile sampled five batches at 200 µs
intervals. Of 19,236 self samples, 9,370 (48.71%) were in `lex-first`,
5,127 (26.65%) in the three list helpers and 1,927 (10.02%) in
`$expect-one-value`. V8 inlining can attribute work to callers.

| List helper | Program calls per batch | Self samples | Share of all samples |
| --- | ---: | ---: | ---: |
| `car` | 118,429,749 | 2,014 | 10.47% |
| `cdr` | 115,602,109 | 1,645 | 8.55% |
| `null?` | 88,344,852 | 1,468 | 7.63% |
| Total | 322,376,710 | 5,127 | 26.65% |

In `lex-first`, each of 39,355,762 comparisons checks the callback
result and then checks a conditional whose branches return a symbol
comparison or literal true. Proving both branches single-valued would
remove the second check, 30.40% of the 129,440,609 remaining checks.
The callback can still return an unexpected number of values.

### List operations in copies of the final Wasm

These experiments changed only the generated program. The control
reassembled byte for byte. The null variant replaced twelve single-use
`null?` tests immediately followed by a branch with a direct comparison
against the empty list. The accessor variant guarded sixteen `car` and
fourteen `cdr` sites with `ref.test` on a local. Success reads the pair
field with a checked cast. Failure calls the original helper to preserve
the contract error. A nonempty value alone does not establish a pair.

Each variant ran in four fresh Node processes in rotating order with
two warmup and three measured batches per process. All 80 answers were
120549. The table compares median execution and V8 program compilation
times with this experiment's control. WebRacket build time is unchanged
by construction.

| Variant | Program bytes | Change | V8 program ms | Change | Run ms | Change |
| --- | ---: | ---: | ---: | ---: | ---: | ---: |
| Control | 30,912 | 0.00% | 0.208 | 0.00% | 928.529 | 0.00% |
| Direct `null?` branch | 30,804 | -0.35% | 0.193 | -7.12% | 832.540 | -10.34% |
| Guarded `car` and `cdr` | 31,482 | +1.84% | 0.193 | -7.16% | 712.709 | -23.24% |
| Both | 31,374 | +1.49% | 0.210 | +0.82% | 620.173 | -33.21% |

The direct `null?` branch is the best first step for size and speed.
Guarded accesses saved more time, at a cost of 19 bytes per site here.
Measure the size effect on larger programs before expanding them
everywhere. The V8 compilation differences are below 0.02 ms.

## Direct list tests, conditional results and guarded pair access

Each column adds one production change to the preceding compiler.
The baseline is `407bbb707`. The branch version (`068c4f25d`) compares
against the empty list when a generated temporary feeds a branch
directly. The results version (`99acc0d89`) checks whether both arms
of a conditional return one ordinary value. The final compiler
(`b7c3c789d`) guards non-tail `car` and `cdr` calls on locals and reads
pair fields directly. Tail positions keep the existing `return_call`.
Percentages compare the final compiler with the baseline.

| Workload | Baseline ms | Branch ms | Results ms | Final ms | Change |
| --- | ---: | ---: | ---: | ---: | ---: |
| tak | 2.946 | 2.948 | 3.005 | 3.018 | +2.42% |
| cpstak | 5.074 | 5.160 | 5.090 | 5.053 | -0.42% |
| scheme-c2 | 5.739 | 5.639 | 5.703 | 5.584 | -2.71% |
| scheme-i2 | 12.939 | 12.940 | 13.190 | 12.384 | -4.29% |
| lattice2 | 947.579 | 844.597 | 771.623 | 547.671 | -42.20% |
| mazefun | 24.704 | 24.497 | 23.882 | 20.952 | -15.19% |
| nfa | 34.721 | 34.932 | 35.029 | 29.352 | -15.46% |
| Closure total | 1,033.703 | 930.712 | 857.521 | 624.013 | -39.63% |
| test-basics | 152.506 | 153.256 | 152.037 | 152.366 | -0.09% |
| Total | 1,186.209 | 1,083.968 | 1,009.559 | 776.379 | -34.55% |

| Metric | Baseline | Branch | Results | Final | Change |
| --- | ---: | ---: | ---: | ---: | ---: |
| Closure suite · Tracked allocations | 9,893,354 | 9,893,354 | 9,893,354 | 9,893,354 | 0.00% |
| Closure suite · Single-value checks | 137,212,379 | 137,212,379 | 78,997,244 | 78,997,244 | -42.43% |
| Closure suite · Program bytes | 178,838 | 178,232 | 178,043 | 179,663 | +0.46% |
| Closure suite · Bytes including shared runtime | 1,270,007 | 1,269,401 | 1,269,212 | 1,270,832 | +0.06% |
| Closure suite · WebRacket build (ms) | 1,203.115 | 1,202.107 | 1,154.859 | 1,229.615 | +2.20% |
| Closure suite · V8 compilation (ms) | 4.155 | 4.157 | 4.135 | 4.129 | -0.63% |
| test-basics · Tracked allocations | 361,720 | 361,720 | 361,720 | 361,720 | 0.00% |
| test-basics · Single-value checks | 55,650 | 55,650 | 44,059 | 44,059 | -20.83% |
| test-basics · Program bytes | 2,023,785 | 2,023,330 | 2,014,812 | 2,015,922 | -0.39% |
| test-basics · Bytes including shared runtime | 3,114,954 | 3,114,499 | 3,105,981 | 3,107,091 | -0.25% |
| test-basics · WebRacket build (ms) | 5,672.693 | 5,582.767 | 5,312.128 | 5,585.799 | -1.53% |
| test-basics · V8 compilation (ms) | 7.110 | 7.075 | 7.162 | 7.124 | +0.19% |
| Total · Tracked allocations | 10,255,074 | 10,255,074 | 10,255,074 | 10,255,074 | 0.00% |
| Total · Single-value checks | 137,268,029 | 137,268,029 | 79,041,303 | 79,041,303 | -42.42% |
| Total · Program bytes | 2,202,623 | 2,201,562 | 2,192,855 | 2,195,585 | -0.32% |
| Total · Bytes including shared runtime | 3,293,792 | 3,292,731 | 3,284,024 | 3,286,754 | -0.21% |
| Total · WebRacket build (ms) | 6,875.808 | 6,784.874 | 6,466.987 | 6,815.414 | -0.88% |
| Total · V8 compilation (ms) | 8.623 | 8.594 | 8.659 | 8.628 | +0.06% |

### Dynamic counts for one lattice2 batch

| Operation | Baseline | Branch | Results | Final | Change |
| --- | ---: | ---: | ---: | ---: | ---: |
| null? calls | 88,344,852 | 0 | 0 | 0 | -100.00% |
| car calls | 118,429,749 | 118,429,749 | 118,429,749 | 0 | -100.00% |
| cdr calls | 115,602,109 | 115,602,109 | 115,602,109 | 0 | -100.00% |
| Single-value checks | 129,440,609 | 129,440,609 | 71,383,324 | 71,383,324 | -44.85% |
| Tracked allocations | 6,918,738 | 6,918,738 | 6,918,738 | 6,918,738 | 0.00% |
| Program bytes | 30,912 | 30,538 | 30,490 | 31,060 | +0.48% |

The twelve direct `null?` branches avoid 88,344,852 calls. Guarding
sixteen `car` and fourteen `cdr` sites avoids another 234,031,858 calls.
The original helpers remain on the failure paths. The combined program
grows by 148 bytes. The closure suite's remaining 4,060,000 `null?`
calls are in `nfa`, where `not` consumes the result before the branch.

The compiler skips 58,057,285 single-value checks per lattice2 batch.
Of these, 39,355,762 came from the predicted conditional in `lex-first`
and 18,701,523 from three other functions. The compiler follows result
positions only. A nested binding checks its own initializer, and a
conditional checks its test as before. Unknown callback results still
require validation.

Across all thirteen programs the number of direct calls to these
three helpers fell from 339,910,423 to 4,853,663 (−98.57%). This count
covers calls from compiled programs and excludes runtime-internal calls.

### Measurement notes

Three warm WebRacket build rounds ran per revision. Execution used nine
samples per program with rotating revision order. Each closure workload
ran in three fresh Node processes with two warmups and three timed
batches each. All batches matched Racket. All six test-basics chunks
matched the baseline output byte for byte, including the existing
`inexact-real?` and `printer boolean parameters` failures.

Totals sum program medians and count the 1,091,169-byte shared runtime
once. The compilation measurements include run-to-run variation. Separate
instrumented modules counted pair, closure, argument-array and capture-array
constructions. Each category stayed unchanged in every program.

### Why keep direct tail calls?

The initial guard also covered tail calls (`f3413fe17`).
On `scheme-i2`, execution time rose from 13.108 to 13.829 ms (+5.50%).
A repeat with twelve fresh processes per version measured 13.057 and
13.678 ms (+4.76%). The guarded compiler lost all twelve paired rounds
against the version immediately before guarded access.

In a separate experiment, eight variants of the same generated program
ran in rotating order with eight fresh Node processes each. Each process
checked five answers and timed the last three. The reassembled control
matched the original bytes. Restoring just the tail `cdr` produced the
lowest median and saved 20 bytes. The table shows the individual changes
to the guarded program.

| Variant | Median ms | Change |
| --- | ---: | ---: |
| All guards | 13.719 | 0.00% |
| All original calls | 13.026 | -5.05% |
| Reverse guard branches | 13.649 | -0.51% |
| Tail call on guard failure | 13.377 | -2.49% |
| Restore first car | 13.888 | +1.24% |
| Restore second car | 13.516 | -1.48% |
| Restore third car | 13.213 | -3.68% |
| Restore tail cdr | 12.590 | -8.22% |

The production compiler preserves both tail accessors. The original
helper still validates its input, and the caller can use a direct tail
call. All 30 accessor sites in `lattice2` remain guarded. The main table
uses a fresh timing run after this adjustment.

The additional twelve-process run below compares the final compiler
with the same three earlier versions. Each cell is the median of
36 timed batches. These observations are separate from the main table.

| Workload | Baseline ms | Branch ms | Results ms | Final ms | Change |
| --- | ---: | ---: | ---: | ---: | ---: |
| tak | 3.006 | 3.011 | 3.021 | 3.000 | -0.19% |
| scheme-c2 | 5.542 | 5.526 | 5.497 | 5.506 | -0.64% |
| scheme-i2 | 12.647 | 12.647 | 12.764 | 12.142 | -3.99% |

## Negated conditions in A-normalization

The default compiler now recognizes a unary call to the core `not`
primitive in an `if` test and swaps the arms before introducing a
temporary. This exposes `null?` to the direct empty-list branch even
when early simplification is disabled. The original operand still
runs once and must deliver one value. A shadowing procedure, a foreign
binding or a use of the boolean as data keeps its original call.

The baseline is `90d43571a` and the optimized compiler is `ba279a128`.
Counts show direct calls removed in one batch. The closure suite makes no remaining
direct calls to either helper. The six test-basics chunks retain
two `null?` and 9,332 `not` calls.

| Workload | null? removed | not removed | Baseline ms | Final ms | Change |
| --- | ---: | ---: | ---: | ---: | ---: |
| tak | 0 | 508,872 | 2.983 | 2.549 | -14.56% |
| cpstak | 0 | 508,872 | 5.029 | 4.680 | -6.94% |
| scheme-c2 | 0 | 0 | 5.681 | 5.769 | +1.54% |
| scheme-i2 | 0 | 0 | 12.539 | 12.595 | +0.44% |
| lattice2 | 0 | 0 | 541.093 | 538.148 | -0.54% |
| mazefun | 0 | 50 | 21.244 | 22.243 | +4.70% |
| nfa | 4,060,000 | 4,060,000 | 29.926 | 22.230 | -25.72% |
| Closure total | 4,060,000 | 5,077,794 | 618.496 | 608.212 | -1.66% |
| test-basics | 0 | 125 | 153.005 | 153.468 | +0.30% |
| Total | 4,060,000 | 5,077,919 | 771.501 | 761.681 | -1.27% |

| Metric | Baseline | Final | Change |
| --- | ---: | ---: | ---: |
| Closure suite · Tracked allocations | 9,893,354 | 9,893,354 | 0.00% |
| Closure suite · Program bytes | 179,663 | 178,792 | -0.48% |
| Closure suite · Bytes including shared runtime | 1,270,832 | 1,269,961 | -0.07% |
| Closure suite · WebRacket build (ms) | 1,352.502 | 1,103.396 | -18.42% |
| Closure suite · V8 compilation (ms) | 4.182 | 4.153 | -0.71% |
| test-basics · Tracked allocations | 361,720 | 361,720 | 0.00% |
| test-basics · Program bytes | 2,015,934 | 2,014,272 | -0.08% |
| test-basics · Bytes including shared runtime | 3,107,103 | 3,105,441 | -0.05% |
| test-basics · WebRacket build (ms) | 5,703.477 | 5,351.676 | -6.17% |
| test-basics · V8 compilation (ms) | 7.062 | 7.143 | +1.15% |
| Total · Tracked allocations | 10,255,074 | 10,255,074 | 0.00% |
| Total · Program bytes | 2,195,597 | 2,193,064 | -0.12% |
| Total · Bytes including shared runtime | 3,286,766 | 3,284,233 | -0.08% |
| Total · WebRacket build (ms) | 7,055.979 | 6,455.072 | -8.52% |
| Total · V8 compilation (ms) | 8.588 | 8.674 | +1.00% |

The twelve negated tests in the generated `nfa` module no longer need
either helper. Program size fell from 20,343 to 19,623 bytes (−3.54%).
The 4,060,001 single-value checks in that workload stayed in place.
Every program retained its original allocation counts for closures,
pairs, argument arrays and capture arrays.

Times are sums of per-program medians using the same measurement
protocol as the preceding experiment. The shared runtime contributes
1,091,169 bytes once per total. WebRacket build times cover three warm
rounds per revision run sequentially and are sensitive to machine load.
The execution comparison rotated revision order and used nine measured
samples per program. All closure answers matched Racket. The test-basics
outputs matched the baseline byte for byte, including the two existing
failures for `inexact-real?` and `printer boolean parameters`.

### Repeat measurements

For the four affected closure workloads, twelve additional fresh Node
processes per revision ran in alternating order. Each process checked
five answers and timed the final three. Each time below is the median
of 36 samples. The last column counts paired rounds in which the new
compiler produced the faster program.

| Workload | Baseline ms | Final ms | Change | Faster rounds |
| --- | ---: | ---: | ---: | ---: |
| nfa | 29.220 | 22.169 | -24.13% | 12/12 |
| tak | 3.010 | 2.473 | -17.85% | 12/12 |
| cpstak | 5.012 | 4.731 | -5.62% | 10/12 |
| mazefun | 20.507 | 20.904 | +1.94% | 6/12 |

The improvement in `nfa` held in all twelve rounds. The median for
`mazefun` increased in both runs, but each version won six rounds in
the repeat. Only 50 calls changed in that workload.
