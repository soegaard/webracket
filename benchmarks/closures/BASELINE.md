# Closure benchmark baseline

Measured on 2026-12-12 with an Apple M4 Pro, macOS 26.5, Racket 9.3.0.2,
Node 26.3.1 and wasm-tools 1.243.0. See the [protocol](README.md) and
[raw samples and counters](baseline.json).

The compiler was `52737d996` plus the existing working-tree version of
`pkgs/webracket-lib/compiler/runtime-wasm/entry-support.rkt` (Git blob
`0be513ef7498919225446c64760002e46d33e65c`). The clean commit fails to
compile even `tak` because `compiler.rkt` passes two arguments to the
one-argument `entry-local-initializer-forms`. The working version accepts
the second argument, which tracks synthetic prefills.

## Build and execution

Times are medians in milliseconds. Execution variation is the median
absolute deviation of nine batch times. The final row sums the individual
medians. Compare changes within each row because batch sizes differ.

| Program | Build ms | Engine ms | Run ms | Run MAD ms | Wasm bytes |
| --- | ---: | ---: | ---: | ---: | ---: |
| tak | 172.80 | 0.168 | 8.84 | 0.08 | 15,971 |
| cpstak | 176.53 | 0.187 | 11.46 | 0.14 | 17,475 |
| scheme-c2 | 204.87 | 0.289 | 8.15 | 0.33 | 32,850 |
| scheme-i2 | 194.10 | 0.241 | 54.75 | 0.51 | 29,361 |
| lattice2 | 186.14 | 0.200 | 3,679.44 | 30.30 | 29,406 |
| mazefun | 212.24 | 0.216 | 68.54 | 0.85 | 31,990 |
| nfa | 166.63 | 0.173 | 60.57 | 0.26 | 20,479 |
| **Total** | **1,313.31** | **1.475** | **3,891.75** | — | **177,532** |

The shared runtime adds 1,090,746 bytes and 2.618 ms of engine compilation
once, for 1,268,278 bytes combined. `lattice2` accounts for 94.54% of
the summed execution time. Use per-program timings to check for regressions
elsewhere. Racket agreed with all five batches in each of three ordinary
processes and one instrumented process per program.

## Allocations per batch

| Program | Closures | `$Free` | `$Free` slots | `$Args` | `$Args` slots |
| --- | ---: | ---: | ---: | ---: | ---: |
| tak | 0 | 0 | 0 | 508,872 | 1,526,616 |
| cpstak | 381,664 | 381,648 | 1,908,240 | 508,880 | 2,035,512 |
| scheme-c2 | 116,501 | 0 | 0 | 352,000 | 352,000 |
| scheme-i2 | 1 | 0 | 0 | 103,000 | 309,000 |
| lattice2 | 22,541,652 | 155,357 | 1,242,856 | 102,063,827 | 221,899,610 |
| mazefun | 75,651 | 0 | 0 | 870,000 | 2,612,950 |
| nfa | 30,001 | 0 | 0 | 0 | 0 |
| **Total** | **23,145,470** | **537,005** | **3,151,096** | **104,406,579** | **228,735,688** |

Of the argument arrays, 104,083,889 came from program modules and 322,690
from the shared runtime. The closure counts include the batch loop. For
example, `scheme-i2` uses vectors for interpreted closures and allocates
one host closure for the loop.

| Captures | Closures | Share |
| ---: | ---: | ---: |
| 0 | 20,118 | 0.09% |
| 1 | 1,750,003 | 7.56% |
| 2 | 20,649,487 | 89.22% |
| 3 | 188,857 | 0.82% |
| 4 | 127,216 | 0.55% |
| 5 | 127,216 | 0.55% |
| 6 | 127,216 | 0.55% |
| 8 | 155,357 | 0.67% |
| **Total** | **23,145,470** | **100%** |

The current zero-to-three layouts cover 22,608,465 closures (97.68%).
All four-, five- and six-capture cases are in `cpstak`, one of each for
every non-base recursion step. A fourth inline field would cover 127,216
more closures, or 0.55% overall and one third of the `cpstak` environment
arrays. Check whether reducing captured variables can help before widening
the layout.

## Generated calls per batch

| Arity | Direct | Indirect | Tail calls across both |
| ---: | ---: | ---: | ---: |
| 0 | 1 | 0 | 0 |
| 1 | 8,172,086 | 11,376,142 | 6,193,247 |
| 2 | 43,083,395 | 81,300,492 | 61,763,478 |
| 3 | 19,679,860 | 0 | 18,380,282 |
| 4 | 761,479 | 0 | 573,122 |
| 6 | 275,942 | 0 | 275,940 |
| **Total** | **71,972,763** | **92,676,634** | **87,186,069** |

Of 164,649,397 calls, 56.29% are indirect and 52.95% are tail calls.
Each invocation of `cpstak` makes 47,707 indirect unary tail calls, as
predicted by the source. Its 508,872 four-argument direct calls each
allocate an argument array. Likewise the 508,872 direct three-argument
calls in `tak` account for all of its argument arrays.

## First experiment to try

Measure an indirect binary entry for exact two-argument closures. The
following counts are potential savings if every matching call can use the
new entry. Measure actual time, code size and compiler cost before deciding.

| Workload | Indirect binary calls | Exact binary closures | Share of all `$Args` |
| --- | ---: | ---: | ---: |
| lattice2 | 81,225,342 | 81,225,342 | 79.58% |
| mazefun | 75,150 | 68,550 | 7.88% |
| Other five | 0 | 0 | 0.00% |
| **Total** | **81,300,492** | **81,293,892** | **77.86%** |

The workload mix matters. `lattice2` generates 97.76% of argument arrays.
Excluding it leaves 68,550 candidates among 2,342,752 arrays (2.93%).
Preserve tail calls in the experiment. In `lattice2` alone, 21,284,146
binary calls (26.20%) are in tail position. Use `mazefun` to check the
6,600 fallback calls as well.
