# Twelve Scheme benchmarks on WebRacket and Hoot

Measured on 2026-12-13 with native arm64 Racket 9.3.0.2, Guile 3.0.11,
Hoot 0.10.0, Node 26.3.1 and wasm-tools 1.243.0 on macOS 26.5.
WebRacket was based on `03545e20c` with the core `do` export used by FFT.

WebRacket ran ten workloads faster. Hoot ran `cpstak` and `fft` faster.
The sum of medians gives a 5.04× speedup for WebRacket. With equal
weight per workload the geometric mean speedup is 2.26×. Without
`lattice2` WebRacket took 60.96% less time and allocated 23.59% more
closures. The totals depend on the batch sizes.

Both compilers used the same [kernels, inputs and batch sizes](README.md).
The Hoot wrapper uses subtraction for two driver decrements, a clock
import and host-side answer formatting. Three fresh Node processes per
workload and compiler ran five batches each. All 360 answers matched
native Racket. The first two batches per process warm up the code.
Each time is the median of nine remaining batches. Program order rotated
and compiler order alternated. Timings exclude loading and output.
Totals sum unrounded medians. Differences use Hoot as the denominator.
A dash indicates a zero baseline.

## Execution

| Workload | WebRacket ms | Hoot ms | Difference |
|---|---:|---:|---:|
| tak | 2.441 | 12.245 | -80.07% |
| cpstak | 4.739 | 2.018 | +134.81% |
| scheme-c2 | 5.644 | 26.924 | -79.04% |
| scheme-i2 | 12.614 | 28.261 | -55.37% |
| lattice2 | 546.091 | 3,017.525 | -81.90% |
| mazefun | 21.905 | 72.103 | -69.62% |
| nfa | 22.239 | 70.186 | -68.31% |
| deriv | 2.655 | 9.424 | -71.83% |
| dderiv | 2.865 | 16.999 | -83.15% |
| nqueens | 5.125 | 10.783 | -52.47% |
| earley | 12.971 | 19.720 | -34.22% |
| fft | 12.648 | 2.485 | +408.89% |
| Original seven | 615.672 | 3,229.261 | -80.93% |
| New five | 36.264 | 59.412 | -38.96% |
| All twelve | 651.936 | 3,288.674 | -80.18% |
| Without lattice2 | 105.846 | 271.148 | -60.96% |

| Workloads | Ratio of totals | Geometric mean speedup |
|---|---:|---:|
| Original seven | 5.25× | 2.79× |
| New five | 1.64× | 1.68× |
| All twelve | 5.04× | 2.26× |
| Without lattice2 | 2.56× | 2.08× |

## Closure constructors per batch

| Workload | WebRacket closures | Hoot closures | Difference |
|---|---:|---:|---:|
| tak | 0 | 0 | equal |
| cpstak | 381,664 | 381,648 | +0.00% |
| scheme-c2 | 116,501 | 116,500 | +0.00% |
| scheme-i2 | 1 | 0 | — |
| lattice2 | 155,372 | 2,295,314 | -93.23% |
| mazefun | 6,151 | 38,850 | -84.17% |
| nfa | 30,001 | 0 | — |
| deriv | 1 | 0 | — |
| dderiv | 1 | 0 | — |
| nqueens | 21 | 0 | — |
| earley | 108,741 | 1 | +10,874,000.00% |
| fft | 20,601 | 0 | — |
| Original seven | 689,690 | 2,832,312 | -75.65% |
| New five | 129,365 | 1 | +12,936,400.00% |
| All twelve | 819,055 | 2,832,313 | -71.08% |
| Without lattice2 | 663,683 | 536,999 | +23.59% |

Separate instrumented copies counted executed Wasm constructors. All
five profile batches on each side gave stable counts and correct answers.
The Hoot probes check the procedure and pair layouts from Hoot 0.10.0.
These figures cover selected heap objects and exclude startup. They
cannot establish total allocation volume or live memory.

The new workloads expose two targets. In Earley, 108,642 of 108,741
WebRacket closures use a separate capture array. In FFT, 10,230
closures store ten captures each and 10,240 store two each. Hoot
constructs one closure in Earley and zero in FFT. The counters alone
cannot tell us how much of the FFT time goes to closures.

## Pair constructors per batch

| Workload | WebRacket pairs | Hoot pairs | Difference |
|---|---:|---:|---:|
| tak | 0 | 0 | equal |
| cpstak | 0 | 0 | equal |
| scheme-c2 | 207,500 | 207,500 | +0.00% |
| scheme-i2 | 406,000 | 406,000 | +0.00% |
| lattice2 | 4,307,211 | 3,875,828 | +11.13% |
| mazefun | 1,074,600 | 925,200 | +16.15% |
| nfa | 0 | 0 | equal |
| deriv | 650,000 | 490,000 | +32.65% |
| dderiv | 680,000 | 520,000 | +30.77% |
| nqueens | 199,360 | 199,360 | +0.00% |
| earley | 280,803 | 280,782 | +0.01% |
| fft | 0 | 0 | equal |
| Original seven | 5,995,311 | 5,414,528 | +10.73% |
| New five | 1,810,163 | 1,490,142 | +21.48% |
| All twelve | 7,805,474 | 6,904,670 | +13.05% |
| Without lattice2 | 3,498,263 | 3,028,842 | +15.50% |

## WebRacket arrays per batch

Hoot has different calling and capture conventions. These two counters are specific to WebRacket.

| Workload | `$Args` | `$Free` |
|---|---:|---:|
| tak | 0 | 0 |
| cpstak | 0 | 381,648 |
| scheme-c2 | 352,000 | 0 |
| scheme-i2 | 0 | 0 |
| lattice2 | 2,300,798 | 155,357 |
| mazefun | 18,550 | 0 |
| nfa | 0 | 0 |
| deriv | 80,000 | 0 |
| dderiv | 120,000 | 0 |
| nqueens | 20 | 0 |
| earley | 66,450 | 108,642 |
| fft | 0 | 10,350 |
| Original seven | 2,671,348 | 537,005 |
| New five | 266,470 | 118,992 |
| All twelve | 2,937,818 | 655,997 |
| Without lattice2 | 637,020 | 500,640 |

## Warm source compilation

| Workload | WebRacket ms | Hoot ms | Difference |
|---|---:|---:|---:|
| tak | 131.996 | 1,418.165 | -90.69% |
| cpstak | 129.486 | 1,423.479 | -90.90% |
| scheme-c2 | 163.628 | 1,468.446 | -88.86% |
| scheme-i2 | 158.311 | 1,457.078 | -89.14% |
| lattice2 | 162.742 | 1,565.149 | -89.60% |
| mazefun | 174.081 | 1,668.216 | -89.56% |
| nfa | 140.086 | 1,464.262 | -90.43% |
| deriv | 138.666 | 1,437.346 | -90.35% |
| dderiv | 139.145 | 1,467.735 | -90.52% |
| nqueens | 140.578 | 1,437.307 | -90.22% |
| earley | 318.261 | 1,965.125 | -83.80% |
| fft | 174.454 | 1,583.168 | -88.98% |
| Original seven | 1,060.330 | 10,464.795 | -89.87% |
| New five | 911.104 | 7,890.681 | -88.45% |
| All twelve | 1,971.434 | 18,355.476 | -89.26% |
| Without lattice2 | 1,808.692 | 16,790.327 | -89.23% |

Both compilers were loaded and warmed up once. Each row uses the median
of three builds with rotating order. WebRacket reuses the split runtime
and emits the program and companion files. Hoot compiles runtime code
into the main module with its default compile-file options. The timings
exclude toolchain installation and initial runtime generation.

## Initial V8 Wasm compilation

| Workload | WebRacket ms | Hoot ms | Difference |
|---|---:|---:|---:|
| tak | 2.934 | 1.117 | +162.81% |
| cpstak | 2.842 | 1.159 | +145.24% |
| scheme-c2 | 2.878 | 1.209 | +138.07% |
| scheme-i2 | 2.906 | 1.267 | +129.36% |
| lattice2 | 2.752 | 1.305 | +110.91% |
| mazefun | 2.919 | 1.197 | +143.95% |
| nfa | 2.865 | 1.139 | +151.51% |
| deriv | 2.740 | 1.270 | +115.67% |
| dderiv | 3.106 | 1.256 | +147.21% |
| nqueens | 2.902 | 1.234 | +135.11% |
| earley | 2.757 | 1.397 | +97.39% |
| fft | 2.875 | 1.175 | +144.64% |
| Original seven | 20.096 | 8.392 | +139.48% |
| New five | 14.380 | 6.333 | +127.06% |
| All twelve | 34.476 | 14.725 | +134.14% |
| Without lattice2 | 31.724 | 13.420 | +136.39% |

Each program pays for support modules in a fresh process. Times sum
the median main and median support WebAssembly.compile durations,
excluding instantiation and later optimizing compilation.

## Independent deployments

| Workload | WebRacket bytes | Hoot bytes | Difference |
|---|---:|---:|---:|
| tak | 1,107,053 | 270,209 | +309.70% |
| cpstak | 1,108,587 | 269,731 | +311.00% |
| scheme-c2 | 1,123,931 | 281,387 | +299.43% |
| scheme-i2 | 1,120,422 | 276,051 | +305.88% |
| lattice2 | 1,122,229 | 287,216 | +290.73% |
| mazefun | 1,123,961 | 316,888 | +254.69% |
| nfa | 1,110,792 | 274,838 | +304.16% |
| deriv | 1,111,867 | 273,975 | +305.83% |
| dderiv | 1,113,565 | 279,578 | +298.30% |
| nqueens | 1,109,633 | 270,727 | +309.87% |
| earley | 1,147,601 | 378,465 | +203.23% |
| fft | 1,117,252 | 283,059 | +294.71% |
| Original seven | 7,816,975 | 1,976,320 | +295.53% |
| New five | 5,599,918 | 1,485,804 | +276.89% |
| All twelve | 13,416,893 | 3,462,124 | +287.53% |
| Without lattice2 | 12,294,664 | 3,174,908 | +287.24% |

Sizes are uncompressed Wasm and exclude JavaScript and source maps.
Each independent deployment includes 1,091,169 bytes of shared runtime
for WebRacket or 6,526 bytes of shared helpers for Hoot. When all twelve
programs share those files, WebRacket requires **1,414,034 bytes** and
Hoot requires **3,390,338 bytes** (−58.29%).
