# WebRacket, Hoot and native Racket on 36 closure benchmarks

2026-12-13 · Racket CS 9.3.0.2 · Hoot 0.10.0 · Guile 3.0.11 · Node v26.3.1 · macOS-26.5-arm64-arm-64bit-Mach-O

WebRacket `bdfd7d132` ran the [36 workloads](README.md) in 473.414 ms,
compared with 261.068 ms for precompiled Racket CS and 3,732.145 ms for Hoot.
Racket had the lowest median on 34 workloads. WebRacket led on `fft` and
`mbrot`, taking 20.93% and 90.68% less time than Racket respectively.
WebRacket beat Hoot on 35 workloads. Hoot had a small lead on `mperm` in
this run.

| Execution comparison | Racket ms | WebRacket ms | Hoot ms | WebRacket time / Racket time | Hoot time / WebRacket time |
|---|---:|---:|---:|---:|---:|
| Entire suite | 261.068 | 473.414 | 3,732.145 | 1.81× | 7.88× |
| Excluding `lattice2` | 82.577 | 180.790 | 768.377 | 2.19× | 4.25× |
| Geometric mean of individual ratios | — | — | — | 2.37× | 2.85× |

The first two rows sum batch times. The geometric mean gives equal
weight to each workload, including `lattice2`. These ratios describe
this suite and its particular inputs.

WebRacket used 87.15% less source compilation time than Hoot, 80.59% fewer
Wasm bytes with shared modules counted once, and 15.90% fewer Wasm GC
objects. Compiling Wasm in V8 for each standalone program, including
dependencies each time, took 95.626 ms for WebRacket and 38.480 ms for Hoot
(+148.51%). This separate cost matters when loading a single program.

The [CSV](three-way.csv) includes per-program V8 timings and unrounded
measurements. See the [reproduction instructions](README.md#comparing-webracket-hoot-and-native-racket)
to generate a sortable report.

## Execution time per batch

Times are milliseconds. Percentage changes compare elapsed times with native Racket. A negative change means faster execution. The total sums the per-workload medians.

| Benchmark | Iterations | WebRacket | Hoot | Racket | WebRacket vs Racket | Hoot vs Racket |
|---|---:|---:|---:|---:|---:|---:|
| tak | 8 | 2.048 | 11.889 | 0.471 | +334.92% | +2,424.15% |
| cpstak | 8 | 1.852 | 1.941 | 0.949 | +95.17% | +104.48% |
| scheme-c2 | 500 | 4.961 | 26.138 | 1.079 | +359.77% | +2,322.45% |
| scheme-i2 | 500 | 9.572 | 26.958 | 2.328 | +311.15% | +1,058.00% |
| lattice2 | 1 | 292.624 | 2,963.768 | 178.491 | +63.94% | +1,560.46% |
| mazefun | 50 | 18.917 | 69.455 | 5.903 | +220.46% | +1,076.60% |
| nfa | 10000 | 16.394 | 68.727 | 5.196 | +215.50% | +1,222.68% |
| deriv | 10000 | 1.766 | 9.096 | 0.590 | +199.39% | +1,441.61% |
| dderiv | 10000 | 2.106 | 14.329 | 0.657 | +220.48% | +2,080.97% |
| nqueens | 20 | 4.898 | 9.992 | 1.114 | +339.72% | +796.93% |
| earley | 1 | 3.255 | 18.738 | 1.449 | +124.62% | +1,193.16% |
| fft | 10 | 1.927 | 2.368 | 2.437 | -20.93% | -2.85% |
| graphs | 1 | 1.687 | 3.022 | 0.404 | +317.56% | +647.96% |
| paraffins | 10 | 6.122 | 15.213 | 1.842 | +232.36% | +725.89% |
| quicksort | 5 | 1.485 | 1.990 | 1.155 | +28.58% | +72.27% |
| mbrot | 1 | 0.442 | 0.746 | 4.737 | -90.68% | -84.26% |
| string-grow | 10 | 4.482 | 8.744 | 1.921 | +133.33% | +355.17% |
| counters | 20 | 2.094 | 16.844 | 0.767 | +173.06% | +2,096.05% |
| takl | 8 | 7.420 | 19.618 | 3.432 | +116.19% | +471.62% |
| triangle | 1 | 37.854 | 234.924 | 27.904 | +35.66% | +741.90% |
| lazy-sieve | 20 | 1.497 | 4.281 | 0.636 | +135.40% | +573.08% |
| kd-tree | 50 | 3.129 | 4.679 | 0.890 | +251.61% | +425.74% |
| pnpoly | 1000 | 2.007 | 2.865 | 1.764 | +13.76% | +62.39% |
| matmul | 5 | 1.097 | 2.915 | 0.881 | +24.56% | +230.88% |
| cps-fib | 4 | 0.921 | 1.025 | 0.502 | +83.49% | +104.24% |
| mperm | 1 | 7.395 | 7.213 | 1.956 | +278.09% | +268.76% |
| mergesort | 20 | 1.285 | 6.356 | 0.386 | +232.88% | +1,546.58% |
| simpson | 10 | 2.398 | 11.339 | 1.270 | +88.80% | +792.87% |
| range-query | 2 | 6.049 | 98.683 | 1.462 | +313.71% | +6,649.89% |
| stencil | 20 | 6.812 | 35.417 | 1.925 | +253.89% | +1,739.85% |
| puzzle | 5 | 3.954 | 5.052 | 1.337 | +195.74% | +277.89% |
| fannkuch | 1 | 6.688 | 8.554 | 2.504 | +167.08% | +241.61% |
| sparse-mv | 32 | 2.076 | 3.064 | 1.004 | +106.75% | +205.13% |
| combinators | 3 | 3.153 | 7.580 | 0.632 | +398.85% | +1,099.38% |
| scheduler | 1 | 2.045 | 6.574 | 0.721 | +183.58% | +811.75% |
| egcd | 2 | 1.003 | 2.051 | 0.372 | +169.50% | +451.34% |
| Total |  | 473.414 | 3,732.145 | 261.068 | +81.34% | +1,329.57% |

## Totals

| Metric | WebRacket | Hoot | Racket |
|---|---:|---:|---:|
| Execution, ms | 473.414 | 3,732.145 | 261.068 |
| Compilation, ms | 6,939.245 | 53,993.503 | 339.219 |
| Main program, bytes | 825,225 | 9,871,127 | 422,273 |
| Wasm with shared modules counted once, bytes | 1,917,616 | 9,877,653 | — |
| Wasm GC objects | 13,036,373 | 15,501,468 | — |
| Estimated native allocation, bytes | — | — | 364,419,920 |

## Compilation and output size

| Benchmark | WebRacket ms | Hoot ms | Racket ms | WebRacket Wasm B | Hoot Wasm B | Racket .zo B |
|---|---:|---:|---:|---:|---:|---:|
| tak | 159.481 | 1,454.414 | 5.985 | 15,436 | 263,687 | 9,302 |
| cpstak | 165.290 | 1,461.460 | 6.585 | 16,468 | 263,210 | 9,347 |
| scheme-c2 | 268.995 | 1,472.082 | 9.371 | 31,999 | 274,865 | 11,271 |
| scheme-i2 | 205.265 | 1,473.270 | 7.888 | 28,369 | 269,529 | 10,675 |
| lattice2 | 224.975 | 1,508.055 | 11.348 | 29,596 | 280,694 | 13,709 |
| mazefun | 219.992 | 1,675.231 | 12.943 | 32,239 | 310,358 | 14,879 |
| nfa | 179.501 | 1,469.657 | 7.766 | 19,187 | 268,325 | 9,424 |
| deriv | 184.699 | 1,451.749 | 8.361 | 19,761 | 267,449 | 10,617 |
| dderiv | 184.741 | 1,475.761 | 8.391 | 21,763 | 273,048 | 11,373 |
| nqueens | 155.975 | 1,487.353 | 7.109 | 17,974 | 264,205 | 9,694 |
| earley | 428.262 | 1,954.901 | 33.428 | 48,061 | 371,937 | 28,421 |
| fft | 196.036 | 1,553.432 | 14.102 | 24,842 | 276,528 | 14,915 |
| graphs | 280.166 | 1,549.316 | 18.981 | 78,226 | 284,246 | 19,214 |
| paraffins | 208.299 | 1,538.271 | 11.515 | 28,392 | 279,749 | 13,423 |
| quicksort | 177.174 | 1,446.603 | 8.877 | 19,422 | 267,229 | 10,762 |
| mbrot | 160.911 | 1,457.119 | 7.485 | 17,986 | 265,286 | 10,355 |
| string-grow | 151.032 | 1,440.787 | 6.474 | 16,236 | 267,612 | 9,316 |
| counters | 159.217 | 1,435.614 | 7.496 | 18,103 | 265,429 | 9,868 |
| takl | 160.328 | 1,414.168 | 6.765 | 16,237 | 264,875 | 9,475 |
| triangle | 178.374 | 1,441.000 | 8.422 | 19,543 | 266,342 | 10,548 |
| lazy-sieve | 177.858 | 1,453.108 | 7.429 | 17,389 | 266,805 | 9,930 |
| kd-tree | 199.118 | 1,439.974 | 7.339 | 18,336 | 267,910 | 10,568 |
| pnpoly | 160.561 | 1,487.063 | 8.032 | 20,365 | 268,417 | 10,610 |
| matmul | 175.026 | 1,492.691 | 8.199 | 20,505 | 271,496 | 11,533 |
| cps-fib | 152.690 | 1,424.269 | 6.357 | 16,192 | 262,759 | 9,260 |
| mperm | 171.893 | 1,438.249 | 7.042 | 19,497 | 266,284 | 10,121 |
| mergesort | 165.652 | 1,446.417 | 7.769 | 19,213 | 266,570 | 10,689 |
| simpson | 223.221 | 1,480.854 | 8.153 | 19,242 | 271,260 | 11,224 |
| range-query | 183.428 | 1,641.327 | 7.972 | 19,013 | 278,861 | 10,548 |
| stencil | 234.369 | 1,523.190 | 8.494 | 19,793 | 274,367 | 12,194 |
| puzzle | 189.378 | 1,526.195 | 11.099 | 22,304 | 281,261 | 13,462 |
| fannkuch | 171.284 | 1,527.078 | 8.863 | 18,815 | 272,685 | 11,778 |
| sparse-mv | 184.452 | 1,557.047 | 9.842 | 19,575 | 276,828 | 12,545 |
| combinators | 185.881 | 1,457.929 | 8.736 | 20,382 | 267,483 | 11,188 |
| scheduler | 162.788 | 1,464.591 | 7.882 | 18,264 | 266,931 | 9,956 |
| egcd | 152.933 | 1,473.278 | 6.719 | 16,500 | 266,607 | 10,079 |
| Total | 6,939.245 | 53,993.503 | 339.219 | 825,225 | 9,871,127 | 422,273 |

## Allocations per batch

| Benchmark | WebRacket objects | Hoot objects | Racket estimated bytes |
|---|---:|---:|---:|
| tak | 0 | 0 | 1,184 |
| cpstak | 381,656 | 381,648 | 16,293,120 |
| scheme-c2 | 324,000 | 324,000 | 6,963,616 |
| scheme-i2 | 612,000 | 612,000 | 9,881,840 |
| lattice2 | 4,186,637 | 6,171,142 | 148,174,080 |
| mazefun | 1,038,150 | 964,050 | 14,418,432 |
| nfa | 30,000 | 0 | 36,416 |
| deriv | 490,000 | 490,000 | 7,842,784 |
| dderiv | 520,000 | 520,000 | 8,323,664 |
| nqueens | 199,380 | 199,360 | 3,199,104 |
| earley | 281,103 | 281,085 | 4,583,152 |
| fft | 230,670 | 573,920 | 9,352,144 |
| graphs | 138,910 | 68,260 | 3,143,392 |
| paraffins | 774,970 | 774,280 | 16,083,600 |
| quicksort | 15 | 10 | 169,568 |
| mbrot | 0 | 0 | 21,750,480 |
| string-grow | 1,760 | 5,970 | 31,486,288 |
| counters | 327,720 | 327,720 | 5,902,096 |
| takl | 0 | 0 | 42,000 |
| triangle | 22 | 22 | 184,112 |
| lazy-sieve | 233,840 | 233,840 | 5,442,560 |
| kd-tree | 76,700 | 51,150 | 1,639,376 |
| pnpoly | 0 | 180,000 | 2,882,496 |
| matmul | 81,650 | 353,315 | 5,775,968 |
| cps-fib | 229,252 | 229,248 | 7,341,104 |
| mperm | 149,918 | 149,917 | 2,406,432 |
| mergesort | 90,940 | 90,900 | 1,455,968 |
| simpson | 747,220 | 579,220 | 9,257,424 |
| range-query | 17,156 | 40,964 | 463,728 |
| stencil | 901,240 | 1,003,640 | 5,457,040 |
| puzzle | 45 | 1,285 | 31,952 |
| fannkuch | 9 | 40,328 | 10,176 |
| sparse-mv | 376,896 | 311,424 | 5,246,928 |
| combinators | 266,703 | 477,168 | 7,076,240 |
| scheduler | 327,811 | 65,602 | 2,101,408 |
| egcd | 0 | 0 | 48 |
| Total | 13,036,373 | 15,501,468 | 364,419,920 |

## Method

Each engine ran the same Scheme kernels and iteration counts in three fresh processes. Process order rotated across rounds. All five batch results per process were checked against native Racket. Times use the median of batches 3–5 pooled across processes. Setup, startup, Wasm compilation by V8 and output formatting are outside the execution interval.

Compilation uses three warm builds. WebRacket shares a cached split runtime, Hoot compiles whole programs, and native Racket compiles `racket/base` modules to `.zo` files. Every native process loads its precompiled module with `racket -t <name>.zo` before the first timer call. Sizes exclude installed engines and JS loaders. Native .zo files depend on the installed Racket runtime.

Separate probes count Wasm GC array and struct constructions, including support modules and excluding the WebRacket opening clock box. Racket uses the median of the final three deltas from (current-memory-use 'cumulative). The byte estimates include measurement overhead. They cannot be compared directly to object counts.
