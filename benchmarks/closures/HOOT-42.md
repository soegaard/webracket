# WebRacket and Hoot on 42 closure benchmarks

WebRacket had a lower median execution time on 41 of 42 workloads. The ratio
of total times was 7.50× in WebRacket’s favor. The geometric mean of the
individual speedups was 2.86×. Excluding `lattice2`, the ratio of totals was 4.05×.

The [CSV](hoot-42.csv) includes per-workload percentages and precompiled Racket results.
Changes are relative to Hoot. Negative values mean less time, fewer bytes
or fewer objects. A dash indicates a zero denominator.

## All 42 workloads

| Metric | WebRacket | Hoot | Change |
|---|---:|---:|---:|
| Batch execution (ms) | 505.022 | 3,789.788 | -86.67% |
| Source compilation to Wasm (ms) | 7,142.343 | 63,305.422 | -88.72% |
| V8 compilation including dependencies (ms) | 108.979 | 44.635 | +144.16% |
| Main Wasm (bytes) | 1,173,737 | 11,761,929 | -90.02% |
| Wasm with dependencies shared (bytes) | 2,239,742 | 11,768,455 | -80.97% |
| Wasm with independent deployments (bytes) | 45,945,947 | 12,036,021 | +281.74% |
| Wasm GC allocations | 16,105,120 | 19,583,655 | -17.76% |

Hoot's only lower execution median was on `mperm` (7.143 vs 7.414 ms).
The lead changed hands in the third round. WebRacket compiled source faster
and emitted smaller main modules for all 42 programs. Hoot had lower V8
compilation times and smaller standalone deployments for all 42.

WebRacket allocated fewer objects on 11 workloads, the same number on 12
and more on 19. Of the 3,478,535 objects saved overall, 1,984,505 came
from `lattice2`. Excluding it, WebRacket allocated 11.14% fewer objects.

## Six additions

| Metric | WebRacket | Hoot | Change |
|---|---:|---:|---:|
| Batch execution (ms) | 34.387 | 100.928 | -65.93% |
| Source compilation to Wasm (ms) | 1,797.947 | 9,623.840 | -81.32% |
| V8 compilation including dependencies (ms) | 16.113 | 6.494 | +148.10% |
| Main Wasm (bytes) | 349,010 | 1,890,814 | -81.54% |
| Wasm with dependencies shared (bytes) | 1,415,015 | 1,897,340 | -25.42% |
| Wasm with independent deployments (bytes) | 6,745,040 | 1,929,970 | +249.49% |
| Wasm GC allocations | 4,124,571 | 4,082,187 | +1.04% |

WebRacket ran all six additions faster. It allocated 411,989 fewer objects
in `ray` and 454,373 more in the other five combined. The biggest increases
were in `gcbench` (+149,835), `scheme-c` (+120,401) and `scheme-i` (+120,397).
The [workload notes](README.md#mutual-recursion-language-implementation-gc-and-ray-tracing)
describe the reduced inputs and functional adaptation of `peval`.

## Measurement

14 December 2026 · WebRacket compiler `f6d731bab` · macOS arm64 · Node v26.3.1 · Racket CS 9.3.0.2 · Hoot 0.10.0 · Guile 3.0.11

The [comparison runner](README.md) used the same inputs and batch sizes on
both engines. All 1,260 timed Wasm answers matched Racket. Each workload
ran five batches in each of three fresh processes per engine. The execution
time is the median of batches three through five pooled across processes.
It excludes process startup, module loading, input setup and output.
Totals sum the unrounded medians for one batch per workload.

Source compilation times use the median of three builds after warmup.
WebRacket reused a cached split runtime and Hoot compiled whole programs.
The V8 row measures compilation of all Wasm modules in each fresh process.
It excludes instantiation and later JIT work.

WebRacket’s runtime was 1,066,005 bytes. Hoot’s two support modules
totaled 6,526 bytes. The shared total counts each once. The independent
total includes them for every program. These are uncompressed default
builds. Sizes exclude JavaScript and source maps.

Separate instrumented runs counted executed Wasm GC array and struct
constructors per batch, including support modules. Counts were stable on
batches two through five. They exclude the WebRacket opening timer box,
setup and host allocations. Object counts do not measure memory in bytes.

## Execution

| Workload | WebRacket ms | Hoot ms | Change | Speedup |
|---|---:|---:|---:|---:|
| tak | 2.059 | 12.126 | -83.02% | 5.89× |
| cpstak | 1.831 | 1.961 | -6.64% | 1.07× |
| scheme-c2 | 5.002 | 25.314 | -80.24% | 5.06× |
| scheme-i2 | 9.489 | 25.312 | -62.51% | 2.67× |
| lattice2 | 292.459 | 2,928.065 | -90.01% | 10.01× |
| mazefun | 19.758 | 70.936 | -72.15% | 3.59× |
| nfa | 16.746 | 68.138 | -75.42% | 4.07× |
| deriv | 1.757 | 8.835 | -80.11% | 5.03× |
| dderiv | 2.167 | 15.019 | -85.57% | 6.93× |
| nqueens | 4.661 | 9.852 | -52.68% | 2.11× |
| earley | 3.257 | 18.044 | -81.95% | 5.54× |
| fft | 1.922 | 2.405 | -20.07% | 1.25× |
| graphs | 1.643 | 2.994 | -45.13% | 1.82× |
| paraffins | 5.813 | 14.265 | -59.25% | 2.45× |
| quicksort | 1.414 | 1.962 | -27.92% | 1.39× |
| mbrot | 0.438 | 0.737 | -40.60% | 1.68× |
| string-grow | 4.280 | 8.652 | -50.53% | 2.02× |
| counters | 2.084 | 16.738 | -87.55% | 8.03× |
| takl | 7.644 | 19.600 | -61.00% | 2.56× |
| triangle | 36.387 | 233.244 | -84.40% | 6.41× |
| lazy-sieve | 1.414 | 4.200 | -66.34% | 2.97× |
| kd-tree | 3.128 | 4.595 | -31.93% | 1.47× |
| pnpoly | 2.009 | 2.882 | -30.31% | 1.43× |
| matmul | 0.960 | 2.881 | -66.67% | 3.00× |
| cps-fib | 0.918 | 1.023 | -10.23% | 1.11× |
| mperm | 7.414 | 7.143 | +3.79% | 0.96× |
| mergesort | 1.259 | 6.318 | -80.07% | 5.02× |
| simpson | 2.349 | 11.410 | -79.41% | 4.86× |
| range-query | 6.097 | 98.194 | -93.79% | 16.11× |
| stencil | 5.749 | 33.975 | -83.08% | 5.91× |
| puzzle | 4.123 | 4.931 | -16.39% | 1.20× |
| fannkuch | 6.527 | 8.700 | -24.98% | 1.33× |
| sparse-mv | 2.093 | 2.870 | -27.09% | 1.37× |
| combinators | 3.127 | 7.341 | -57.41% | 2.35× |
| scheduler | 1.679 | 6.187 | -72.86% | 3.68× |
| egcd | 0.979 | 2.011 | -51.30% | 2.05× |
| takr2 | 6.194 | 25.403 | -75.62% | 4.10× |
| scheme-c | 3.013 | 5.777 | -47.85% | 1.92× |
| scheme-i | 4.671 | 9.058 | -48.43% | 1.94× |
| peval | 1.503 | 4.829 | -68.88% | 3.21× |
| gcbench | 2.438 | 7.505 | -67.51% | 3.08× |
| ray | 16.568 | 48.356 | -65.74% | 2.92× |
| Total | 505.022 | 3,789.788 | -86.67% | 7.50× |

## Source compilation

| Workload | WebRacket ms | Hoot ms | Change |
|---|---:|---:|---:|
| tak | 113.399 | 1,452.441 | -92.19% |
| cpstak | 119.966 | 1,456.986 | -91.77% |
| scheme-c2 | 161.707 | 1,460.287 | -88.93% |
| scheme-i2 | 148.390 | 1,473.547 | -89.93% |
| lattice2 | 164.062 | 1,501.499 | -89.07% |
| mazefun | 182.973 | 1,667.136 | -89.02% |
| nfa | 134.701 | 1,458.867 | -90.77% |
| deriv | 133.155 | 1,429.590 | -90.69% |
| dderiv | 140.205 | 1,475.595 | -90.50% |
| nqueens | 138.154 | 1,425.936 | -90.31% |
| earley | 353.220 | 1,958.025 | -81.96% |
| fft | 155.476 | 1,508.391 | -89.69% |
| graphs | 241.671 | 1,544.543 | -84.35% |
| paraffins | 183.643 | 1,507.838 | -87.82% |
| quicksort | 129.300 | 1,465.538 | -91.18% |
| mbrot | 135.777 | 1,425.195 | -90.47% |
| string-grow | 127.501 | 1,455.360 | -91.24% |
| counters | 124.057 | 1,453.662 | -91.47% |
| takl | 122.782 | 1,415.515 | -91.33% |
| triangle | 129.204 | 1,425.482 | -90.94% |
| lazy-sieve | 125.203 | 1,431.576 | -91.25% |
| kd-tree | 137.250 | 1,434.592 | -90.43% |
| pnpoly | 139.269 | 1,486.807 | -90.63% |
| matmul | 141.441 | 1,495.232 | -90.54% |
| cps-fib | 127.502 | 1,429.506 | -91.08% |
| mperm | 132.393 | 1,442.576 | -90.82% |
| mergesort | 138.127 | 1,441.856 | -90.42% |
| simpson | 137.396 | 1,467.592 | -90.64% |
| range-query | 128.559 | 1,600.931 | -91.97% |
| stencil | 143.530 | 1,517.980 | -90.54% |
| puzzle | 159.338 | 1,530.671 | -89.59% |
| fannkuch | 136.042 | 1,565.658 | -91.31% |
| sparse-mv | 153.132 | 1,546.775 | -90.10% |
| combinators | 157.774 | 1,454.218 | -89.15% |
| scheduler | 127.054 | 1,437.648 | -91.16% |
| egcd | 121.043 | 1,436.531 | -91.57% |
| takr2 | 789.161 | 1,754.293 | -55.02% |
| scheme-c | 269.643 | 1,628.336 | -83.44% |
| scheme-i | 182.229 | 1,467.866 | -87.59% |
| peval | 243.060 | 1,666.745 | -85.42% |
| gcbench | 153.709 | 1,460.174 | -89.47% |
| ray | 160.145 | 1,646.426 | -90.27% |
| Total | 7,142.343 | 63,305.422 | -88.72% |

## V8 compilation with dependencies

| Workload | WebRacket ms | Hoot ms | Change |
|---|---:|---:|---:|
| tak | 2.564 | 1.050 | +144.34% |
| cpstak | 2.529 | 1.032 | +144.99% |
| scheme-c2 | 2.601 | 1.031 | +152.17% |
| scheme-i2 | 2.681 | 0.991 | +170.53% |
| lattice2 | 2.624 | 1.071 | +145.07% |
| mazefun | 2.626 | 1.280 | +105.07% |
| nfa | 2.547 | 1.042 | +144.54% |
| deriv | 2.563 | 1.047 | +144.82% |
| dderiv | 2.605 | 1.029 | +153.25% |
| nqueens | 2.572 | 1.006 | +155.76% |
| earley | 2.582 | 1.143 | +126.00% |
| fft | 2.615 | 1.007 | +159.55% |
| graphs | 2.755 | 1.023 | +169.28% |
| paraffins | 2.559 | 1.057 | +142.15% |
| quicksort | 2.593 | 1.006 | +157.84% |
| mbrot | 2.523 | 1.139 | +121.64% |
| string-grow | 2.538 | 0.979 | +159.14% |
| counters | 2.745 | 1.034 | +165.46% |
| takl | 2.528 | 1.002 | +152.41% |
| triangle | 2.539 | 0.987 | +157.24% |
| lazy-sieve | 2.658 | 0.975 | +172.70% |
| kd-tree | 2.521 | 0.981 | +156.88% |
| pnpoly | 2.578 | 1.001 | +157.53% |
| matmul | 2.551 | 0.980 | +160.27% |
| cps-fib | 2.534 | 1.010 | +150.90% |
| mperm | 2.548 | 1.018 | +150.44% |
| mergesort | 2.502 | 0.979 | +155.51% |
| simpson | 2.528 | 0.986 | +156.33% |
| range-query | 2.544 | 2.087 | +21.91% |
| stencil | 2.568 | 1.046 | +145.52% |
| puzzle | 2.572 | 1.062 | +142.26% |
| fannkuch | 2.626 | 1.066 | +146.35% |
| sparse-mv | 2.546 | 1.014 | +151.04% |
| combinators | 2.614 | 1.002 | +160.89% |
| scheduler | 2.523 | 1.003 | +151.54% |
| egcd | 2.563 | 0.976 | +162.46% |
| takr2 | 2.639 | 1.196 | +120.72% |
| scheme-c | 2.617 | 1.066 | +145.43% |
| scheme-i | 2.565 | 0.990 | +159.14% |
| peval | 3.166 | 1.146 | +176.30% |
| gcbench | 2.519 | 1.039 | +142.36% |
| ray | 2.607 | 1.057 | +146.53% |
| Total | 108.979 | 44.635 | +144.16% |

## Main Wasm size

| Workload | WebRacket bytes | Hoot bytes | Change |
|---|---:|---:|---:|
| tak | 15,436 | 263,683 | -94.15% |
| cpstak | 16,468 | 263,205 | -93.74% |
| scheme-c2 | 31,999 | 274,860 | -88.36% |
| scheme-i2 | 28,369 | 269,524 | -89.47% |
| lattice2 | 29,596 | 280,691 | -89.46% |
| mazefun | 32,239 | 310,358 | -89.61% |
| nfa | 19,187 | 268,321 | -92.85% |
| deriv | 19,761 | 267,453 | -92.61% |
| dderiv | 21,763 | 273,051 | -92.03% |
| nqueens | 17,974 | 264,205 | -93.20% |
| earley | 48,061 | 371,954 | -87.08% |
| fft | 24,842 | 276,532 | -91.02% |
| graphs | 78,226 | 284,245 | -72.48% |
| paraffins | 28,392 | 279,748 | -89.85% |
| quicksort | 19,422 | 267,229 | -92.73% |
| mbrot | 17,986 | 265,293 | -93.22% |
| string-grow | 16,236 | 267,617 | -93.93% |
| counters | 18,103 | 265,424 | -93.18% |
| takl | 16,237 | 264,873 | -93.87% |
| triangle | 19,543 | 266,347 | -92.66% |
| lazy-sieve | 17,389 | 266,805 | -93.48% |
| kd-tree | 18,336 | 267,908 | -93.16% |
| pnpoly | 20,365 | 268,417 | -92.41% |
| matmul | 20,472 | 271,496 | -92.46% |
| cps-fib | 16,192 | 262,762 | -93.84% |
| mperm | 19,497 | 266,283 | -92.68% |
| mergesort | 19,213 | 266,572 | -92.79% |
| simpson | 19,242 | 271,256 | -92.91% |
| range-query | 19,013 | 278,857 | -93.18% |
| stencil | 19,751 | 274,362 | -92.80% |
| puzzle | 22,277 | 281,268 | -92.08% |
| fannkuch | 18,815 | 272,675 | -93.10% |
| sparse-mv | 19,575 | 276,827 | -92.93% |
| combinators | 20,382 | 267,478 | -92.38% |
| scheduler | 17,868 | 266,933 | -93.31% |
| egcd | 16,500 | 266,603 | -93.81% |
| takr2 | 79,514 | 352,744 | -77.46% |
| scheme-c | 78,659 | 310,967 | -74.71% |
| scheme-i | 33,919 | 272,384 | -87.55% |
| peval | 109,210 | 350,670 | -68.86% |
| gcbench | 19,880 | 295,204 | -93.27% |
| ray | 27,828 | 308,845 | -90.99% |
| Total | 1,173,737 | 11,761,929 | -90.02% |

## Standalone Wasm size

| Workload | WebRacket bytes | Hoot bytes | Change |
|---|---:|---:|---:|
| tak | 1,081,441 | 270,209 | +300.22% |
| cpstak | 1,082,473 | 269,731 | +301.32% |
| scheme-c2 | 1,098,004 | 281,386 | +290.21% |
| scheme-i2 | 1,094,374 | 276,050 | +296.44% |
| lattice2 | 1,095,601 | 287,217 | +281.45% |
| mazefun | 1,098,244 | 316,884 | +246.58% |
| nfa | 1,085,192 | 274,847 | +294.83% |
| deriv | 1,085,766 | 273,979 | +296.30% |
| dderiv | 1,087,768 | 279,577 | +289.08% |
| nqueens | 1,083,979 | 270,731 | +300.39% |
| earley | 1,114,066 | 378,480 | +194.35% |
| fft | 1,090,847 | 283,058 | +285.38% |
| graphs | 1,144,231 | 290,771 | +293.52% |
| paraffins | 1,094,397 | 286,274 | +282.29% |
| quicksort | 1,085,427 | 273,755 | +296.50% |
| mbrot | 1,083,991 | 271,819 | +298.79% |
| string-grow | 1,082,241 | 274,143 | +294.77% |
| counters | 1,084,108 | 271,950 | +298.64% |
| takl | 1,082,242 | 271,399 | +298.76% |
| triangle | 1,085,548 | 272,873 | +297.82% |
| lazy-sieve | 1,083,394 | 273,331 | +296.37% |
| kd-tree | 1,084,341 | 274,434 | +295.12% |
| pnpoly | 1,086,370 | 274,943 | +295.13% |
| matmul | 1,086,477 | 278,022 | +290.79% |
| cps-fib | 1,082,197 | 269,288 | +301.87% |
| mperm | 1,085,502 | 272,809 | +297.90% |
| mergesort | 1,085,218 | 273,098 | +297.37% |
| simpson | 1,085,247 | 277,782 | +290.68% |
| range-query | 1,085,018 | 285,383 | +280.20% |
| stencil | 1,085,756 | 280,888 | +286.54% |
| puzzle | 1,088,282 | 287,794 | +278.15% |
| fannkuch | 1,084,820 | 279,201 | +288.54% |
| sparse-mv | 1,085,580 | 283,353 | +283.12% |
| combinators | 1,086,387 | 274,004 | +296.49% |
| scheduler | 1,083,873 | 273,459 | +296.36% |
| egcd | 1,082,505 | 273,129 | +296.33% |
| takr2 | 1,145,519 | 359,270 | +218.85% |
| scheme-c | 1,144,664 | 317,493 | +260.53% |
| scheme-i | 1,099,924 | 278,910 | +294.37% |
| peval | 1,175,215 | 357,196 | +229.01% |
| gcbench | 1,085,885 | 301,730 | +259.89% |
| ray | 1,093,833 | 315,371 | +246.84% |
| Total | 45,945,947 | 12,036,021 | +281.74% |

## Wasm GC allocations

| Workload | WebRacket objects | Hoot objects | Change |
|---|---:|---:|---:|
| tak | 0 | 0 | — |
| cpstak | 381,656 | 381,648 | +0.00% |
| scheme-c2 | 324,000 | 324,000 | +0.00% |
| scheme-i2 | 612,000 | 612,000 | +0.00% |
| lattice2 | 4,186,637 | 6,171,142 | -32.16% |
| mazefun | 1,038,150 | 964,050 | +7.69% |
| nfa | 30,000 | 0 | — |
| deriv | 490,000 | 490,000 | +0.00% |
| dderiv | 520,000 | 520,000 | +0.00% |
| nqueens | 199,380 | 199,360 | +0.01% |
| earley | 281,103 | 281,085 | +0.01% |
| fft | 230,670 | 573,920 | -59.81% |
| graphs | 138,910 | 68,260 | +103.50% |
| paraffins | 774,970 | 774,280 | +0.09% |
| quicksort | 15 | 10 | +50.00% |
| mbrot | 0 | 0 | — |
| string-grow | 1,760 | 5,970 | -70.52% |
| counters | 327,720 | 327,720 | +0.00% |
| takl | 0 | 0 | — |
| triangle | 22 | 22 | +0.00% |
| lazy-sieve | 233,840 | 233,840 | +0.00% |
| kd-tree | 76,700 | 51,150 | +49.95% |
| pnpoly | 0 | 180,000 | -100.00% |
| matmul | 66,275 | 353,315 | -81.24% |
| cps-fib | 229,252 | 229,248 | +0.00% |
| mperm | 149,918 | 149,917 | +0.00% |
| mergesort | 90,940 | 90,900 | +0.04% |
| simpson | 747,220 | 579,220 | +29.00% |
| range-query | 17,156 | 40,964 | -58.12% |
| stencil | 123,000 | 1,003,640 | -87.74% |
| puzzle | 45 | 1,285 | -96.50% |
| fannkuch | 9 | 40,328 | -99.98% |
| sparse-mv | 376,896 | 311,424 | +21.02% |
| combinators | 266,703 | 477,168 | -44.11% |
| scheduler | 65,602 | 65,602 | +0.00% |
| egcd | 0 | 0 | — |
| takr2 | 1,440 | 0 | — |
| scheme-c | 164,195 | 43,794 | +274.93% |
| scheme-i | 164,179 | 43,782 | +274.99% |
| peval | 132,880 | 70,580 | +88.27% |
| gcbench | 435,819 | 285,984 | +52.39% |
| ray | 3,226,058 | 3,638,047 | -11.32% |
| Total | 16,105,120 | 19,583,655 | -17.76% |
