# WebRacket and Hoot on 30 closure benchmarks

On 13 December 2026, WebRacket `81119980b` ran the [full suite](README.md)
7.22× as fast as Hoot 0.10.0. The geometric mean speedup was 3.02×.
Excluding `lattice2`, the ratio of execution totals was 3.44× and
WebRacket allocated 6.59% fewer objects.

[Per-workload timings, sizes, allocation counts and percentages](hoot-30.csv)
use Hoot as the denominator. Blank percentages indicate a zero denominator.
The [earlier twelve-workload results](HOOT.md) use a different compiler revision.

| All 30 | WebRacket | Hoot | Difference |
|---|---:|---:|---:|
| Batch execution (ms) | 517.858 | 3,738.985 | -86.15% |
| Warm source compilation to Wasm (ms) | 4,453.123 | 45,090.094 | -90.12% |
| V8 module compilation including dependencies (ms) | 86.239 | 36.368 | +137.13% |
| V8 main module compilation (ms) | 6.318 | 18.203 | -65.29% |
| V8 compilation with shared dependencies counted once, estimated (ms) | 8.982 | 18.794 | -52.21% |
| Main Wasm module (bytes) | 709,047 | 8,239,322 | -91.39% |
| Independent deployments including all modules (bytes) | 33,479,547 | 8,435,102 | +296.91% |
| Wasm with dependencies counted once per group (bytes) | 1,801,397 | 8,245,848 | -78.15% |
| Wasm GC allocations | 12,064,909 | 14,605,661 | -17.40% |

WebRacket had the lower median on 28 workloads. The small Hoot leads on
`cpstak` and `mperm` reversed in follow-up runs. WebRacket won seven of
twelve additional pairs on each. Those runs are excluded from the totals.

## Execution

| Workload | WebRacket ms | Hoot ms | WebRacket time change | Hoot time / WebRacket time |
|---|---:|---:|---:|---:|
| tak | 2.109 | 12.455 | -83.07% | 5.91× |
| cpstak | 1.973 | 1.936 | +1.94% | 0.98× |
| scheme-c2 | 5.167 | 28.346 | -81.77% | 5.49× |
| scheme-i2 | 9.972 | 27.092 | -63.19% | 2.72× |
| lattice2 | 297.553 | 2,980.214 | -90.02% | 10.02× |
| mazefun | 19.655 | 72.721 | -72.97% | 3.70× |
| nfa | 16.580 | 71.481 | -76.80% | 4.31× |
| deriv | 1.855 | 9.772 | -81.02% | 5.27× |
| dderiv | 2.227 | 14.846 | -85.00% | 6.67× |
| nqueens | 4.904 | 10.333 | -52.54% | 2.11× |
| earley | 3.556 | 20.173 | -82.37% | 5.67× |
| fft | 1.991 | 2.529 | -21.29% | 1.27× |
| graphs | 1.811 | 3.347 | -45.90% | 1.85× |
| paraffins | 6.964 | 15.222 | -54.25% | 2.19× |
| quicksort | 1.450 | 2.080 | -30.27% | 1.43× |
| mbrot | 0.441 | 0.747 | -40.98% | 1.69× |
| string-grow | 4.953 | 9.290 | -46.68% | 1.88× |
| counters | 2.280 | 18.085 | -87.39% | 7.93× |
| takl | 7.631 | 20.668 | -63.08% | 2.71× |
| triangle | 91.195 | 237.838 | -61.66% | 2.61× |
| lazy-sieve | 1.514 | 4.403 | -65.60% | 2.91× |
| kd-tree | 3.192 | 4.872 | -34.48% | 1.53× |
| pnpoly | 2.071 | 2.961 | -30.05% | 1.43× |
| matmul | 1.104 | 2.976 | -62.92% | 2.70× |
| cps-fib | 1.019 | 1.024 | -0.44% | 1.00× |
| mperm | 7.573 | 7.511 | +0.82% | 0.99× |
| mergesort | 1.329 | 6.673 | -80.08% | 5.02× |
| simpson | 2.462 | 11.883 | -79.28% | 4.83× |
| range-query | 6.333 | 100.650 | -93.71% | 15.89× |
| stencil | 6.994 | 36.859 | -81.02% | 5.27× |

## Measurement

The host ran macOS arm64, Racket 9.3.0.2, Guile 3.0.11 and Node 26.3.1.
Both compilers used the same kernels and iterations per batch. The Hoot
driver used subtraction for the two driver decrements, a clock import
and host-side output formatting. All 900 timed answers matched native
Racket. Workload order rotated and compiler order alternated.
Each workload ran in three fresh processes per compiler, with five batches
per process. Execution uses the median of the last three batches pooled
across processes. It excludes loading and reporting. Totals sum unrounded
per-workload medians.

Source times use three warm builds after compiling `tak` once. WebRacket
reused a split runtime and provider cache. Hoot compiled whole programs.
The shared V8 estimate adds a single median support compilation time to
the sum of the main module medians. Uncompressed Wasm sizes exclude
JavaScript and maps. The WebRacket runtime was 1,092,350 bytes and
Hoot's two helpers totaled 6,526 bytes.

Separate instrumented builds counted executed Wasm GC struct and array
constructors in each batch, including support modules. Counts agreed on
batches two through five. They exclude the WebRacket opening clock box,
setup and host allocations. Counts measure objects before engine
optimizations and give no measure of live bytes.
