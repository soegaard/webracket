# WebRacket, Hoot and native Racket on 54 closure benchmarks

2026-12-14 · Racket CS 9.3.0.2 · Hoot 0.10.0 · Guile 3.0.11 · Node v26.3.1 · macOS-26.5-arm64-arm-64bit-Mach-O

WebRacket ran faster than Hoot on 51 of 54 workloads. The geometric mean
speedup was 3.12× with equal weight per program. The ratio of summed times
was 8.76×. Compiled Racket ran faster than WebRacket on 51 workloads.
WebRacket led on `fft`, `mbrot` and `ray`.

The totals are sensitive to the workload mix. `lattice2` accounted for
56.25% of WebRacket time, 63.99% of Hoot time and 62.08% of native Racket
time. `parsing` accounted for another 14.20% of Hoot time. The tables
below also show the results with each of these workloads omitted.

WebRacket used 85.39% less source compilation time than Hoot and 137.85%
more V8 compilation time. Sharing the support modules across 54 programs
saved 80.80% of Wasm bytes relative to Hoot. Including the support modules
with each program individually cost 281.12% more bytes.

## The six additions

WebRacket was faster than Hoot on `fib`, `fibfp`, `array1` and `primes`.
Hoot ran `sum` in 0.336 ms and `sumfp` in 0.386 ms, compared with
1.106 ms and 1.463 ms for WebRacket. Native Racket led on all six.
The small difference on `simplex` was the only other Hoot win.

The six added 1,762,084 WebRacket objects and 703,480 Hoot objects per
batch. The entire difference of 1,058,604 objects came from `fibfp`
and `sumfp`. A separate WebRacket allocation run confirmed that these
two workloads allocated 1,602,516 boxed flonums, 90.94% of the new
group's objects. Both Wasm engines allocated zero objects for `fib` and
`sum`. Object counts do not measure storage volume. For example, the
two million-element arrays in `array1` each count as one object.

The [CSV](three-way-54.csv) contains unrounded measurements and percentages.
See the [workload descriptions and reproduction commands](README.md).
Previous covers the first 48 programs measured in this run. New covers
`fib`, `fibfp`, `sum`, `sumfp`, `array1` and `primes`. Native Racket
compiled every program before measurement and loaded the resulting
`.zo` file with `racket -t`.

## Group comparisons

Each group uses the same run. Totals sum the unrounded medians. Geometric means give each workload equal weight and divide the reference time by WebRacket time. A value above 1× favors WebRacket. Percentage changes use the named reference as denominator. Negative changes mean less time, fewer bytes or fewer objects.

| Group | Count | WebRacket ms | Hoot ms | Racket ms | vs Hoot | vs Racket | Geomean vs Hoot | Geomean vs Racket | Wins vs Hoot | Wins vs Racket |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| Previous | 48 | 506.374 | 4,491.902 | 265.413 | -88.73% | +90.79% | 3.326× | 0.386× | 47 | 3 |
| New | 6 | 15.691 | 80.365 | 8.461 | -80.47% | +85.45% | 1.858× | 0.343× | 4 | 0 |
| Without lattice2 | 53 | 228.398 | 1,646.294 | 103.862 | -86.13% | +119.91% | 3.050× | 0.378× | 50 | 3 |
| Without parsing | 53 | 519.141 | 3,922.993 | 273.491 | -86.77% | +89.82% | 2.877× | 0.389× | 50 | 3 |
| Total | 54 | 522.065 | 4,572.267 | 273.874 | -88.58% | +90.62% | 3.118× | 0.381× | 51 | 3 |

Source compilation uses loaded compilers. V8 compilation measures each program with its dependencies in a fresh process.

| Group | WebRacket build ms | Hoot build ms | Racket build ms | vs Hoot | vs Racket | WebRacket V8 ms | Hoot V8 ms | vs Hoot |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| Previous | 11,094.041 | 74,351.688 | 612.945 | -85.08% | +1709.96% | 128.091 | 54.116 | +136.70% |
| New | 1,032.231 | 8,633.728 | 48.864 | -88.04% | +2012.46% | 15.367 | 6.199 | +147.89% |
| Without lattice2 | 11,932.274 | 81,477.332 | 649.833 | -85.36% | +1736.21% | 140.883 | 59.149 | +138.18% |
| Without parsing | 11,539.387 | 80,856.866 | 628.239 | -85.73% | +1736.78% | 140.549 | 59.055 | +138.00% |
| Total | 12,126.272 | 82,985.416 | 661.809 | -85.39% | +1732.29% | 143.458 | 60.315 | +137.85% |

All sizes are in bytes. Shared Wasm includes each support module once per group. Standalone Wasm includes one copy per program.

| Group | WebRacket main | Hoot main | vs Hoot | WebRacket shared | Hoot shared | vs Hoot | WebRacket standalone | Hoot standalone | vs Hoot | Racket .zo |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| Previous | 1,766,646 | 13,664,690 | -87.07% | 2,833,111 | 13,671,216 | -79.28% | 52,956,966 | 13,977,938 | +278.86% | 611,345 |
| New | 95,451 | 1,582,160 | -93.97% | 1,161,916 | 1,588,686 | -26.86% | 6,494,241 | 1,621,316 | +300.55% | 55,866 |
| Without lattice2 | 1,832,501 | 14,966,149 | -87.76% | 2,898,966 | 14,972,675 | -80.64% | 58,355,146 | 15,312,027 | +281.11% | 653,502 |
| Without parsing | 1,710,257 | 14,804,354 | -88.45% | 2,776,722 | 14,810,880 | -81.25% | 58,232,902 | 15,150,232 | +284.37% | 638,693 |
| Total | 1,862,097 | 15,246,850 | -87.79% | 2,928,562 | 15,253,376 | -80.80% | 59,451,207 | 15,599,254 | +281.12% | 667,211 |

Allocation counts cover one steady batch per workload.

| Group | WebRacket objects | Hoot objects | vs Hoot | WebRacket closures | WebRacket $Args | Racket estimated bytes |
|---|---:|---:|---:|---:|---:|---:|
| Previous | 13,142,388 | 21,008,431 | -37.44% | 1,472,246 | 6,019 | 433,425,936 |
| New | 1,762,084 | 703,480 | +150.48% | 0 | 0 | 30,493,232 |
| Without lattice2 | 10,717,835 | 15,540,769 | -31.03% | 1,316,875 | 6,019 | 315,748,736 |
| Without parsing | 14,879,369 | 20,842,032 | -28.61% | 1,467,024 | 6 | 463,773,712 |
| Total | 14,904,472 | 21,711,911 | -31.35% | 1,472,246 | 6,019 | 463,919,168 |

## Execution time per batch

Times are milliseconds. A negative change means faster execution.

| Benchmark | Iterations | WebRacket | Hoot | Racket | WebRacket vs Hoot | WebRacket vs Racket | Hoot vs Racket |
|---|---:|---:|---:|---:|---:|---:|---:|
| tak | 8 | 2.113 | 12.167 | 0.478 | -82.63% | +342.10% | +2,445.48% |
| cpstak | 8 | 1.819 | 1.951 | 0.979 | -6.75% | +85.79% | +99.25% |
| scheme-c2 | 500 | 5.071 | 25.664 | 1.094 | -80.24% | +363.54% | +2,245.85% |
| scheme-i2 | 500 | 9.474 | 28.967 | 2.306 | -67.29% | +310.83% | +1,156.14% |
| lattice2 | 1 | 293.667 | 2,925.973 | 170.012 | -89.96% | +72.73% | +1,621.04% |
| mazefun | 50 | 19.033 | 71.826 | 5.526 | -73.50% | +244.42% | +1,199.78% |
| nfa | 10000 | 16.558 | 68.411 | 5.085 | -75.80% | +225.63% | +1,245.35% |
| deriv | 10000 | 1.843 | 8.844 | 0.612 | -79.16% | +201.16% | +1,345.04% |
| dderiv | 10000 | 2.194 | 14.187 | 0.638 | -84.54% | +243.87% | +2,123.59% |
| nqueens | 20 | 4.823 | 9.889 | 1.043 | -51.23% | +362.43% | +848.11% |
| earley | 1 | 3.429 | 19.464 | 1.530 | -82.38% | +124.13% | +1,172.18% |
| fft | 10 | 2.010 | 2.316 | 2.516 | -13.22% | -20.10% | -7.93% |
| graphs | 1 | 1.522 | 2.964 | 0.383 | -48.65% | +297.36% | +673.77% |
| paraffins | 10 | 6.211 | 14.520 | 1.924 | -57.23% | +222.82% | +654.70% |
| quicksort | 5 | 1.379 | 2.020 | 1.109 | -31.75% | +24.33% | +82.16% |
| mbrot | 1 | 0.438 | 0.735 | 4.680 | -40.41% | -90.65% | -84.30% |
| string-grow | 10 | 4.612 | 8.845 | 1.861 | -47.86% | +147.80% | +375.27% |
| counters | 20 | 2.104 | 16.481 | 0.761 | -87.23% | +176.52% | +2,065.68% |
| takl | 8 | 7.411 | 19.857 | 3.418 | -62.68% | +116.82% | +480.96% |
| triangle | 1 | 38.657 | 237.751 | 27.705 | -83.74% | +39.53% | +758.15% |
| lazy-sieve | 20 | 1.446 | 4.297 | 0.621 | -66.36% | +132.78% | +591.89% |
| kd-tree | 50 | 3.104 | 4.557 | 0.946 | -31.89% | +228.11% | +381.69% |
| pnpoly | 1000 | 2.008 | 2.952 | 1.875 | -31.99% | +7.10% | +57.46% |
| matmul | 5 | 0.974 | 2.785 | 0.890 | -65.01% | +9.49% | +212.95% |
| cps-fib | 4 | 0.938 | 1.034 | 0.480 | -9.33% | +95.39% | +115.50% |
| mperm | 1 | 7.357 | 7.486 | 1.976 | -1.73% | +272.31% | +278.85% |
| mergesort | 20 | 1.276 | 6.346 | 0.415 | -79.89% | +207.56% | +1,429.21% |
| simpson | 10 | 2.236 | 11.515 | 1.311 | -80.58% | +70.54% | +778.36% |
| range-query | 2 | 5.388 | 96.860 | 1.433 | -94.44% | +276.01% | +6,659.28% |
| stencil | 20 | 5.324 | 36.212 | 1.913 | -85.30% | +178.28% | +1,792.96% |
| puzzle | 5 | 4.052 | 4.899 | 1.260 | -17.29% | +221.59% | +288.83% |
| fannkuch | 1 | 6.523 | 9.001 | 2.579 | -27.52% | +152.94% | +249.00% |
| sparse-mv | 32 | 2.119 | 2.953 | 1.017 | -28.24% | +108.33% | +190.33% |
| combinators | 3 | 2.126 | 7.674 | 0.616 | -72.30% | +245.16% | +1,145.83% |
| scheduler | 1 | 1.631 | 6.237 | 0.732 | -73.86% | +122.76% | +752.08% |
| egcd | 2 | 0.990 | 1.959 | 0.381 | -49.48% | +159.77% | +414.22% |
| takr2 | 8 | 6.256 | 24.897 | 1.510 | -74.87% | +314.32% | +1,548.84% |
| scheme-c | 1 | 2.698 | 5.320 | 0.346 | -49.29% | +679.71% | +1,437.60% |
| scheme-i | 1 | 4.532 | 9.390 | 0.819 | -51.74% | +453.32% | +1,046.52% |
| peval | 10 | 1.266 | 4.772 | 0.340 | -73.47% | +272.39% | +1,303.55% |
| gcbench | 1 | 1.532 | 7.622 | 0.427 | -79.91% | +258.67% | +1,685.01% |
| ray | 1 | 4.126 | 47.510 | 6.568 | -91.32% | -37.19% | +623.35% |
| kanren | 1 | 1.087 | 3.349 | 0.215 | -67.53% | +405.76% | +1,457.44% |
| nboyer | 1 | 5.792 | 25.642 | 1.192 | -77.41% | +385.88% | +2,051.19% |
| parsing | 1 | 2.925 | 649.274 | 0.383 | -99.55% | +663.63% | +169,423.23% |
| dynamic | 60 | 1.779 | 9.160 | 0.688 | -80.58% | +158.53% | +1,231.44% |
| simplex | 250 | 1.086 | 1.070 | 0.374 | +1.53% | +190.50% | +186.13% |
| transducers | 80 | 1.437 | 4.296 | 0.446 | -66.55% | +222.22% | +863.19% |
| fib | 4 | 1.231 | 6.661 | 0.238 | -81.52% | +417.24% | +2,698.72% |
| fibfp | 4 | 2.400 | 8.448 | 0.961 | -71.60% | +149.70% | +779.09% |
| sum | 20 | 1.106 | 0.336 | 0.178 | +228.68% | +521.35% | +89.04% |
| sumfp | 20 | 1.463 | 0.386 | 0.787 | +279.52% | +85.92% | -51.01% |
| array1 | 1 | 8.253 | 59.933 | 5.876 | -86.23% | +40.45% | +919.96% |
| primes | 10 | 1.239 | 4.601 | 0.421 | -73.08% | +194.24% | +992.96% |
| Total |  | 522.065 | 4,572.267 | 273.874 | -88.58% | +90.62% | +1,569.48% |

## Compilation and main program size

| Benchmark | WebRacket ms | Hoot ms | Racket ms | vs Hoot | WebRacket Wasm B | Hoot Wasm B | vs Hoot | Racket .zo B |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| tak | 179.566 | 1,510.644 | 7.034 | -88.11% | 15,436 | 263,687 | -94.15% | 9,302 |
| cpstak | 173.166 | 1,456.012 | 6.973 | -88.11% | 16,468 | 263,208 | -93.74% | 9,347 |
| scheme-c2 | 208.271 | 1,524.000 | 8.785 | -86.33% | 31,999 | 274,865 | -88.36% | 11,271 |
| scheme-i2 | 203.750 | 1,474.299 | 8.682 | -86.18% | 28,265 | 269,523 | -89.51% | 10,675 |
| lattice2 | 193.998 | 1,508.084 | 11.976 | -87.14% | 29,596 | 280,701 | -89.46% | 13,709 |
| mazefun | 235.617 | 1,672.633 | 20.066 | -85.91% | 32,239 | 310,362 | -89.61% | 14,879 |
| nfa | 192.004 | 1,468.294 | 7.606 | -86.92% | 19,187 | 268,321 | -92.85% | 9,424 |
| deriv | 185.648 | 1,479.028 | 7.997 | -87.45% | 19,761 | 267,447 | -92.61% | 10,617 |
| dderiv | 181.112 | 1,526.226 | 8.955 | -88.13% | 21,763 | 273,052 | -92.03% | 11,373 |
| nqueens | 161.435 | 1,494.671 | 9.695 | -89.20% | 17,974 | 264,204 | -93.20% | 9,694 |
| earley | 374.815 | 1,992.203 | 35.662 | -81.19% | 47,790 | 371,941 | -87.15% | 28,421 |
| fft | 196.681 | 1,597.651 | 15.200 | -87.69% | 24,842 | 276,529 | -91.02% | 14,915 |
| graphs | 285.643 | 1,577.463 | 20.170 | -81.89% | 79,423 | 284,245 | -72.06% | 19,214 |
| paraffins | 226.645 | 1,556.712 | 13.001 | -85.44% | 27,798 | 279,748 | -90.06% | 13,423 |
| quicksort | 166.024 | 1,464.068 | 8.381 | -88.66% | 19,422 | 267,234 | -92.73% | 10,762 |
| mbrot | 174.784 | 1,504.834 | 8.391 | -88.39% | 17,986 | 265,289 | -93.22% | 10,355 |
| string-grow | 171.646 | 1,492.235 | 6.560 | -88.50% | 16,236 | 267,611 | -93.93% | 9,316 |
| counters | 158.938 | 1,461.273 | 8.429 | -89.12% | 18,103 | 265,424 | -93.18% | 9,868 |
| takl | 161.905 | 1,443.835 | 8.779 | -88.79% | 16,237 | 264,871 | -93.87% | 9,475 |
| triangle | 151.859 | 1,470.032 | 9.719 | -89.67% | 18,623 | 266,343 | -93.01% | 10,548 |
| lazy-sieve | 164.538 | 1,467.236 | 8.909 | -88.79% | 17,389 | 266,805 | -93.48% | 9,930 |
| kd-tree | 165.440 | 1,460.671 | 9.066 | -88.67% | 18,336 | 267,906 | -93.16% | 10,568 |
| pnpoly | 170.601 | 1,490.454 | 9.110 | -88.55% | 19,712 | 268,417 | -92.66% | 10,610 |
| matmul | 179.790 | 1,481.977 | 9.177 | -87.87% | 20,472 | 271,495 | -92.46% | 11,533 |
| cps-fib | 198.558 | 1,458.276 | 7.194 | -86.38% | 16,192 | 262,763 | -93.84% | 9,260 |
| mperm | 159.176 | 1,478.501 | 8.066 | -89.23% | 19,497 | 266,288 | -92.68% | 10,121 |
| mergesort | 185.476 | 1,443.380 | 8.761 | -87.15% | 19,213 | 266,568 | -92.79% | 10,689 |
| simpson | 158.176 | 1,525.816 | 9.090 | -89.63% | 19,194 | 271,260 | -92.92% | 11,224 |
| range-query | 154.852 | 1,639.477 | 9.039 | -90.55% | 18,820 | 278,856 | -93.25% | 10,548 |
| stencil | 174.099 | 1,527.537 | 10.084 | -88.60% | 19,733 | 274,361 | -92.81% | 12,194 |
| puzzle | 217.379 | 1,583.622 | 11.880 | -86.27% | 21,873 | 281,262 | -92.22% | 13,462 |
| fannkuch | 184.720 | 1,556.613 | 9.947 | -88.13% | 18,815 | 272,681 | -93.10% | 11,778 |
| sparse-mv | 221.356 | 1,556.266 | 10.266 | -85.78% | 19,575 | 276,823 | -92.93% | 12,545 |
| combinators | 211.139 | 1,490.301 | 10.644 | -85.83% | 21,757 | 267,482 | -91.87% | 11,188 |
| scheduler | 175.163 | 1,450.768 | 8.892 | -87.93% | 17,673 | 266,932 | -93.38% | 9,956 |
| egcd | 222.600 | 1,461.970 | 8.054 | -84.77% | 16,500 | 266,609 | -93.81% | 10,079 |
| takr2 | 876.552 | 1,772.934 | 40.764 | -50.56% | 79,514 | 352,742 | -77.46% | 15,558 |
| scheme-c | 327.910 | 1,691.130 | 28.110 | -80.61% | 78,724 | 310,968 | -74.68% | 21,408 |
| scheme-i | 228.745 | 1,487.012 | 11.747 | -84.62% | 34,022 | 272,380 | -87.51% | 12,631 |
| peval | 309.725 | 1,686.457 | 14.273 | -81.63% | 109,210 | 350,665 | -68.86% | 14,929 |
| gcbench | 204.459 | 1,496.529 | 9.593 | -86.34% | 19,552 | 295,204 | -93.38% | 11,849 |
| ray | 234.775 | 1,652.997 | 14.570 | -85.80% | 28,875 | 308,846 | -90.65% | 15,460 |
| kanren | 210.042 | 1,508.505 | 11.504 | -86.08% | 26,063 | 280,568 | -90.71% | 13,327 |
| nboyer | 564.593 | 1,673.495 | 16.549 | -66.26% | 332,224 | 349,096 | -4.83% | 17,612 |
| parsing | 586.885 | 2,128.550 | 33.570 | -72.43% | 151,840 | 442,496 | -65.69% | 28,518 |
| dynamic | 234.193 | 1,540.086 | 13.892 | -84.79% | 41,796 | 283,088 | -85.24% | 14,554 |
| simplex | 190.471 | 1,505.496 | 13.555 | -87.35% | 20,968 | 278,541 | -92.47% | 12,924 |
| transducers | 199.121 | 1,461.435 | 24.578 | -86.37% | 19,959 | 268,983 | -92.58% | 10,302 |
| fib | 161.206 | 1,433.468 | 8.915 | -88.75% | 15,344 | 263,204 | -94.17% | 9,177 |
| fibfp | 177.861 | 1,431.914 | 8.234 | -87.58% | 15,386 | 263,306 | -94.16% | 9,368 |
| sum | 190.929 | 1,433.635 | 7.170 | -86.68% | 15,458 | 262,679 | -94.12% | 8,895 |
| sumfp | 163.241 | 1,430.124 | 7.715 | -88.59% | 15,654 | 262,553 | -94.04% | 9,035 |
| array1 | 173.875 | 1,467.114 | 8.722 | -88.15% | 17,139 | 265,633 | -93.55% | 9,823 |
| primes | 165.119 | 1,437.473 | 8.108 | -88.51% | 16,470 | 264,785 | -93.78% | 9,568 |
| Total | 12,126.272 | 82,985.416 | 661.809 | -85.39% | 1,862,097 | 15,246,850 | -87.79% | 667,211 |

## Allocations per batch

| Benchmark | WebRacket objects | Hoot objects | vs Hoot | WebRacket closures | WebRacket $Args | Racket estimated bytes |
|---|---:|---:|---:|---:|---:|---:|
| tak | 0 | 0 | — | 0 | 0 | 1,184 |
| cpstak | 381,656 | 381,648 | +0.00% | 381,656 | 0 | 16,293,120 |
| scheme-c2 | 324,000 | 324,000 | +0.00% | 116,500 | 0 | 6,963,856 |
| scheme-i2 | 612,000 | 612,000 | +0.00% | 0 | 0 | 9,815,520 |
| lattice2 | 4,186,637 | 6,171,142 | -32.16% | 155,371 | 0 | 148,170,432 |
| mazefun | 1,038,150 | 964,050 | +7.69% | 6,150 | 0 | 14,484,624 |
| nfa | 30,000 | 0 | — | 30,000 | 0 | 35,008 |
| deriv | 490,000 | 490,000 | +0.00% | 0 | 0 | 7,842,784 |
| dderiv | 520,000 | 520,000 | +0.00% | 0 | 0 | 8,323,728 |
| nqueens | 199,380 | 199,360 | +0.01% | 20 | 0 | 3,199,168 |
| earley | 281,103 | 281,085 | +0.01% | 16 | 1 | 4,583,408 |
| fft | 230,470 | 573,920 | -59.84% | 10 | 0 | 9,352,144 |
| graphs | 131,822 | 68,260 | +93.12% | 55,791 | 0 | 3,143,392 |
| paraffins | 766,480 | 774,280 | -1.01% | 10,540 | 0 | 16,084,752 |
| quicksort | 15 | 10 | +50.00% | 5 | 0 | 169,568 |
| mbrot | 0 | 0 | — | 0 | 0 | 21,750,480 |
| string-grow | 1,760 | 5,970 | -70.52% | 0 | 0 | 31,486,288 |
| counters | 327,720 | 327,720 | +0.00% | 163,840 | 0 | 5,902,096 |
| takl | 0 | 0 | — | 0 | 0 | 41,808 |
| triangle | 22 | 22 | +0.00% | 1 | 0 | 187,584 |
| lazy-sieve | 233,840 | 233,840 | +0.00% | 116,900 | 0 | 5,442,752 |
| kd-tree | 76,700 | 51,150 | +49.95% | 51,150 | 0 | 1,639,648 |
| pnpoly | 0 | 180,000 | -100.00% | 0 | 0 | 2,882,496 |
| matmul | 66,275 | 353,315 | -81.24% | 15 | 0 | 5,775,840 |
| cps-fib | 229,252 | 229,248 | +0.00% | 229,252 | 0 | 7,341,104 |
| mperm | 149,918 | 149,917 | +0.00% | 2 | 0 | 2,406,432 |
| mergesort | 90,940 | 90,900 | +0.04% | 40 | 0 | 1,455,264 |
| simpson | 745,940 | 579,220 | +28.78% | 640 | 0 | 9,257,424 |
| range-query | 17,156 | 40,964 | -58.12% | 8,192 | 0 | 462,912 |
| stencil | 41,080 | 1,003,640 | -95.91% | 20,480 | 0 | 5,457,040 |
| puzzle | 45 | 1,285 | -96.50% | 10 | 5 | 31,824 |
| fannkuch | 9 | 40,328 | -99.98% | 1 | 0 | 10,240 |
| sparse-mv | 376,896 | 311,424 | +21.02% | 0 | 0 | 5,246,928 |
| combinators | 27 | 477,168 | -99.99% | 27 | 0 | 7,076,368 |
| scheduler | 65,602 | 65,602 | +0.00% | 65,600 | 0 | 2,101,408 |
| egcd | 0 | 0 | — | 0 | 0 | 928 |
| takr2 | 1,440 | 0 | — | 800 | 0 | 1,184 |
| scheme-c | 43,798 | 43,794 | +0.01% | 5 | 0 | 701,760 |
| scheme-i | 43,782 | 43,782 | +0.00% | 0 | 0 | 705,488 |
| peval | 98,370 | 70,580 | +39.37% | 10,540 | 0 | 1,340,304 |
| gcbench | 285,986 | 285,984 | +0.00% | 0 | 0 | 6,898,320 |
| ray | 436,009 | 3,638,047 | -88.02% | 5,827 | 0 | 48,999,200 |
| kanren | 54,968 | 51,710 | +6.30% | 35,823 | 0 | 1,307,648 |
| nboyer | 254,577 | 254,577 | +0.00% | 0 | 0 | 4,085,408 |
| parsing | 25,103 | 869,879 | -97.11% | 5,222 | 6,013 | 145,456 |
| dynamic | 146,220 | 132,480 | +10.37% | 60 | 0 | 2,858,560 |
| simplex | 135,000 | 115,250 | +17.14% | 0 | 0 | 1,945,072 |
| transducers | 2,240 | 880 | +154.55% | 1,760 | 0 | 17,984 |
| fib | 0 | 0 | — | 0 | 0 | 992 |
| fibfp | 802,376 | 343,872 | +133.34% | 0 | 0 | 5,506,752 |
| sum | 0 | 0 | — | 0 | 0 | 1,680 |
| sumfp | 800,140 | 200,040 | +299.99% | 0 | 0 | 6,404,992 |
| array1 | 8 | 8 | +0.00% | 0 | 0 | 16,017,504 |
| primes | 159,560 | 159,560 | +0.00% | 0 | 0 | 2,561,312 |
| Total | 14,904,472 | 21,711,911 | -31.35% | 1,472,246 | 6,019 | 463,919,168 |

## Method

Each engine ran the same Scheme kernels and iteration counts in three fresh processes. Process order rotated across rounds. All five batch results per process were checked against native Racket. Times use the median of batches 3–5 pooled across processes. Setup, startup, Wasm compilation by V8 and output formatting are outside the execution interval.

Compilation uses three warm builds. WebRacket shares a cached split runtime, Hoot compiles whole programs, and native Racket compiles racket/base modules to .zo files. Sizes exclude installed engines and JS loaders. Native .zo files depend on the installed Racket runtime.

Separate probes count Wasm GC array and struct constructions, including support modules and excluding the WebRacket opening clock box. Counts use steady batches after lazy metadata and symbol initialization. Racket uses the median of the final three deltas from (current-memory-use 'cumulative). The byte estimates include measurement overhead. They cannot be compared directly to object counts.
