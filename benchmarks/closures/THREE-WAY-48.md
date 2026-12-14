# WebRacket, Hoot and native Racket on 48 closure benchmarks

2026-12-14 · Racket CS 9.3.0.2 · Hoot 0.10.0 · Guile 3.0.11 · Node v26.3.1 · macOS-26.5-arm64-arm-64bit-Mach-O

WebRacket ran faster than Hoot on 47 of 48 workloads. Hoot led on
`cps-fib` by 0.048 ms per batch. With each workload weighted equally,
WebRacket's geometric mean speedup over Hoot was 3.17×. The ratio of
summed times was 8.73×. Native Racket ran faster than WebRacket on 46
workloads. WebRacket led on `fft` and `mbrot`.

Two workloads have an outsized effect on elapsed time. `lattice2` took
56.45% of WebRacket time and 65.78% of Hoot time. `parsing` took another
0.56% and 14.27%, respectively. The tables below omit each separately
to show how sensitive the totals are to the mix of programs.

WebRacket used 79.28% fewer Wasm bytes when the runtime was shared across
all 48 programs. Shipping every program with its own runtime cost 278.77%
more bytes than Hoot. The WebRacket source compiler used a cached split
runtime. V8 compiled each program and its dependencies in a fresh process.

The six new workloads allocated 42,865 WebRacket closures and 156,253
argument arrays. `kanren` alone accounted for 35,823 closures.
`transducers` allocated 122,880 argument arrays, one per input element
across three pipelines and 80 repetitions. This represents 48.59% of all
argument arrays across the suite.

See the [CSV](three-way-48.csv) for unrounded measurements and the
[workload descriptions and reproduction commands](README.md). Previous
covers the first 42 programs measured in this run. New covers `kanren`,
`nboyer`, `parsing`, `dynamic`, `simplex` and `transducers`.

## Group comparisons

Each group uses the same run. Totals sum the unrounded medians. Geometric means give each workload equal weight and divide the reference time by WebRacket time. A value above 1× favors WebRacket. Percentage changes use the named reference as denominator. Negative changes mean less time, fewer bytes or fewer objects.

| Group | Count | WebRacket ms | Hoot ms | Racket ms | vs Hoot | vs Racket | Geomean vs Hoot | Geomean vs Racket | Wins vs Hoot | Wins vs Racket |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| Previous | 42 | 511.493 | 3,897.319 | 265.138 | -86.88% | +92.92% | 2.918× | 0.392× | 41 | 2 |
| New | 6 | 14.984 | 698.102 | 3.370 | -97.85% | +344.64% | 5.623× | 0.236× | 6 | 0 |
| Without lattice2 | 47 | 229.258 | 1,572.720 | 96.061 | -85.42% | +138.66% | 3.090× | 0.364× | 46 | 2 |
| Without parsing | 47 | 523.541 | 3,939.829 | 268.107 | -86.71% | +95.27% | 2.893× | 0.376× | 46 | 2 |
| Total | 48 | 526.477 | 4,595.420 | 268.508 | -88.54% | +96.07% | 3.168× | 0.368× | 47 | 2 |

Source compilation uses loaded compilers. V8 compilation measures each program with its dependencies in a fresh process.

| Group | WebRacket build ms | Hoot build ms | Racket build ms | vs Hoot | vs Racket | WebRacket V8 ms | Hoot V8 ms | vs Hoot |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| Previous | 7,092.567 | 63,612.458 | 438.873 | -88.85% | +1516.09% | 113.295 | 50.040 | +126.41% |
| New | 1,591.330 | 9,807.021 | 89.798 | -83.77% | +1672.12% | 17.322 | 7.049 | +145.75% |
| Without lattice2 | 8,524.255 | 71,927.958 | 517.003 | -88.15% | +1548.78% | 128.043 | 55.837 | +129.31% |
| Without parsing | 8,153.556 | 71,266.298 | 496.792 | -88.56% | +1541.24% | 127.441 | 55.597 | +129.22% |
| Total | 8,683.897 | 73,419.479 | 528.671 | -88.17% | +1542.59% | 130.618 | 57.088 | +128.80% |

All sizes are in bytes. Shared Wasm includes each support module once per group. Standalone Wasm includes one copy per program.

| Group | WebRacket main | Hoot main | vs Hoot | WebRacket shared | Hoot shared | vs Hoot | WebRacket standalone | Hoot standalone | vs Hoot | Racket .zo |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| Previous | 1,173,250 | 11,761,958 | -90.03% | 2,239,458 | 11,768,484 | -80.97% | 45,953,986 | 12,036,050 | +281.80% | 514,108 |
| New | 593,167 | 1,902,797 | -68.83% | 1,659,375 | 1,909,323 | -13.09% | 6,990,415 | 1,941,953 | +259.97% | 97,237 |
| Without lattice2 | 1,736,821 | 13,384,060 | -87.02% | 2,803,029 | 13,390,586 | -79.07% | 51,848,597 | 13,690,782 | +278.71% | 597,636 |
| Without parsing | 1,614,577 | 13,222,253 | -87.79% | 2,680,785 | 13,228,779 | -79.74% | 51,726,353 | 13,528,975 | +282.34% | 582,827 |
| Total | 1,766,417 | 13,664,755 | -87.07% | 2,832,625 | 13,671,281 | -79.28% | 52,944,401 | 13,978,003 | +278.77% | 611,345 |

Allocation counts cover one steady batch per workload.

| Group | WebRacket objects | Hoot objects | vs Hoot | WebRacket closures | WebRacket $Args | Racket estimated bytes |
|---|---:|---:|---:|---:|---:|---:|
| Previous | 15,422,409 | 19,583,655 | -21.25% | 1,429,381 | 96,626 | 423,196,288 |
| New | 782,028 | 1,424,776 | -45.11% | 42,865 | 156,253 | 10,359,872 |
| Without lattice2 | 12,017,800 | 14,837,289 | -19.00% | 1,316,875 | 252,879 | 285,387,392 |
| Without parsing | 16,179,334 | 20,138,552 | -19.66% | 1,467,024 | 246,866 | 433,410,768 |
| Total | 16,204,437 | 21,008,431 | -22.87% | 1,472,246 | 252,879 | 433,556,160 |

## Execution time per batch

Times are milliseconds. A negative change means faster execution.

| Benchmark | Iterations | WebRacket | Hoot | Racket | WebRacket vs Hoot | WebRacket vs Racket | Hoot vs Racket |
|---|---:|---:|---:|---:|---:|---:|---:|
| tak | 8 | 2.080 | 11.988 | 0.479 | -82.65% | +334.18% | +2,402.71% |
| cpstak | 8 | 1.821 | 1.931 | 0.975 | -5.70% | +86.75% | +98.03% |
| scheme-c2 | 500 | 4.948 | 25.671 | 1.027 | -80.73% | +381.80% | +2,399.65% |
| scheme-i2 | 500 | 9.514 | 26.855 | 2.318 | -64.57% | +310.43% | +1,058.56% |
| lattice2 | 1 | 297.219 | 3,022.701 | 172.447 | -90.17% | +72.35% | +1,652.83% |
| mazefun | 50 | 18.779 | 70.944 | 5.570 | -73.53% | +237.15% | +1,173.69% |
| nfa | 10000 | 16.830 | 69.313 | 5.200 | -75.72% | +223.66% | +1,232.95% |
| deriv | 10000 | 1.762 | 8.973 | 0.585 | -80.36% | +201.19% | +1,433.92% |
| dderiv | 10000 | 2.191 | 14.142 | 0.661 | -84.51% | +231.48% | +2,039.49% |
| nqueens | 20 | 4.972 | 9.799 | 1.111 | -49.26% | +347.53% | +782.01% |
| earley | 1 | 4.461 | 19.830 | 1.531 | -77.51% | +191.35% | +1,195.22% |
| fft | 10 | 2.084 | 2.413 | 2.730 | -13.64% | -23.67% | -11.62% |
| graphs | 1 | 1.673 | 3.374 | 0.394 | -50.41% | +324.59% | +756.27% |
| paraffins | 10 | 6.317 | 15.023 | 1.847 | -57.95% | +242.01% | +713.37% |
| quicksort | 5 | 1.432 | 1.956 | 1.195 | -26.81% | +19.80% | +63.68% |
| mbrot | 1 | 0.439 | 0.747 | 4.635 | -41.22% | -90.53% | -83.89% |
| string-grow | 10 | 4.449 | 8.822 | 1.965 | -49.57% | +126.41% | +348.96% |
| counters | 20 | 2.194 | 16.707 | 0.825 | -86.87% | +165.92% | +1,925.07% |
| takl | 8 | 7.454 | 20.283 | 3.122 | -63.25% | +138.75% | +549.67% |
| triangle | 1 | 38.040 | 237.070 | 27.701 | -83.95% | +37.33% | +755.82% |
| lazy-sieve | 20 | 1.422 | 4.432 | 0.631 | -67.92% | +125.35% | +602.42% |
| kd-tree | 50 | 3.209 | 4.707 | 1.049 | -31.84% | +205.87% | +348.76% |
| pnpoly | 1000 | 1.971 | 2.928 | 1.889 | -32.68% | +4.33% | +54.98% |
| matmul | 5 | 0.972 | 2.933 | 0.916 | -66.87% | +6.07% | +220.15% |
| cps-fib | 4 | 1.073 | 1.025 | 0.452 | +4.68% | +137.30% | +126.70% |
| mperm | 1 | 7.685 | 7.893 | 2.188 | -2.64% | +251.24% | +260.76% |
| mergesort | 20 | 1.333 | 6.562 | 0.395 | -79.68% | +237.49% | +1,561.27% |
| simpson | 10 | 2.399 | 12.364 | 1.305 | -80.59% | +83.86% | +847.45% |
| range-query | 2 | 6.120 | 96.666 | 1.395 | -93.67% | +338.69% | +6,829.43% |
| stencil | 20 | 5.701 | 34.657 | 1.889 | -83.55% | +201.79% | +1,734.69% |
| puzzle | 5 | 4.009 | 5.035 | 1.235 | -20.38% | +224.59% | +307.66% |
| fannkuch | 1 | 6.594 | 8.859 | 2.642 | -25.57% | +149.57% | +235.30% |
| sparse-mv | 32 | 2.056 | 3.164 | 1.012 | -35.04% | +103.12% | +212.67% |
| combinators | 3 | 2.043 | 7.694 | 0.606 | -73.45% | +237.10% | +1,169.71% |
| scheduler | 1 | 1.701 | 6.345 | 0.723 | -73.19% | +135.26% | +777.59% |
| egcd | 2 | 0.995 | 2.007 | 0.390 | -50.39% | +155.25% | +414.55% |
| takr2 | 8 | 6.267 | 25.890 | 1.541 | -75.79% | +306.67% | +1,580.05% |
| scheme-c | 1 | 2.895 | 5.759 | 0.358 | -49.73% | +708.67% | +1,508.60% |
| scheme-i | 1 | 4.614 | 9.085 | 0.853 | -49.21% | +440.93% | +965.08% |
| peval | 10 | 1.554 | 4.816 | 0.340 | -67.73% | +357.11% | +1,316.62% |
| gcbench | 1 | 1.573 | 7.639 | 0.462 | -79.40% | +240.57% | +1,553.43% |
| ray | 1 | 16.650 | 48.317 | 6.549 | -65.54% | +154.23% | +637.78% |
| kanren | 1 | 1.210 | 3.367 | 0.247 | -64.07% | +389.81% | +1,263.07% |
| nboyer | 1 | 5.890 | 24.021 | 1.174 | -75.48% | +401.71% | +1,946.12% |
| parsing | 1 | 2.936 | 655.591 | 0.401 | -99.55% | +632.11% | +163,389.10% |
| dynamic | 60 | 1.846 | 9.534 | 0.711 | -80.64% | +159.58% | +1,240.99% |
| simplex | 250 | 1.059 | 1.187 | 0.405 | -10.80% | +161.37% | +193.02% |
| transducers | 80 | 2.045 | 4.401 | 0.432 | -53.54% | +373.28% | +918.71% |
| Total |  | 526.477 | 4,595.420 | 268.508 | -88.54% | +96.07% | +1,611.46% |

## Compilation and main program size

| Benchmark | WebRacket ms | Hoot ms | Racket ms | vs Hoot | WebRacket Wasm B | Hoot Wasm B | vs Hoot | Racket .zo B |
|---|---:|---:|---:|---:|---:|---:|---:|---:|
| tak | 122.739 | 1,426.776 | 7.052 | -91.40% | 15,436 | 263,683 | -94.15% | 9,302 |
| cpstak | 121.513 | 1,460.987 | 6.198 | -91.68% | 16,468 | 263,205 | -93.74% | 9,347 |
| scheme-c2 | 154.340 | 1,492.477 | 8.953 | -89.66% | 31,999 | 274,861 | -88.36% | 11,271 |
| scheme-i2 | 148.235 | 1,480.967 | 7.969 | -89.99% | 28,265 | 269,529 | -89.51% | 10,675 |
| lattice2 | 159.642 | 1,491.521 | 11.668 | -89.30% | 29,596 | 280,695 | -89.46% | 13,709 |
| mazefun | 165.135 | 1,646.651 | 12.806 | -89.97% | 32,239 | 310,369 | -89.61% | 14,879 |
| nfa | 135.143 | 1,493.423 | 7.265 | -90.95% | 19,187 | 268,320 | -92.85% | 9,424 |
| deriv | 121.673 | 1,443.323 | 7.301 | -91.57% | 19,761 | 267,448 | -92.61% | 10,617 |
| dderiv | 120.554 | 1,459.925 | 7.726 | -91.74% | 21,763 | 273,052 | -92.03% | 11,373 |
| nqueens | 134.557 | 1,441.761 | 6.912 | -90.67% | 17,974 | 264,205 | -93.20% | 9,694 |
| earley | 335.897 | 1,956.150 | 29.823 | -82.83% | 47,790 | 371,941 | -87.15% | 28,421 |
| fft | 169.908 | 1,539.246 | 12.922 | -88.96% | 24,842 | 276,533 | -91.02% | 14,915 |
| graphs | 238.887 | 1,544.959 | 17.808 | -84.54% | 79,423 | 284,243 | -72.06% | 19,214 |
| paraffins | 164.290 | 1,535.482 | 11.180 | -89.30% | 27,798 | 279,752 | -90.06% | 13,423 |
| quicksort | 129.538 | 1,449.136 | 8.226 | -91.06% | 19,422 | 267,230 | -92.73% | 10,762 |
| mbrot | 123.047 | 1,450.640 | 6.847 | -91.52% | 17,986 | 265,293 | -93.22% | 10,355 |
| string-grow | 127.803 | 1,457.377 | 6.284 | -91.23% | 16,236 | 267,617 | -93.93% | 9,316 |
| counters | 120.912 | 1,430.183 | 6.784 | -91.55% | 18,103 | 265,425 | -93.18% | 9,868 |
| takl | 116.072 | 1,438.463 | 6.648 | -91.93% | 16,237 | 264,874 | -93.87% | 9,475 |
| triangle | 133.595 | 1,437.729 | 7.292 | -90.71% | 18,623 | 266,342 | -93.01% | 10,548 |
| lazy-sieve | 130.099 | 1,424.537 | 6.881 | -90.87% | 17,389 | 266,808 | -93.48% | 9,930 |
| kd-tree | 133.432 | 1,445.612 | 7.495 | -90.77% | 18,336 | 267,909 | -93.16% | 10,568 |
| pnpoly | 130.990 | 1,493.865 | 7.486 | -91.23% | 19,712 | 268,415 | -92.66% | 10,610 |
| matmul | 135.873 | 1,468.866 | 8.737 | -90.75% | 20,472 | 271,500 | -92.46% | 11,533 |
| cps-fib | 137.944 | 1,413.738 | 7.123 | -90.24% | 16,192 | 262,763 | -93.84% | 9,260 |
| mperm | 127.758 | 1,450.975 | 8.798 | -91.20% | 19,497 | 266,286 | -92.68% | 10,121 |
| mergesort | 132.673 | 1,450.691 | 7.465 | -90.85% | 19,213 | 266,572 | -92.79% | 10,689 |
| simpson | 129.471 | 1,489.243 | 8.241 | -91.31% | 19,377 | 271,255 | -92.86% | 11,224 |
| range-query | 135.062 | 1,636.195 | 7.484 | -91.75% | 19,013 | 278,857 | -93.18% | 10,548 |
| stencil | 140.173 | 1,534.576 | 8.831 | -90.87% | 19,751 | 274,362 | -92.80% | 12,194 |
| puzzle | 155.284 | 1,531.629 | 10.623 | -89.86% | 21,873 | 281,263 | -92.22% | 13,462 |
| fannkuch | 135.158 | 1,529.890 | 8.672 | -91.17% | 18,815 | 272,684 | -93.10% | 11,778 |
| sparse-mv | 141.150 | 1,571.060 | 8.960 | -91.02% | 19,575 | 276,823 | -92.93% | 12,545 |
| combinators | 147.811 | 1,478.467 | 8.046 | -90.00% | 21,757 | 267,483 | -91.87% | 11,188 |
| scheduler | 129.246 | 1,498.794 | 6.883 | -91.38% | 17,868 | 266,936 | -93.31% | 9,956 |
| egcd | 126.216 | 1,444.353 | 6.828 | -91.26% | 16,500 | 266,605 | -93.81% | 10,079 |
| takr2 | 811.177 | 1,749.415 | 38.702 | -53.63% | 79,514 | 352,743 | -77.46% | 15,558 |
| scheme-c | 284.587 | 1,603.094 | 26.895 | -82.25% | 78,724 | 310,965 | -74.68% | 21,408 |
| scheme-i | 185.573 | 1,478.988 | 10.535 | -87.45% | 34,022 | 272,382 | -87.51% | 12,631 |
| peval | 267.362 | 1,694.057 | 13.455 | -84.22% | 109,210 | 350,672 | -68.86% | 14,929 |
| gcbench | 161.805 | 1,499.245 | 9.565 | -89.21% | 19,552 | 295,208 | -93.38% | 11,849 |
| ray | 170.243 | 1,647.992 | 13.504 | -89.67% | 27,740 | 308,850 | -91.02% | 15,460 |
| kanren | 146.042 | 1,498.422 | 10.282 | -90.25% | 26,063 | 280,567 | -90.71% | 13,327 |
| nboyer | 487.695 | 1,660.196 | 16.143 | -70.62% | 332,224 | 349,093 | -4.83% | 17,612 |
| parsing | 530.341 | 2,153.181 | 31.879 | -75.37% | 151,840 | 442,502 | -65.69% | 28,518 |
| dynamic | 171.003 | 1,540.103 | 12.759 | -88.90% | 41,796 | 283,110 | -85.24% | 14,554 |
| simplex | 131.965 | 1,515.934 | 10.697 | -91.29% | 20,968 | 278,537 | -92.47% | 12,924 |
| transducers | 124.284 | 1,439.185 | 8.038 | -91.36% | 20,276 | 268,988 | -92.46% | 10,302 |
| Total | 8,683.897 | 73,419.479 | 528.671 | -88.17% | 1,766,417 | 13,664,755 | -87.07% | 611,345 |

## Allocations per batch

| Benchmark | WebRacket objects | Hoot objects | vs Hoot | WebRacket closures | WebRacket $Args | Racket estimated bytes |
|---|---:|---:|---:|---:|---:|---:|
| tak | 0 | 0 | — | 0 | 0 | 1,184 |
| cpstak | 381,656 | 381,648 | +0.00% | 381,656 | 0 | 16,293,120 |
| scheme-c2 | 324,000 | 324,000 | +0.00% | 116,500 | 0 | 6,963,424 |
| scheme-i2 | 612,000 | 612,000 | +0.00% | 0 | 0 | 9,882,608 |
| lattice2 | 4,186,637 | 6,171,142 | -32.16% | 155,371 | 0 | 148,168,768 |
| mazefun | 1,038,150 | 964,050 | +7.69% | 6,150 | 0 | 14,485,152 |
| nfa | 30,000 | 0 | — | 30,000 | 0 | 102,512 |
| deriv | 490,000 | 490,000 | +0.00% | 0 | 0 | 7,842,784 |
| dderiv | 520,000 | 520,000 | +0.00% | 0 | 0 | 8,323,664 |
| nqueens | 199,380 | 199,360 | +0.01% | 20 | 0 | 3,199,104 |
| earley | 281,103 | 281,085 | +0.01% | 16 | 1 | 4,583,408 |
| fft | 230,470 | 573,920 | -59.84% | 10 | 0 | 9,352,144 |
| graphs | 131,822 | 68,260 | +93.12% | 55,791 | 0 | 3,143,712 |
| paraffins | 766,480 | 774,280 | -1.01% | 10,540 | 0 | 16,082,256 |
| quicksort | 15 | 10 | +50.00% | 5 | 0 | 169,568 |
| mbrot | 0 | 0 | — | 0 | 0 | 21,750,480 |
| string-grow | 1,760 | 5,970 | -70.52% | 0 | 0 | 31,486,288 |
| counters | 327,720 | 327,720 | +0.00% | 163,840 | 0 | 5,902,096 |
| takl | 0 | 0 | — | 0 | 0 | 41,872 |
| triangle | 22 | 22 | +0.00% | 1 | 0 | 187,520 |
| lazy-sieve | 233,840 | 233,840 | +0.00% | 116,900 | 0 | 5,442,400 |
| kd-tree | 76,700 | 51,150 | +49.95% | 51,150 | 0 | 1,639,328 |
| pnpoly | 0 | 180,000 | -100.00% | 0 | 0 | 2,882,496 |
| matmul | 66,275 | 353,315 | -81.24% | 15 | 0 | 5,775,840 |
| cps-fib | 229,252 | 229,248 | +0.00% | 229,252 | 0 | 7,341,104 |
| mperm | 149,918 | 149,917 | +0.00% | 2 | 0 | 2,406,368 |
| mergesort | 90,940 | 90,900 | +0.04% | 40 | 0 | 1,455,584 |
| simpson | 745,940 | 579,220 | +28.78% | 640 | 0 | 9,257,424 |
| range-query | 17,156 | 40,964 | -58.12% | 8,192 | 0 | 463,728 |
| stencil | 123,000 | 1,003,640 | -87.74% | 20,480 | 81,920 | 5,457,040 |
| puzzle | 45 | 1,285 | -96.50% | 10 | 5 | 31,824 |
| fannkuch | 9 | 40,328 | -99.98% | 1 | 0 | 10,176 |
| sparse-mv | 376,896 | 311,424 | +21.02% | 0 | 0 | 5,246,992 |
| combinators | 27 | 477,168 | -99.99% | 27 | 0 | 7,076,304 |
| scheduler | 65,602 | 65,602 | +0.00% | 65,600 | 0 | 2,101,408 |
| egcd | 0 | 0 | — | 0 | 0 | 928 |
| takr2 | 1,440 | 0 | — | 800 | 0 | 1,120 |
| scheme-c | 43,798 | 43,794 | +0.01% | 5 | 0 | 701,760 |
| scheme-i | 43,782 | 43,782 | +0.00% | 0 | 0 | 705,488 |
| peval | 132,880 | 70,580 | +88.27% | 10,540 | 14,700 | 1,340,176 |
| gcbench | 285,986 | 285,984 | +0.00% | 0 | 0 | 6,898,320 |
| ray | 3,217,708 | 3,638,047 | -11.55% | 5,827 | 0 | 48,998,816 |
| kanren | 54,968 | 51,710 | +6.30% | 35,823 | 0 | 1,307,648 |
| nboyer | 254,577 | 254,577 | +0.00% | 0 | 0 | 4,085,344 |
| parsing | 25,103 | 869,879 | -97.11% | 5,222 | 6,013 | 145,392 |
| dynamic | 187,260 | 132,480 | +41.35% | 60 | 27,360 | 2,858,496 |
| simplex | 135,000 | 115,250 | +17.14% | 0 | 0 | 1,945,072 |
| transducers | 125,120 | 880 | +14118.18% | 1,760 | 122,880 | 17,920 |
| Total | 16,204,437 | 21,008,431 | -22.87% | 1,472,246 | 252,879 | 433,556,160 |

## Method

Each engine ran the same Scheme kernels and iteration counts in three fresh processes. Process order rotated across rounds. All five batch results per process were checked against native Racket. Times use the median of batches 3–5 pooled across processes. Setup, startup, Wasm compilation by V8 and output formatting are outside the execution interval.

Compilation uses three warm builds. WebRacket shares a cached split runtime, Hoot compiles whole programs, and native Racket compiles racket/base modules to .zo files. Sizes exclude installed engines and JS loaders. Native .zo files depend on the installed Racket runtime.

Separate probes count Wasm GC array and struct constructions, including support modules and excluding the WebRacket opening clock box. Counts use steady batches after lazy metadata and symbol initialization. Racket uses the median of the final three deltas from (current-memory-use 'cumulative). The byte estimates include measurement overhead. They cannot be compared directly to object counts.
