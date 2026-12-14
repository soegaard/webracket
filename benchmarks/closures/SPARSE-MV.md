# Deferred work on unboxed vector reductions

The following measurements come from temporary compiler prototypes based on
`92c9fab2d` and the 53 active workloads through `primes`, excluding `parsing`.
The compiler does not yet include these changes. Recheck the baseline before
implementing them.

## Opportunity

The [inner loop](kernels/sparse-mv.sch) starts at a row offset, reads
`weights[i]` and `input[columns[i]]`, then stores its sum in an output vector.
The scalar path in [numeric-loops.rkt](../../pkgs/webracket-lib/compiler/private/numeric-loops.rkt)
excludes vector loops. The dot-product path in
[vector-loops.rkt](../../pkgs/webracket-lib/compiler/private/vector-loops.rkt)
recognizes affine streams. An indirect column lookup falls outside that model.

Each batch visits 16,384 rows with 139,264 nonzero entries. The accumulator
seeds, products and updated sums allocate 16,384 + 139,264 + 139,264 flonums.
Retaining one result per row saves 278,528 boxes (73.93% of 376,768).
Input initialization accounts for another 49,088 boxes and verification for
32,768. Those require separate optimizations.

| Incremental prototype | Flonums | Program bytes | Median batch | Time change |
| --- | ---: | ---: | ---: | ---: |
| Baseline | 376,768 | 19,575 | 2.256 ms | — |
| Unboxed sum | 237,504 | 19,652 | 2.232 ms | −1.07% |
| Also unbox the product | 98,240 | 19,671 | 2.275 ms | +0.82% |
| Also guard the vector interval | 98,240 | 20,004 | 1.681 ms | −25.49% |

The final variant won 23 of 24 rotated rounds in fresh Node processes.
Each process contributed the median of the final three of five batches.
The first two variants retained three checked reads per element. Allocation
savings alone did not predict execution time.

## Implementation plan

1. Reuse the numeric scan to flag literal flonum seeds and additions. Index
   local reads and writes once. Recognize private accumulators in nested
   loops with one update and one exit consumer. Keep the sum in a fresh
   Wasm f64 local and box it once on exit. Bound candidate count and
   region size to keep analysis linear.
2. Keep a single-use product feeding the update unboxed. Preserve evaluation
   order and distinct f64.mul and f64.add operations. On a type miss reuse
   the evaluated operands and resume generic arithmetic with the saved sum.
3. Extend the vector pass to invariant nonzero starts and indirect reads.
   Check the fixnum interval, plain vector types and both sequential bounds
   once per row. Keep the indirect index tag, bounds and flonum checks in
   the loop. On failure resume at the first unconsumed index with a boxed
   partial sum. Only repeat proven pure reads. Preserve the original empty
   interval and output store behavior.

Reject ambiguous control flow, observable identity, escaping state,
unproven aliases and effects. Test empty and repeated rows, nonzero offsets,
signed zero, NaN, mixed exact and complex operands, late invalid indices,
duplicate uses and observable visit counts. Rerun the full suite and
`test-basics` before shipping.

## Costs and follow-ups

Across the 53 workloads, only `sparse-mv` changed in the final variant.
Flonums fell from 1,013,070 to 734,542 (−27.49%), total objects from
12,402,098 to 12,123,570 (−2.25%) and program bytes grew from 1,712,024
to 1,712,453 (+0.025%). The shared runtime was identical. Warm build
totals grew from 9.301 to 9.410 seconds (+1.17%), with individual round
changes from −4.31% to +12.10%. Isolated pass replays took 4.412 vs
4.672 ms per suite. Measure end-to-end compile time again.

An alternative allowing an unchanged sum on one branch saved 4,608
additional boxes in `ray` with no clear speedup. Defer that extension.
Two coupled mutable FFT twiddle values account for 20,660 boxes and need
a separate proof for mutation and nested uses.
