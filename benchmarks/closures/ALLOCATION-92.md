# Deferred allocation optimizations for the 92-program suite

Start with [paraffins](kernels/paraffins.sch). Its caller needs only the
lengths of two lists. A guarded Wasm prototype removed 746,820 of its
766,480 allocations (97.44%) and reduced sustained time from 3.962 to
1.585 ms (60.01%). The third stage is an independent allocation tradeoff.

## Baseline and potential savings

At `68e0ecfa6`, one steady batch of each of the 92 workloads allocated
17,490,261 Wasm objects, including 7,907,768 pairs and 4,401,950 flonums.
Counts exclude startup, first-use metadata and the opening clock flonum.
These experiments changed temporary Wasm copies. The compiler still needs
to prove eligibility. Recheck the baseline before implementing the plan.

| Stage | Additional objects saved | Suite share | Objects remaining | Additional program bytes |
| --- | ---: | ---: | ---: | ---: |
| 1. Skip unobserved vector payloads | 497,880 | 2.85% | 16,992,381 | +742 |
| 2. Count the list cells directly | 248,940 | 1.42% | 16,743,441 | +52 |
| 3. Pass array-backed captures to single-list `map` | 311,850 | 1.78% | 16,431,591 | +978 |
| **Combined** | **1,058,670** | **6.05%** | **16,431,591** | **+1,772** |

The first two rows are incremental changes to the same producers. Three
programs change in total. Application Wasm grows from 3,453,899 to
3,455,671 bytes (+0.0513%). The shared core and reader stay unchanged.

## 1. Find list elements whose values are never observed

Follow `length` demands through known calls and constant projections of
fresh, unaliased result containers. In `paraffins`, `nb` reads two fields
of the vector returned by `gen`. Both go straight to `length`. Only the
final result lists qualify. The search reads the radical and partition lists.

Skip constructing the 248,940 unused vectors and their backing arrays.
Keep all element and tail computations, including `car` checks, in their
original order. Preserve effects, exceptions and value-count checks.
Reject observable identity, mutation, escaping aliases, unknown consumers
and continuation re-entry. Base eligibility on uses of values, independent
of benchmark names, tags and inputs.

## 2. Count instead of constructing the result lists

Prove that every path starts with an empty list and either forwards the
accumulator or extends it with a fresh pair. Reject shared or improper tails.
Use zero for the empty seed and a checked increment for each successful
`cons`. Prove the count fits the runtime's length representation or retain
a fallback. Preserve the order of effects and never repeat a traversal.

The guarded trial passed a mode argument through private workers. Public
and indirect callers could still obtain lists through the old signatures.
Forcing that path restored both the original answer and allocation count.
Keeping both behaviors cost 794 bytes in total. Replacing the producers
unconditionally saved 36 bytes but would break callers that need lists.

## 3. Specialize fresh callbacks with a capture array

Require the actual single-list `map` primitive and a fresh unary callback
whose only closure accesses read captures. Evaluate captures once before
the list argument, preserve shared mutable boxes and move the callback body
once. Retain a forwarding entry for ordinary callers. Preserve list
validation, traversal order, single-value checks, result pairs, error names,
debugging and reflection. Reject self-observation, identity tests and escapes.
Keep the three-capture limit for ordinary inline closures.

| Workload | Captures | Closures and arrays saved | Sustained time change | Wasm growth |
| --- | ---: | ---: | ---: | ---: |
| [lattice2](kernels/lattice2.sch) | 8 | 310,714 | +0.05% | +525 B |
| [conform](kernels/conform.sch) | 5 | 1,136 | +1.39% | +453 B |

Defer the broader `map` and `for-each` variant. It saved 394,674 objects
across 13 programs, including the savings above, and added 7,117 bytes.
Even with one copy of each callback body, [traverse](kernels/traverse.sch)
lost 51,150 closures but took 24.76% longer in sustained execution.

## Compilation cost and verification

Collect candidates during the existing [direct-call walk](../../pkgs/webracket-lib/compiler/runtime-wasm/direct-arguments.rkt).
Index local uses once. Propagate a bounded set of demands with a worklist,
cap projection depth and width, and stop on conflicting or unknown uses.
Avoid enumerating caller paths or cloning a recursive group per caller.

A temporary compiler hook measured 13.26 ms for candidate discovery and
indexing across all 92 programs (0.19% of a 7.00 s warm build). The 18
candidate programs accounted for 2.52 ms. Scanning the separately built
reader provider cost another 13.95 ms. Full proof and emission costs remain
unmeasured.

Test both modes, empty inputs, observable heads, sharing, effects, exceptions,
wrong value counts, escaping callbacks and shared mutable captures. Rerun
[the full suite](README.md#running-the-suite) and `test-basics`. Compare
cold and interleaved warm builds, Wasm size, allocation sites and short,
cumulative and sustained execution times. The trials used fresh Node
processes, checked all 36 answers and measured sustained time on batches
25–36. Only affected programs were timed.

## Further leads

The following site counts are excluded from the savings estimate. Establish
which objects escape before attempting to remove them.

| Workload | Candidate objects | Question |
| --- | ---: | --- |
| nucleic | 1,129,670 | Which `$chain-box` flonums can stay unboxed through record and vector stores? |
| binarytrees | 265,566 | Can fixed-size nodes avoid separate backing arrays while retaining vector behavior? |
| spectralnorm | 163,800 | Can procedure results reach arithmetic consumers unboxed? |
| lazy-sieve | 106,100 | Which closures outlive their immediate consumers? |
| counters | 81,920 | Can two escaping procedures share mutable state without a separate box? |

Keep complex-number work in `mbrot-z` deferred. The prefix in `browse`
is reused on backtracking and cannot be reversed destructively.
