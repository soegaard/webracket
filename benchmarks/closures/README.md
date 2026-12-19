# Closure benchmarks

These 104 active programs exercise closure allocation, calling conventions,
multiple values, recursive helpers, symbolic dispatch, strings and numeric loops. Use them
alongside the broader primitive checks in
`test/test-basics.rkt`.

The [deferred allocation plan](ALLOCATION-92.md) records the 92-program
profile, experiments on lists used only for their lengths, and the tradeoffs
of passing callback captures directly to `map`.

## Running the suite

Run from the repository root with a selected Racket installation, Python 3.9+
as `python3`, Node with Wasm GC and tail calls, and `wasm-tools` on PATH.

```sh
CLOSURE_CASES=all python3 tools/verify-separate.py tests --racket '/Applications/Racket v9.3.0.2/bin/racket' benchmarks/closures/run.rkt
```

Set `CLOSURE_CASES` to a group or a space-separated list of workload names
such as `CLOSURE_CASES='cpstak graphs kd-tree'`.

### Reusing the other five compilers

The full `CLOSURE_CASES=all` command above benchmarks only WebRacket.
Racket still evaluates the reference answers during preparation. The
runner writes a WebRacket JSON receipt and a sibling `build-…-six-way/index.html`
under `local/closure-benchmarks/`. The comparison reuses the five other
compilers' samples and coverage from [the saved run](six-way-104/index.html).
The page identifies both measurement dates. Treat small differences across
sessions cautiously. Use paired runs to evaluate compiler changes.

Click a program name to exclude it from the table, totals, warmup selector
and CSV export. Click its name in the excluded list to bring it back, or
choose **Restore all**. **Warmup** opens that program's batch chart.
The raw download always includes the full run.

The [manifest](six-way-104/cache.json) pins the original samples, CPU,
adapter sources and each generated program with its iterations, batch
count, settings and expected answers. The runner also compares the OS,
architecture, Node and Racket versions. A mismatch skips the comparison
and preserves the WebRacket receipt. The reference compiler versions are
fixed at measurement time. The runner never invokes those toolchains to
check for upgrades.

To refresh after changing hardware, workloads or toolchains, use the
six-compiler procedure below in a fresh directory. Its report step writes
`cache.json` alongside `index.html`. Set `CLOSURE_REFERENCE` to that
directory's absolute path for subsequent runs. To rebuild the comparison
from an existing WebRacket receipt without running any benchmarks, use
`python3 -B benchmarks/closures/cached_comparison.py /path/to/build-….json`.

| Selection | Workloads |
| --- | --- |
| `all` | All 104 active workloads |
| `racket3` | Six Racket representation workloads from nbody-struct through hash-iterate |
| `active98` | Previous active set through strcat, excluding parsing |
| `racket2` | Six Racket workloads from fibo through strcat |
| `active92` | Previous active set through takr, excluding parsing |
| `racket` | Six Racket workloads from ary through takr |
| `active86` | Previous active set through read1, excluding parsing |
| `reader-search` | Three workloads from nucleic through read1 |
| `active83` | Previous active set through tail, excluding parsing |
| `numbers-io` | Six workloads from pi through tail |
| `active77` | Previous active set through pidigits, excluding parsing |
| `representations` | Six workloads from sboyer through pidigits |
| `active71` | Previous active set through nbody, excluding parsing |
| `shootout` | Six workloads from binarytrees through nbody |
| `active65` | Previous active set through nestedloop, excluding parsing |
| `classic` | Six workloads from browse through nestedloop |
| `active59` | Previous active set through mbrot-z, excluding parsing |
| `contrast` | Six workloads from ack through mbrot-z |
| `active53` | Previous active set through primes, excluding parsing |
| `first54` | First 54 workloads from tak through primes |
| `parsing` | Opt-in indexed string parser |
| `numeric` | Six workloads from fib through primes |
| `first48` | First 48 workloads from tak through transducers |
| `r7rs` | 50 active R7RS benchmark families, including local adaptations |
| `language` | Five active workloads from kanren through transducers |
| `first42` | First 42 workloads from tak through ray |
| `advanced` | Six workloads from takr2 through ray |
| `first36` | First 36 workloads from tak through egcd |
| `diverse` | Six workloads from puzzle through egcd |
| `first30` | First 30 workloads from tak through stencil |
| `mixed` | Six workloads from cps-fib through stencil |
| `first24` | First 24 workloads from tak through matmul |
| `extended` | Six workloads from takl through matmul |
| `first18` | First 18 workloads from tak through counters |
| `extra` | Six workloads from graphs through counters |
| unset | Twelve workloads in the published Hoot comparison |
| `original` | First seven workloads from tak through nfa |

The WebRacket runners compile each selection in one trusted expansion batch.
Warmup and timed builds share the language declarations. Each program still
gets a new namespace and its own macro state. The compiler checks the loaded
source and bytecode files before reuse. Restart the batch after changing the
installation, collection layout or loader policy. The benchmark includes
these checks in compilation time and excludes the initial warmup.

The test log prints the reference results and the path of a JSON receipt under
`local/closure-benchmarks/`. The runner removes its generated sources, caches
and Wasm modules on exit. It leaves the verification tool's shared host cache
alone. [Baseline measurements](BASELINE.md) cover the original seven programs.
The [30-workload Hoot comparison](HOOT-30.md) covers `first30`.
The [earlier Hoot comparison](HOOT.md) reports the original seven, the five
additions and all twelve separately.
The [calling convention experiments](EXPERIMENTS.md) compare binary
dispatch with a separate extension to direct calls.

## Comparing two WebRacket revisions

The paired runner exports two Git commits to fresh sibling directories.
Set `WEBRACKET_BASELINE` to a revision and optionally set
`WEBRACKET_CANDIDATE` (defaults to `HEAD`). Commit candidate changes first.
Both revisions need the same benchmark runner API. The current runner
prepares the benchmark inputs once. Both compilers use their own expansion
batch and cache directories, and neither scans the working checkout for
provider cache keys. Run from the repository root with Node on PATH.

```sh
WEBRACKET_BASELINE=HEAD~1 CLOSURE_CASES=all python3 tools/verify-separate.py tests --racket '/Applications/Racket v9.3.0.2/bin/racket' benchmarks/closures/paired.rkt
```

Read the `Paired builds in` line in the test's stdout log and use that
directory for `work` below. The builds and caches stay there until you
remove them. Keep the two timed phases free of competing benchmark runs.

```sh
work=local/closure-benchmarks/paired-REPLACE_WITH_RUN_ID
python3 -B benchmarks/closures/paired.py "$work"
```

The runner removes its source trees after the build. `builds.json` records
the resolved commits and the initial and repeat pairs of cumulative Racket
allocation bytes (`allocations` and `repeat_allocations`) alongside times.
These measure the compiler process, excluding external tools.

Open `$work/index.html`. The same directory contains `comparison.csv`,
`summary.json` and `samples.json`. Use `paired.py "$work" --render` to
regenerate the report from the saved samples without compiling or timing.
Run `python3 -B benchmarks/closures/test_paired.py` to test the methodology.

- Start with four pairs, reversing compiler or process order every other
  round. Each fresh Node process runs 36 batches with checked answers.
- Recheck any timing whose initial increase exceeds 3% before rounding.
  Use 16 fresh build pairs for slow compilations. A flag for short,
  first-five, sustained or V8 time triggers 16 fresh process pairs. Only
  the flagged metrics are tested for confirmation. Suite totals always
  use the initial screen, including workloads later rechecked.
- Display pointwise 95% paired bootstrap intervals for percent changes.
  The initial interval enumerates all 256 draws of four pairs and is
  exploratory. For confirmation, resample eight consecutive two-pair blocks
  with replacement 4,096 times. This preserves arm order balance. Resample
  whole processes, never individual batches. For totals resample whole rounds.
- Mark a regression in red only if the independent repeat interval is
  positive and a one-sided paired sign test (process medians, ties omitted)
  passes at 5% after Holm correction across all flagged timings. Gray means
  inconclusive, including positive estimates lacking that evidence. Green
  timing estimates are descriptive, without a separate confirmation test.
  Wasm sizes and allocation counts are exact for the measured artifacts.

## Six compilers including Gambit via Emscripten

The [latest six-compiler report](six-way-104/latest/index.html) covers all
104 programs at WebRacket `1f7e56863` (December 19, 2026). It reuses the
other five compilers’ measurements from the [December 18 reference run](six-way-104/index.html).
See the [measurements](six-way-104/latest/comparison.csv) and
[coverage](six-way-104/latest/coverage.csv). The report contains the raw samples.
Select **Wasm only** to compare WebRacket, Hoot, Bigloo and Gambit. Select a
baseline and click the percentage heading to sort. The number of programs
included in each total follows the selection and available measurements.

Use the five-compiler procedure below through its probe step. Then add
Gambit from a natively built sibling checkout. Follow Gambit's
`doc/emscripten-node.md` and put its matching native `gsc`, Emscripten
and Node on PATH. This run used Gambit `v4.9.8-78-ga4868f66`,
Emscripten 4.0.1 and Node 26.3.1. The guide's example uses an unoptimized
build. For this comparison compile the runtime and generated C with
`-O2` and disable computed labels for the Wasm backend. Use the same
settings for every program. The static runtime is built once.

```sh
SRC="$(cd ../gambit && pwd)"
RT="$DIR/runtime"
mkdir "$RT"
git -C "$SRC" archive HEAD | tar -xf - -C "$RT"
(
  set -e
  cd "$RT"
  ac_cv_func_mmap=no ac_cv_func_getrusage=no emconfigure ./configure \
    --host=wasm32-unknown-emscripten --disable-shared --disable-pic \
    --disable-multiple-vms --disable-multiple-threaded-vms \
    --disable-thread-system --enable-c-opt=-O2 --enable-c-opt-rts=-O2 \
    AR=emar RANLIB=emranlib
  cp "$SRC"/lib/_*.c lib/
  cp "$SRC/include/stamp.h" include/
  touch lib/_gambit.c
  emmake make -C lib -j4 'FLAGS_OPT=-O2 -D___NOT_SUPPORT_LABEL_VALUES' \
    'FLAGS_OPT_RTS=-O2 -D___NOT_SUPPORT_LABEL_VALUES' libgambit.a
)
export GAMBIT_WORK="$DIR/gambit"
python3 tools/verify-separate.py tests --racket "$R" "$B/gambit.rkt"
python3 -B "$B/gambit.py" build "$GAMBIT_WORK" "$RT"
python3 -B "$B/gambit.py" time "$GAMBIT_WORK" "$RT"
python3 -B "$B/gambit.py" probe "$GAMBIT_WORK" "$RT"
python3 -B "$B/five.py" report "$FIVE_WORK" --three "$THREE/samples.json" --gambit "$GAMBIT_WORK"
```

The published run overlapped some work across groups. Use `--concurrent`
on the report step to record this when running groups concurrently.
The Gambit adapter uses checked operations, native records, tables and
`f64vector`. It copies tables for persistent hash updates. The adapter
retains the workload generator's original scope and iterations. Each run
checks the entire answer sequence. A failed build or timing check makes a program unavailable.
A failed allocation probe affects only allocation coverage. Use a fresh directory after changing the toolchain
or driver. To retry individual failures, append the program names to the
build, time and probe commands.

Gambit build time includes launching `gsc -c`, `gsc -link`, compiling both
C files and linking with `emcc -O1`. Every binary includes its own runtime.
The Node launcher measures synchronous Wasm compilation separately. Each
batch is timed inside the initialized instance. A separate process samples
Gambit's heap counter with `##get-bytes-allocated!` and a larger minimum
heap (`-:m131072`) to reduce collection effects. Timings use default heap
settings. Reject negative counters and negative batch differences. The
counter reflects changes in occupied storage and includes both copying
spaces for movable data, stack usage and still objects. It can decrease
across a collection. The byte figures are runtime estimates. They should
be interpreted separately from Wasm GC constructor counts.

## Comparing WebRacket, Hoot, Bigloo Wasm, Racket CS and Chez Scheme

The [interactive five-compiler report](five-way-104/index.html) opens on
the six `racket3` programs measured at `2b16c2fb7`.
See the [six-program measurements](five-way-104/racket3.csv) and
[coverage](five-way-104/racket3-coverage.csv). All five compilers ran
`nbody-struct`, `hash-remove` and `hash-iterate`. Select fewer compilers
to include more programs in the totals.

Use **Benchmark run** to switch to the earlier 104-program suite at
`712f9485d`, with its own [measurements](five-way-104/comparison.csv)
and [coverage](five-way-104/coverage.csv). Each view uses the selected
run's measurements and shared module sizes throughout.

Use the same selection and checkout for both runs. The first runner measures
WebRacket, Hoot and compiled Racket. The second emits Chez and Bigloo inputs
from the same `prepare!` bindings, iteration counts and Racket answers. It
keeps the existing scope distinction between `takr` and `takr2`.

In addition to the three-way dependencies below, put Chez Scheme (`scheme`)
and a Wasm-enabled Bigloo (`bigloo -wasm`) on PATH. The tested versions
were Chez 10.2.0-pre-release.2 and Bigloo 5.0.0. Bigloo needs its Wasm
assembler, generated Node launcher and installed runtime. Use a fresh
work directory under `local/`. Allow extra time for Hoot on `lattice2`.

```sh
export CLOSURE_CASES=all
R='/Applications/Racket v9.3.0.2/bin/racket'
B=benchmarks/closures
mkdir -p local/closure-benchmarks
DIR="$(mktemp -d local/closure-benchmarks/five-XXXXXXXX)"
export FIVE_WORK="$DIR/work"
python3 tools/verify-separate.py tests --timeout 3600 --racket "$R" "$B/compare.rkt"
# Set THREE to the directory printed as "Comparison output" in the stdout receipt.
python3 tools/verify-separate.py tests --racket "$R" "$B/five.rkt"
python3 -B "$B/five.py" build "$FIVE_WORK"
python3 -B "$B/five.py" time "$FIVE_WORK"
python3 -B "$B/five.py" probe "$FIVE_WORK"
python3 -B "$B/five.py" report "$FIVE_WORK" --three "$THREE/samples.json"
```

Set `CLOSURE_CASES=racket3` to measure just the latest six programs.
To include a second view, pass `--archive /path/to/samples.json` to the
report step using the five-way **Raw samples** export from an earlier run.
Open `$DIR/results/index.html`. The standalone page embeds all timings.
Select the compilers, a baseline and a measurement. The totals use the
intersection of supported programs for the active selection and filter.
Each row groups the bars in compiler order and labels them with the
measured value divided by the baseline. For example, 1.52× means 52% more
elapsed time, space or allocations. For timing metrics, **Speed change**
switches both the bars and factors to baseline time divided by measured
time. Percentages always show 100 × (factor − 1).
The time overview also gives each shared program equal weight via the
geometric mean of the ratios.
Select any program name to inspect its 36-batch warmup profile.
`comparison.csv` includes pairwise totals against WebRacket and a
five-way total. `coverage.csv` lists unavailable combinations.

The Bigloo runner invokes `bigloo -wasm -O3` three times per program.
Its CLI timing includes startup and external tools. The other systems
measure loaded compilers. Bigloo build failures and 45-second build
timeouts are recorded in `builds.json`. Check the diagnostics when changing
versions. A wrong answer or missing clock samples stop the measurement.
All timed runs use ordinary binaries. Separate runs count Wasm GC
constructors in both Bigloo modules and cumulative allocated bytes in
Chez. The native byte estimates and Wasm object counts have separate
views. Program sizes exclude the host executable. Deployed Wasm sizes
include the shared modules once.

## Four-way comparison with sustained execution

Open the [interactive report](four-way-86/index.html) locally to compare
WebRacket, Hoot, Racket CS and Chez Scheme across the original `active86` selection. Choose
two or more compilers and a baseline. **Time change** compares batches 3–5
and 25–36 from the same processes. **Warmup across 36 batches** plots the
timings for a group or a single program.

See the [results CSV](four-way-86/comparison.csv) and
[measurement and reproduction notes](four-way-86/README.md).

## Comparing WebRacket, Hoot and native Racket

The [54-workload comparison](THREE-WAY-54.md) and [CSV](three-way-54.csv)
cover `first54`. The [48-workload comparison](THREE-WAY-48.md) and
[CSV](three-way-48.csv) cover `first48`. The [42-workload Hoot comparison](HOOT-42.md) covers `first42`. To reproduce the
earlier [three-way measurements](THREE-WAY.md), select `first36`.
Run the comparison from the repository root.

```sh
CLOSURE_CASES=all python3 tools/verify-separate.py tests --racket '/Applications/Racket v9.3.0.2/bin/racket' benchmarks/closures/compare.rkt
```

The same selection options apply here. For a quick check, set
`CLOSURE_CASES='tak scheduler egcd'`. The ordinary WebRacket runner has no
Hoot dependency. The comparison runner uses the repository-local
`.local-tools/guile-hoot` and
`.local-tools/hoot-0.10.0/share/guile-hoot/0.10.0` by default. To use another
installation, set `GUILE_HOOT` to a Guile executable or wrapper with the
Hoot modules on its load paths, and `HOOT_RUNTIME` to the corresponding
directory containing `reflect-js` and `reflect-wasm`. The driver has been
tested with Hoot 0.10.0 and Guile 3.0.11.

The log gives a fresh directory under `local/closure-benchmarks/`. Open
`index.html` to filter and sort the three-way measurements. Open
`web-vs-hoot.html` for the two-engine view, initially sorted by WebRacket's
percentage speed advantage over Hoot. Click **% faster** to reverse the
order or **Swap engines** to use WebRacket as the baseline. For fixed work,
twice the speed means 100% faster and 50% less elapsed time.
The same directory holds
`results.md`, `comparison.csv` and the raw `samples.json`. The CSV prefixes
`web`, `hoot` and `native` refer to WebRacket, Hoot and the selected Racket.
Percentages use the named reference as denominator. Negative changes mean
less time, fewer bytes or fewer allocations. The CSV leaves the percentage
blank when Hoot allocated zero objects. The `standalone_bytes` total includes
one copy of the support modules per program. The `shared_bytes` total
includes one copy for the entire selection.

The full report compares the previous 98 active workloads with the six
`racket3` additions. Select `active98` for the 92 + 6 split,
`active92` for the 86 + 6 split, `active86` for the 83 + 3 split,
`active83` for the 77 + 6 split,
`active77` for the 71 + 6 split,
`active71` for the 65 + 6 split,
`active65` for the 59 + 6 split,
`active59` for the 53 + 6 split or
`active53` for the 47 + 6 split.
Selecting `first54` or `first48` preserves the earlier split between
the previous workloads and the six additions. The report also
recomputes totals without `lattice2` and
without `parsing` when selected, one at a time. These groups overlap. The CSV puts
their summaries after the individual workloads, with `Total` last.
Use the rows with a nonempty `iterations` field for custom aggregations.
The geometric mean of reference time divided by WebRacket time weights
every workload equally. A value above 1× favors WebRacket.

Each compiler performs a warmup and three measured builds. WebRacket also
warms the reader provider when needed. WebRacket shares
a cached split runtime, Hoot compiles whole Scheme programs and the selected
Racket compiles ordinary `racket/base` modules to `.zo` files. The native
runner uses `racket -t <name>.zo` in a fresh process. The timer starts
inside the precompiled module after input setup. The runner rotates engine order
across three rounds and checks all 36 answers per process. The short and
sustained measurements pool batches 3–5 and 25–36 respectively. Cumulative
time is the median of the three sums over batches 1–5. The totals
sum workload medians, so long-running workloads have more influence.

Allocation probes run separately. The Wasm counts measure GC objects, while
Racket reports estimated bytes allocated via `(current-memory-use 'cumulative)`.
These units are not interchangeable. The byte estimate includes measurement
overhead and may vary across batches. File sizes exclude installed engines.

## Workloads

| Workload | Iterations per batch | What runs inside the clock |
| --- | ---: | --- |
| tak | 8 | Direct Takeuchi recursion on (18, 12, 6), returning 7 |
| cpstak | 8 | The same computation using unary continuation closures |
| scheme-c2 | 500 | Compile a Y-combinator countdown to closures and execute it |
| scheme-i2 | 500 | Interpret the same countdown using vectors for guest closures |
| lattice2 | 1 | Enumerate order-preserving maps, returning 120549 |
| mazefun | 50 | Generate a deterministic 11×11 maze using folds and callbacks |
| nfa | 10,000 | Run local recursive states over 133 copies of a followed by bc |
| deriv | 10,000 | Symbolically differentiate a polynomial using conditional dispatch |
| dderiv | 10,000 | Differentiate the same polynomial using a table of procedures |
| nqueens | 20 | Count all 92 solutions of the eight queens problem |
| earley | 1 | Construct a parser and enumerate all 4,862 parse trees for ten tokens |
| fft | 10 | Allocate two vectors, transform a shifted impulse of length 1,024 and check five complex bins |

The countdown depth is 100. Its recursive call is under addition, so increasing
the depth also increases the Wasm stack requirement. Each batch repeats the
work from scratch. The host checks the last answer of every batch against
Racket, including the complete maze. Definitions, NFA input construction,
the derivative dispatch table setup, formatting and printing are outside
the clock. Batch-loop overhead is included.

### Additional workloads

| Workload | Iterations per batch | What runs inside the clock |
| --- | ---: | --- |
| graphs | 1 | Enumerate 596 rooted directed graphs on five vertices with out-degree at most two, using callbacks and permutation trees |
| paraffins | 10 | Generate and count 24,894 isomers for 17 carbon atoms using nested recursive helpers, lists and vectors |
| quicksort | 5 | Shuffle 4,096 distinct keys deterministically, sort with a first-class comparator and check every position |
| mbrot | 1 | Compute a 75×75 Mandelbrot grid and sum all escape counts (166,564), without allocating a pixel buffer |
| string-grow | 10 | Double and rotate a string 13 times, then check length 131,062 and both ends |
| counters | 20 | Store 4,096 pairs of escaping closures, update their shared mutable bindings and check the sum of the reads (16,777,216) |

### Extended workloads

| Workload | Iterations per batch | What runs inside the clock |
| --- | ---: | --- |
| takl | 8 | Repeat the tak computation with lists of lengths 18, 12 and 6. Compare lengths by walking tails and return the full seven-element suffix |
| triangle | 1 | Search triangular peg solitaire after the fixed opening jump from hole 12 over 8 into 5. Restore the board after each move and count wins by final hole |
| lazy-sieve | 20 | Force a stream of integers through successive prime filters using zero-argument thunks. Return the 100th prime (541) and the sum of the first 100 primes (24,133) |
| kd-tree | 50 | Build a tree of ternary procedures and query every cell of an 8×8×8 cube. Each of the 511 internal closures captures an axis, pivot and two children |
| pnpoly | 1,000 | Classify 12 points against a 20-edge polygon by crossing parity. Check all classifications with a 12-bit mask (2,730) |
| matmul | 5 | Fill two dense 32×32 flonum matrices through callbacks, multiply them using strided column reads and check every output against a closed form |

The input lists for takl and coordinate vectors for pnpoly are prepared before
timing. Triangle starts each search with a fresh board and records all 775
solutions at hole 13. Lazy-sieve uses non-memoized tails, each forced once.
The kd-tree checks the row-major index returned for each point. Matmul uses
`A[i,k] = (i-k)/8` and `B[k,j] = (k+j)/4`, so every product and partial sum
is exactly representable in binary64.

### Mixed workloads

| Workload | Iterations per batch | What runs inside the clock |
| --- | ---: | --- |
| cps-fib | 4 | Compute Fibonacci(22) = 17,711 with explicit unary continuations for the second recursive call and the addition |
| mperm | 1 | Generate all 40,320 permutations of 1 through 8 by reversing prefixes. Retain the lists with shared tails, then traverse them in reverse generation order |
| mergesort | 20 | Sort 512 records by 32 repeating keys through a comparator. Check every key and the original position of each tied record |
| simpson | 10 | Integrate 64 quadratic functions on [0,1] with 128 subintervals each. Check the weighted sums against the exact integrals |
| range-query | 2 | Build 4,096 predicates for ordered pairs of rectangle corners on an 8×8 grid. Check the number of rectangles containing each of the 64 points |
| stencil | 20 | Build 1,024 five-point filters and apply four passes to a 32×32 grid with a zero border. Check the final grid in row-major order |

Mergesort reuses immutable input records prepared before the clock. Each sort
has its own cursor. Mperm and stencil fold their outputs with
`h = (31h + value) mod 65521`, starting at zero. The expected digests are
31,893 and 30,496 respectively.

The last three workloads store procedures in vectors and call them indirectly.
Simpson captures three coefficients per unary function, range-query captures
four bounds per binary predicate, and stencil captures five weights per
five-argument filter. Their per-batch call counts are 82,560, 524,288 and
81,920. Use `CLOSURE_CASES='simpson range-query stencil'` to inspect these
cases together. The workloads do different amounts of work, so compare
each against its own baseline when evaluating representation changes.

### Search, sparse arithmetic and control flow

Select these six workloads with `CLOSURE_CASES=diverse`.

| Workload | Iterations per batch | What runs inside the clock |
| --- | ---: | --- |
| puzzle | 5 | Pack 18 pieces into a 5×5×5 cube with 13 orientations. Undo failed placements and check that the first solution takes 2,005 search nodes |
| fannkuch | 1 | Enumerate all 40,320 permutations of eight elements in place. Check the alternating flip checksum (1,616) and maximum flip count (22) |
| sparse-mv | 32 | Apply a captured sparse matrix with 4,352 nonzeros to a ramp. Check each of 512 rows against a closed form |
| combinators | 3 | Compose character parsers with sequencing, choice and repetition. Count the eight complete matches of `(ab\|ac)*d` among all 16,384 seven-letter words over `abcd` |
| scheduler | 1 | Dispatch 64 zero-argument tasks for 1,024 rounds. Each call replaces its slot with a fresh closure carrying the next state. Check the ordered digest (21,518) |
| egcd | 2 | Compute extended gcds of 30,030 with 1 through 4,096. Return three values per recursion level, check Bézout's identity and divisibility, and sum the gcds (113,252) |

Puzzle builds its shape table before timing and starts each search with a
fresh board and stock. The first piece is fixed. The search count includes
the completed board. Fannkuch reuses a single scratch vector for all flips.
Sparse-mv stores 32 lower triangular blocks in compressed sparse row format
before timing. The input and output vectors are fresh for each product.
All weights are multiples of one half, so the checks are exact in binary64.

Combinators builds the input corpus before timing and constructs the parser
inside each iteration. Scheduler hashes returned states in dispatch order
with the same recurrence as stencil. Egcd uses `call-with-values` for both
the recursive step and the final check, exercising producers and ternary
consumers on the same input.

### Mutual recursion, language implementation, GC and ray tracing

Select these six workloads with `CLOSURE_CASES=advanced`.

| Workload | Iterations per batch | What runs inside the clock |
| --- | ---: | --- |
| takr2 | 8 | Distribute Takeuchi (18, 12, 6) across 100 mutually recursive local functions. Check for 7 |
| scheme-c | 1 | Compile and execute the call `(fib 20)` with a closure-generating compiler. Check for 10,946 |
| scheme-i | 1 | Interpret the same call by walking the guest syntax and looking up variables in an association list |
| peval | 10 | Specialize ten inputs to eight guest programs and check the resulting syntax, including residual recursion |
| gcbench | 1 | Build a depth-12 stretch tree, then construct trees top-down and bottom-up at depths 4, 6, 8 and 10 while retaining a depth-10 tree and a vector |
| ray | 1 | Trace 4,096 primary rays and test shadows in a four-level sphere scene. Check the position-weighted pixel sum of 1,227,502 |

Both Scheme evaluators prepare the same guest Fibonacci procedure before
timing, with both base cases returning one. The guest uses a fixed global
environment without assignment. The earlier `scheme-c2` and `scheme-i2`
workloads exercise a different program and different evaluators.

Peval uses a functional specializer for the supplied programs. It folds
known primitive calls and unfolds recursion on static inputs. It leaves a
recursive definition when the controlling argument is unknown. This changes
the allocation pattern from the original evaluator's mutable syntax trees.
Gcbench uses four-slot vectors for nodes and checks one path per tree as
well as a retained array entry. Ray builds the scene before timing and
averages 4×4 samples per pixel on a 16×16 grid.

### Relational search, symbolic processing, type inference and numerical optimization

Select the five active workloads with `CLOSURE_CASES=language`.
The original `parsing` benchmark is excluded from `all`, `language` and
`r7rs` because indexed string traversal on Hoot 0.10.0 takes quadratic
time. Select it explicitly or use `first48` or `first54` for historical comparisons.

| Workload | Iterations per batch | What runs inside the clock |
| --- | ---: | --- |
| kanren | 1 | Unify terms and interleave delayed searches for every permutation of 1 through 5. Check 120 solutions with decimal sum 3,999,960 |
| nboyer | 1 | Prove the size-zero Boyer theorem using the full lemma database. Check success and 95,024 rewrites |
| parsing | 1 | Scan and parse the bundled `nboyer.sch` source. Traverse the resulting tree and count all 6,071 pairs and leaves |
| dynamic | 60 | Infer types for ten small Scheme programs, including 64 nested scopes, recursion, self-application and conflicting types. Check all ten inferred constructors |
| simplex | 250 | Solve the R7RS linear program with two phases of in-place tableau pivots. Check feasibility, the optimum 17.025 and the final basic variables (4 1 3 2) |
| transducers | 80 | Compose mapping, filtering and indexed reducers over 512 integers. Reuse a pipeline to check its mutable index resets for each fold |

The driver loads the Boyer source, installs lemmas, builds the inference
inputs and initializes the vector outside the respective timers. The host
compares every parsed form with Racket's reader before using the tree
size as the compact cross-engine check. The parser input is embedded in
each program, so its storage contributes to the measured file sizes.

### Arithmetic, vector copying and eager lists

Select these six workloads with `CLOSURE_CASES=numeric`.

| Workload | Iterations per batch | What runs inside the clock |
| --- | ---: | --- |
| fib | 4 | Compute Fibonacci(22) by direct recursion, returning 17,711 |
| fibfp | 4 | Traverse the same recursion tree with flonum arithmetic, returning 17,711.0 |
| sum | 20 | Count down from 10,000 through zero with an exact accumulator, returning 50,005,000 |
| sumfp | 20 | Use the same trip count with flonum induction and accumulation, returning 50,005,000.0 |
| array1 | 1 | Fill a million-element vector in ascending order, copy it in descending order and return the length and entries at indices 0, 500,000 and 999,999 |
| primes | 10 | Build the list from 2 through 1,000 and recursively filter multiples, returning the complete list of 168 primes |

The Fibonacci inputs and repetitions match `cps-fib`. The summation inputs
keep the exact result in fixnum range. The eager sieve builds its entire
input on each iteration. The driver checks its result independently by
trial division outside the timed region. The existing `lazy-sieve` uses
thunks and a different stopping condition.

### Recursion, structural equality and complex arithmetic

Select these six workloads with `CLOSURE_CASES=contrast`.

| Workload | Iterations per batch | What runs inside the clock |
| --- | ---: | --- |
| ack | 1 | Evaluate Ackermann(3, 6) with nested and tail calls, returning 509 |
| diviter | 200 | Take alternate elements of 1 through 1,000 into a reversed list. Return its length and first element (500 999) |
| divrec | 200 | Take the same elements with a pending cons on each recursive return. Check (500 1) |
| ntakl | 8 | Repeat takl with explicit conditional branches in the length comparison. Return the suffix (7 6 5 4 3 2 1) |
| equal | 20 | Construct and compare shared and fresh trees of depth 5, vectors of length 1,024 and improper pairs 256 levels deep. Check a late mismatch too |
| mbrot-z | 1 | Compute the same 75 × 75 grid as mbrot using complex arithmetic. Sum all escape counts to get 166,564 |

Both list-halving kernels build the same numbered input outside the clock.
Numbering makes reversal observable. The two Takeuchi kernels share the
input setup, and the two Mandelbrot kernels share the expected checksum.
For a focused comparison run
`CLOSURE_CASES='diviter divrec takl ntakl mbrot mbrot-z'`.

The [deferred unboxed reduction plan](SPARSE-MV.md) records the
`sparse-mv` prototypes measured against `active53`.

### Pattern matching, mutation, matrix search and recursion

Select these six workloads with `CLOSURE_CASES=classic`. Each batch performs
one complete run. The same source runs on all three engines.

| Workload | What runs inside the clock | Checked result |
| --- | --- | --- |
| browse | Match three nested patterns with backtracking and repeated variables against 100 units of four records each | 134, 133 and 133 matches |
| destruc | Split, stamp and splice ten chains for 600 rounds, extending each by 50 cells on refill | Every element of the ten final lists from the R7RS input |
| matrix | Search normalized five-column sign matrices and test each new five-row subset by integer elimination | 940, 408 and 0 feasible sets of five, six and seven rows |
| traverse | Make 50 depth-first passes over 1,023 nodes with shared descendants, alternating marks and toggling six fields per node | 51,150 visits and a payload checksum of 78,566,400 |
| collatz | Compute recursive cycle lengths for starting values 1 through 2,500 using integer quotient | Sum 177,264 and first maximum of 209 at 2,463 |
| nestedloop | Run two six-deep loops of width eight, one mutating a counter and one passing it through tail calls to enclosing loops | Both return 262,144 |

`browse` builds the database before timing and uses symbols directly for
the three named variables. `traverse` builds its graph before timing.
An even number of passes restores the graph for the next batch.
`destruc` uses two-slot vectors as mutable cells on all three engines.

`matrix` fixes the first row and column to +1 and enumerates distinct row
sets. Every five rows must be linearly independent. The counts include
sets related by column permutations and other symmetries, so the results
differ from the upstream list of canonical representatives.

### Shootout

Select these workloads with `CLOSURE_CASES=shootout`. Each timed batch
runs once. Every engine checks the same results, including warmup batches.

| Workload | What runs inside the clock | Checked result |
| --- | --- | --- |
| binarytrees | Build a depth-11 stretch tree, then keep a depth-10 tree alive while building pairs of trees at depths 4, 6, 8 and 10 | Signed checksums of −1, −2,048, −512, −128, −32 and −1 |
| lists | Build and copy a chain of 10,000 mutable cells, transfer the copy twice and reverse both chains | Both chains contain every integer from 10,000 down to 1 in order |
| heapsort | Generate 4,096 flonums and sort them in place with a comparison callback | Every sorted value at index i equals i/4,096 |
| moments | Apply five projections to 16,384 samples using a shared reduction loop | Mean, mean absolute deviation, sample variance, standard deviation, skewness and excess kurtosis |
| spectralnorm | Apply 20 powers of AᵀA using one matrix-vector loop with two entry functions for a 64 × 64 implicit matrix | Spectral norm of 1.274209131298 |
| nbody | Balance momentum and advance five bodies by 1,000 steps of 0.01 years using a pair visitor | Initial and final energies of −0.169075164 and −0.169087605 |

Trees and mutable list cells use vectors on all three engines. The heap
input uses the Shootout generator with a power-of-two modulus so that a
full period gives a known permutation. The moments input repeats the
squares of 1 through 128 divided by 128 in permuted order. It is built
before timing. The first three statistics are exactly representable and
checked for equality. The remaining statistics, norm and energies use
an absolute error below 10⁻⁹. Each batch builds fresh mutable state.

### Structural sharing, type graphs, sieves and arithmetic

Select these workloads with `CLOSURE_CASES=representations`. Each batch
runs once. Use `CLOSURE_CASES='nboyer sboyer nsieve nsievebits'` for
the two paired comparisons.

| Workload | What runs inside the clock | Checked result |
| --- | --- | --- |
| sboyer | Prove the same theorem as nboyer, reusing a pair when both fields survive rewriting unchanged | Theorem holds after 95,024 rewrites |
| conform | Build a type graph and close it under meet and join, merging equivalent types after each pass | All 31 names in the order given by the R7RS fixture |
| nsieve | Sieve the integers below 160,000 using one vector entry per flag | 14,683 primes |
| nsievebits | Visit the same multiples with eight flags per byte | 14,683 primes |
| partialsums | Accumulate nine series together over 10,000 terms, including sine, cosine and square root | All nine sums within 10⁻⁹ of their references |
| pidigits | Refine a linear fractional transformation with exact integers, passing four coefficients as multiple values | All 100 digits of π, including the leading 3 |

Sboyer uses the existing Boyer definitions and replaces only the two
rewriting procedures, adding Henry Baker's sharing cons. Both versions
install lemmas before timing. Conform uses association lists and mutable
vectors for the memo tables. Both sieves start clearing at twice each
prime. Hoot imports the corresponding bytevector and bitwise operations
under their Racket names. Partialsums uses an integer loop index and
flonum accumulators on all engines. Guile 3.0.11's type analysis failed
on the flonum index when inferring the bounds of `sqrt`.

### Exact arithmetic, UTF-8 conversion and string ports

Select the six additions with `CLOSURE_CASES=numbers-io`. Each batch runs
the workload once. The two π workloads use the first two precision settings
and expected results from the R7RS inputs. They exercise different algorithms
from the existing `pidigits` benchmark.

| Workload | What runs inside the clock | Checked result |
| --- | --- | --- |
| pi | Run Brent–Salamin and the quadratic and quartic Borwein algorithms at 50 and 100 decimal places | Both quadratic estimates and all four signed differences |
| chudnovsky | Use binary splitting and an exact integer square root at 50 and 100 decimal places | Both complete truncated integers |
| bv2string | Generate 65 deterministic ASCII bytevectors and decode, encode and decode each one | Zero failures comparing both bytes and strings |
| wc | Count lines, words and characters with `read-char`, using space and LF as delimiters | 256 lines, 1,120 words, 5,985 characters |
| cat | Copy the input one character at a time between string ports | Entire output equals the input |
| tail | Read all the lines and write them in reverse order | Entire output equals the independently reversed fixture |

The harness constructs one shared text fixture before timing, including
blank lines and repeated spaces. Each batch opens fresh string ports.
The clock includes output construction and string checks for `cat` and
`tail`. Filesystem I/O is outside these workloads. The bytevector generator
restarts from seed 1 for every batch. It uses the R7RS small-bound generator
for a short sample followed by 64 samples of fewer than 1,000 bytes each.
Hoot imports the equivalent bytevector, UTF-8 and exact integer square root
procedures under their Racket names.

The [deferred bv2string investigation](EXPERIMENTS.md#deferred-investigation-of-bv2string)
records the two calls that allocate 34,511 argument arrays per batch.

### Constraint search and datum reading

Select the three additions with `CLOSURE_CASES=reader-search`. Each batch
runs once on all three engines.

| Workload | What runs inside the clock | Checked result |
| --- | --- | --- |
| nucleic | Search the nucleotide conformations for a pseudoknot, then find the farthest atom across all solutions | Distance 33.797594890762724 within 10⁻⁹ |
| sum1 | Open a string port, read 256 signed decimal numbers through EOF and sum them in order | 1,317.945 within 10⁻⁹ |
| read1 | Open a string port and read every datum from the bundled Boyer source followed by a marker | 42 datums, ending with `(should return this list)` |

The runner loads both text fixtures before timing. `sum1` uses the first 256
lines of the upstream input. `read1` uses the language reader on each engine.
The separate `parsing` workload uses a hand-written indexed string parser
and remains opt-in. WebRacket enables `--expander-read-provider` only for
`sum1` and `read1`. Their application modules include the reader, which
adds considerable compilation time and Wasm size even with a warm cache.
Use `active83` to compare against the earlier suite.

### Racket benchmarks

Select the first six with `CLOSURE_CASES=racket`. The inputs below
keep repeated batches practical. The original programs use much larger
command-line arguments and print their results. The local kernels return
those results to the harness. The five Shootout reference answers were
checked against the original programs compiled with Racket at these inputs.

| Kernel | One timed batch | Checked result |
| --- | --- | --- |
| ary | Add a 512-element vector into another in reverse order 1,000 times | First and last entries 1,000 and 512,000 |
| except | Raise 2,049 alternating symbols through three nested handlers | 1,025 high and 1,024 low |
| hash | Insert hexadecimal keys 1 through 4,096 and look up their decimal spellings | 1,000 hits |
| hash2 | Build a 10,000-entry table and traverse it three times to update a second table | `(1 9999 3 29997)` |
| meteor | Find 64 solutions in mirror pairs on the 5 × 10 board | Count and both complete 50-cell extrema |
| takr | Run Takeuchi (18, 12, 6) eight times via 100 mutually recursive top-level functions | 7 |

`takr` and `takr2` use the same inputs and repetition count. The latter
defines the procedures inside `tak`. Select both with
`CLOSURE_CASES='takr takr2'`. The runner emits `takr` definitions at top
level on all three engines. The historical four-way report uses `active86`.

The exception counters and Meteor extrema reset for every batch.
Meteor computes the legal piece placements before timing. The Hoot
comparison uses `with-exception-handler` with `#:unwind? #t` for the
exception handlers, Hoot hash tables
for the two hash workloads and [a sequence and bytevector preamble](hoot-meteor.scm)
for the Racket forms used by Meteor.

### Second group of Racket benchmarks

Use `CLOSURE_CASES=racket2` for these six workloads. The four Shootout
answers were checked against the compiled Racket originals at the inputs
below. Both common benchmarks use the same reduced exclusive bound of
2,501 in place of 1,000,000.

| Kernel | One timed batch | Checked result |
| --- | --- | --- |
| fibo | Compute Fibonacci(22) four times, with both base cases equal to one and the smaller subtree first | 28,657 |
| collatz-div | Visit 1 through 2,500 using exact `/` on even inputs | Last cycle length 28 |
| collatz-q | Visit the same inputs using `quotient` | Last cycle length 28 |
| random | Draw 20,000 values from a captured linear congruential generator, restarting at seed 42 | Last draw rounds to 31.145690444 |
| sieve | Refill and sieve one 8,192-element vector 16 times | 1,028 primes |
| strcat | Write the six bytes of `"hello\n"` to a fresh output port 4,096 times | 24,576 bytes |

Use `CLOSURE_CASES='collatz-div collatz-q'` to isolate the division
operation. The original `collatz` also tracks the sum and maximum. The
host tests compare all 2,500 lengths from each variant with that kernel.

`strcat` uses `file-position*` on the open byte port. Hoot 0.10.0's
`port-position` fails on an append-only bytevector port. The Hoot preamble
uses the length of the accumulated bytevector, which includes the cost of
materializing it once per batch.

**Unsupported candidate.** Shootout's `sumcol.rkt` produces 500 on the
1,000-line upstream input under Racket. In the WebRacket script runner,
`for/fold` over `in-lines` has an unbound `check-in-lines`. With the
`webracket/base` module bridge, `"276\n-981\n"` yields one character per
string, so `string->number` returns `#f` on the minus sign. In the string
port path of [`$read-line`](../../pkgs/webracket-lib/compiler/runtime-wasm/core/ports.rkt),
the loop exits when `$break` is zero. This ends a line after the first
ordinary character in `'any` mode. Keep this program out of `all` until
the original line iteration works. This small case should return −705.

```racket
#lang webracket/base
(display
 (for/fold ([acc 0]) ([n (in-lines (open-input-string "276\n-981\n"))])
   (+ acc (string->number n))))
```

### Third group of Racket benchmarks

Select `racket3` for the six new programs. The four Shootout references
were compiled and run on Racket at the inputs below. For the hash benchmarks
we select the `eq` variants and reduce the repetition counts.

| Kernel | One timed batch | Checked result |
| --- | --- | --- |
| nbody-struct | Advance a list of five mutable structures by 1,000 steps | Initial and final energies round to −0.169075164 and −0.169087605 |
| nbody-flvector | Advance a vector of five flvectors by 1,000 steps | Same two energies |
| binarytrees-struct | Build and check inherited leaf and node structures at maximum depth 10 | `(-1 -2048 -512 -128 -32 -1)` |
| mandelbrot-generic | Generate a 101 × 101 bitmap with five unrolled steps per loop | All 1,324 bytes of the upstream PBM, including the header and partial bytes |
| hash-remove | Insert and remove a symbol 4,096 times with functional updates | Empty table |
| hash-iterate | Build a 500-entry immutable eq? hash, then traverse it 100 times with the upstream callback | 500 entries |

All three N-body programs initialize fresh planets per batch. They also
differ in traversal, arithmetic and use of callbacks. The original `nbody`
uses a pair visitor. These are end-to-end comparisons of the upstream
variants. The generic Shootout planet declaration uses the equivalent
`struct` spelling with a named constructor. Native Racket imports the
upstream unsafe numeric bindings. WebRacket supplies its own `fl+`, `fl*`,
`fl-`, `fl/` and `flsqrt` primitives. The Mandelbrot macro expands the
fixed five updates in the same order as the upstream syntax transformer.
The checked bitmap comes from `mandelbrot-generic.rkt 101`.

Hoot uses inherited records for the tree and mutable records for
`nbody-struct`. Its 0.10.0 target libraries lack native flvectors, so
`compare.rkt` skips Hoot for `nbody-flvector`. WebRacket and compiled
Racket still run it. Their measurements appear in `samples.json` and
`without-hoot.csv`, outside the shared comparison totals. Selecting
only this benchmark also writes those results to `comparison.csv`.
The 104-program WebRacket suite is unchanged.

The hash iteration preamble builds a fresh table before traversing it read-only.
Hoot's functional hash updates copy the input before each mutation to
preserve earlier versions. Those copies are timed and counted. The
hash traversal retains the constant `'ok` callback. Its final size
check validates construction, while the callback has no observable effect.

#### Deferred investigation of V8 warmup in `nbody-flvector`

Investigate how to reduce the time spent in the first few batches while
preserving sustained performance. At `712f9485d` on Node v26.3.1, the
12-process comparison measured 1.573 ms for the first five batches combined,
0.190 ms per batch for batches 3–5 and 0.0641 ms per batch for batches 25–36.
The application Wasm was 25,328 bytes and each steady batch allocated 173 objects.

Use per-batch timings and V8 traces to distinguish tiering costs from
initialization and garbage collection. Look for an optimization that applies
to other numeric loops. Measure potential savings across all 104 benchmarks
with fresh paired runs. Report totals and percentage changes for short,
cumulative and sustained execution, WebRacket and V8 compilation times,
Wasm size including shared modules counted once, and runtime allocations.

#### Deferred investigation of space overhead for larger structures

Investigate how to avoid reserving three unused slots in array-backed
structures while preserving the speedup in `binarytrees-struct`. At
`91c4838b4`, inline fields saved 266,164 allocations across 104 programs.
The tree benchmark used 16.19% fewer allocated bytes and 4.00% less
sustained time in focused measurements. Allocated bytes rose 2.20% in
`read1` and 1.02% in `sum1`. Measure bytes separately from object counts.

Compare candidate layouts against the uniform layout across all 104
programs. Report potential savings with totals and percentages. Check
short, cumulative and sustained time, compilation time, application and
shared Wasm size, and test-basics. Control for function ordering and V8
tiering. Preserve inherited offsets, mutation through aliases, reflection
and procedure metadata sharing.

#### Deferred investigation of vector reads in `destruc`

At `1f7e56863`, the `cell-count` loop in [destruc](kernels/destruc.sch)
made 180,816 of the program’s 199,835 loop vector helper calls per steady
batch. Investigate whether the compiler can safely eliminate these calls
for loops that follow a fixed vector field. Keep the analysis linear and
preserve checks when the next cell has an unexpected type or length.

Check which calls V8 already inlines. Estimate savings across all 104
benchmarks, with totals and percentages for helper calls, execution time,
compilation time and Wasm size.

## Measurement protocol

- An untimed compiler warmup populates the shared split runtime cache.
  If the selection needs the reader, the runner also warms the provider
  cache unless the first workload already uses it. Three
  rounds rotate program order. The Programs row sums the medians and
  per-batch counts. Shared runtime size and compilation time are separate.
  `build_ms` includes the CLI compilation in a
  loaded Racket process, with the flags in [run.rkt](run.rkt).
- Each of three fresh Node processes per workload compiles the original runtime
  and program. `runtime_engine_ms` and `engine_ms` measure the two
  `WebAssembly.compile` calls separately. They exclude instantiation and later JIT work.
- [measure.cjs](measure.cjs) uses two clock imports to delimit a batch and
  reads Node's monotonic clock. The WebRacket runner checks all 36 batches in
  each process and records them in `batches_ms`. Short-run time uses batches
  3–5 (`run_ms`, nine samples). Sustained time uses batches 25–36
  (`sustained_ms`, 36 samples). Both columns report the pooled median.
  The **First 5 ms** column reports cumulative execution time. It sums
  batches 1–5 within each process, including warmup, then takes the median
  of the three sums (`cumulative_ms`). Totals add the per-program medians.
  The cross-engine runner uses the same timing windows. Sizes are raw
  binary bytes from the ordinary build. Count the shared runtime once.
- [profile_wat.py](profile_wat.py) adds 64-bit counters to separate copies of
  both modules. The runner validates them, checks their answers, and requires
  every batch after the first to have identical counters. First-use costs are
  reported separately for lazy `$ProcedureInfo` creation (`first_batch_metadata`),
  symbol interning and table growth in `parsing` and `read1` (`first_batch_interning`),
  the single cached handler in `except` (`first_batch_handler_closures`),
  and the 16 first-use objects in `strcat` (`first_batch_strcat`).
  Each receipt reports one steady-state batch. Missing keys have count zero.
- `alloc.struct.$Type` and `alloc.array.$Type` count Wasm GC constructors by
  type. `allocations` sums those counters and subtracts the one flonum allocated
  for the opening timestamp. The following breakdowns overlap this total.
  Counts describe constructor executions rather than bytes allocated or retained.
- `closure.N` counts ordinary Wasm closure constructors with N stored captures.
  A width unavailable statically is recorded as `dynamic`. Guest-language
  vectors in scheme-i2 are vectors. `Args` and `Free` count actual array
  constructions, with lengths summed in `.slots`. `Pair` counts pair constructors,
  including rest lists built for variadic primitives. Program and runtime are separate.
- `expect-one-value` counts calls to the single-value check after its operand
  has returned. These are calls, excluded from the allocation totals.
- `program.loop-jump` counts branches to lexical loop labels, including
  transfers from nested loops to their enclosing loops. These branches
  are excluded from the direct and indirect call counts.
- `program.{direct,indirect}.{normal,tail}.N` counts generated calls by arity.
  Direct calls include specialized loops calling a known callback. Indirect
  calls include dispatch for arities zero through three, procedure invokers and typed
  callback references. Hidden code and capture operands do not contribute
  to source arity. Rest calls use the source argument count before repacking.
  The counters exclude internal dispatch and scalar
  adapters, direct primitive instructions and calls issued inside the runtime.
  `binary_exact_closure` counts indirect binary calls that still pass an
  actual closure with exact arity two to procedure dispatch.

## Upstream R7RS compatibility

Adapt the language declaration, imports and benchmark harness as needed.
Keep each benchmark body intact, including the language features it exercises.
For example, `ctak` and `fibc` must use first-class continuations. Rewriting
either into continuation-passing style would measure a different workload.
Record unsupported programs and exclude unsuccessful or untested runs from
performance totals.

The [program generator](r7rs-program.rkt) replaces the leading Scheme
import with a Racket or WebRacket preamble. It copies the remaining bytes,
including comments, into a local scope. There a macro accepts both forms
of R7RS `if`. The two-operand form expands to `when` and returns void on a
false test. The three-operand form selects one branch with `cond`. Keeping
the macro local leaves the compiler's input and formatting providers alone.
It also lets benchmarks bind names like `count` and `bitwise-not` locally.

To generate both versions of `simplex` from the repository root, run

```sh
mkdir -p local/r7rs
racket benchmarks/closures/r7rs-program.rkt ../r7rs-benchmarks simplex > local/r7rs/simplex.rkt
racket benchmarks/closures/r7rs-program.rkt --racket ../r7rs-benchmarks simplex > local/r7rs/simplex-native.rkt
```

The generator supplies clock and conversion aliases, `flush-output-port`
and an implementation name. WebRacket uses `display` and `format` with `~s`
for `write`. The upstream `common.scm`, `common-postlude.scm` and contents of
the corresponding `.input` file preserve repetition counts and result checks.
Programs that open additional files need those files in the host filesystem
or WebRacket's virtual filesystem.

For `bv2string`, the preamble binds `make-bytevector`, `bytevector-u8-set!`,
`utf8->string` and `string->utf8` to the corresponding Racket primitives.
The aliases expand at compile time so byte writes remain direct calls and
the benchmark can pass the converters as procedures. The converters support
the unary calls used here. R7RS slice arguments would need an adapter for
Racket's optional replacement argument.

### Compatibility snapshot

The [results for all 57 programs](r7rs-status.csv) distinguish compilation
from execution. WebRacket can emit Wasm and then fail on an unbound name
at startup. Each failure records the first error observed.

| Target | Compiled | Executed | Passed | Runtime errors | Timed out |
| --- | ---: | ---: | ---: | ---: | ---: |
| WebRacket | 57/57 (100%) | 57 | 34 (59.6%) | 22 (38.6%) | 1 (1.8%) |
| Racket with `#lang racket/base` | 41/57 (71.9%) | 5 | 5 | 0 | 0 |

Execution percentages use the number attempted on that target.
No run reported an incorrect result. Only five native
Racket programs were exercised, so the pass counts cover different sets.

Of the 22 WebRacket runtime errors, 10 involved `set-car!` or `set-cdr!`,
five involved `call-with-current-continuation`, three involved other unbound
names and four exceeded the file buffer.
`equal` timed out after 420 seconds. Its first comparison uses two
depth-100 trees with shared subtrees. WebRacket's recursive pair comparison
revisits shared subtrees, so the number of comparisons grows factorially
for this input.

All seven programs previously rejected for omitting the third operand of
`if` now emit Wasm. `simplex` passed the original million-iteration check
on both systems. WebRacket also compiled six programs previously rejected
for redefining primitives. The six programs without local counterparts
still encounter these errors.

| Program | WebRacket runtime | Racket compilation |
| --- | --- | --- |
| `ctak`, `fibc` | Unbound `call-with-current-continuation` | Compiled and passed execution |
| `compiler` | Unbound `call-with-current-continuation` | Unbound `set-car!` |
| `maze` | Unbound `set-car!` | Unbound `set-car!` |
| `scheme`, `slatex` | Unbound `set-cdr!` | Unbound `set-cdr!` |

#### Input sizes and stack limits

The local closure suite and the upstream compatibility check use different
inputs. Both local workloads still pass. The unmodified upstream programs
also passed with the smaller arguments and their expected answers.

| Program | Local workload | Upstream workload | Default Node stack on upstream input |
| --- | --- | --- | --- |
| `ack` | `(ack 3 6)` once, result 509 | `(ack 3 12)` twice, result 32,765 | Passed |
| `earley` | 10 tokens, 4,862 trees | 15 tokens, 2,674,440 trees | Passed |

The table uses Node's default stack. Previously, upstream `ack` overflowed
at that limit and passed with `--stack-size=4096`. The compiler now
[compresses repeated pending calls](../../pkgs/webracket-lib/compiler/private/pending-calls.rkt)
using a saved argument and a count. A change of argument or a full count
still uses a recursive call.

The original `earley` input used to overflow
even with `--stack-size=49152`. The iterative [append helper](../../pkgs/webracket-lib/compiler/runtime-wasm/core/lists.rkt#L1519)
copies the prefix in constant stack space and shares the final tail.
It allocated 39,928,004 pairs during the 15-token run. On the 10-token
workload, both implementations allocated exactly 89,434 pairs in this helper.

#### Run configuration

We used R7RS revision `8ed2d74acc8828f91c5cb12afb41f6b8fbd403ce`,
Racket CS 9.3.0.2 and Node 26.3.1. The first 17 WebRacket checks ran at
`776cc047c` with the preamble subsequently committed in `8bcc7e3d0`.
The other 40 ran at `8bcc7e3d0`. We refreshed the `earley` result after
making `append/2` iterative and `ack` after adding pending-call compression.
We reran `bv2string` on both targets with the bytevector aliases. Both
passed all 100 repetitions of one sanity check and 1,000 random round trips.
All WebRacket runs used the split runtime,
`--no-stdlib`, `--io-format-provider` and `--expander-read-provider`.
We mounted `dynamic.data` from a tar at `/inputs`. For the other file
benchmarks, the Node host mounted the original files in memory at `/inputs`
and provided a writable `/outputs`. The 1 MiB VFS transfer buffer prevented
`cat`, `tail` and `wc` from opening `bib` (4,460,056 bytes) and `sum1`
from opening `sum1.data` (1,100,000 bytes).

## Sources

The `numbers-io`, numeric and contrast workloads, plus `browse`, `destruc`, `matrix`,
`sboyer` and Jim Miller's `conform`,
use algorithms from the
[R7RS suite](https://github.com/ecraven/r7rs-benchmarks/tree/8ed2d74acc8828f91c5cb12afb41f6b8fbd403ce/src).
The `r7rs` selection groups counterparts by workload family. It includes
`lattice2`, `string-grow` and `triangle` for upstream `lattice`, `string`
and `triangl`. Inputs, repetition counts and result checks follow this
suite's protocol, so timings are specific to these versions.

Of the 57 workloads in the [upstream selection](https://github.com/ecraven/r7rs-benchmarks/blob/8ed2d74acc8828f91c5cb12afb41f6b8fbd403ce/bench#L66-L80),
50 have active local counterparts and `parsing` remains opt-in.
See [upstream compatibility](#upstream-r7rs-compatibility) for the
separate results for the upstream program bodies. The R7RS `scheme`
interpreter runs a guest sort program, distinct from the workloads in
the local `scheme-c` and `scheme-i` families.

[Marc Feeley’s nucleic](https://github.com/ecraven/r7rs-benchmarks/blob/8ed2d74acc8828f91c5cb12afb41f6b8fbd403ce/src/nucleic.scm)
supplies the complete search and conformation data. The harness replaces
the upstream imports and timing loop. The other adaptations use the
[sum1 input](https://github.com/ecraven/r7rs-benchmarks/blob/8ed2d74acc8828f91c5cb12afb41f6b8fbd403ce/inputs/sum1.data)
and the [read1 algorithm](https://github.com/ecraven/r7rs-benchmarks/blob/8ed2d74acc8828f91c5cb12afb41f6b8fbd403ce/src/read1.scm).
The local reader also counts the datums to check that it consumed the
entire fixture.

The other three classic workloads adapt the algorithms in Racket's
[common suite](https://github.com/racket/racket/tree/f50aa3eeb305e8018b419da2517615d756cc06dd/pkgs/racket-benchmarks/tests/racket/benchmarks/common).
`traverse` uses a deterministic graph with sharing in place of Gabriel's
random tree. `collatz` follows `collatz-q` and checks all cycle lengths
through their sum and maximum. `nestedloop` runs both forms with a smaller
loop bound.

The `racket` group uses Richard Gabriel's public-domain
[takr.sch](https://github.com/racket/racket/blob/f50aa3eeb305e8018b419da2517615d756cc06dd/pkgs/racket-benchmarks/tests/racket/benchmarks/common/takr.sch)
and the [Racket Shootout](https://github.com/racket/racket/tree/f50aa3eeb305e8018b419da2517615d756cc06dd/pkgs/racket-benchmarks/tests/racket/benchmarks/shootout)
programs `ary.rkt`, `except.rkt`, `hash.rkt`, `hash2.rkt` and `meteor.rkt`
under the [MIT license](kernels/LICENSE-MIT.txt).

The `racket2` group adapts `collatz.sch` and `collatz-q.sch` from Racket's
[common suite](https://github.com/racket/racket/tree/54851be9557b7ac74ba39dbbbfa12dea4a5ba8e8/pkgs/racket-benchmarks/tests/racket/benchmarks/common)
and `fibo.rkt`, `random.rkt`, `sieve.rkt` and `strcat.rkt` from the
[Racket Shootout](https://github.com/racket/racket/tree/54851be9557b7ac74ba39dbbbfa12dea4a5ba8e8/pkgs/racket-benchmarks/tests/racket/benchmarks/shootout)
under the [MIT license](kernels/LICENSE-MIT.txt).

The `racket3` sources are Racket's
[Shootout](https://github.com/racket/racket/tree/54851be9557b7ac74ba39dbbbfa12dea4a5ba8e8/pkgs/racket-benchmarks/tests/racket/benchmarks/shootout)
programs `nbody-generic.rkt`, `nbody-vec.rkt`, `binarytrees-normal.rkt`
and `mandelbrot-generic.rkt`, and the
[hash suite](https://github.com/racket/racket/tree/54851be9557b7ac74ba39dbbbfa12dea4a5ba8e8/pkgs/racket-benchmarks/tests/racket/benchmarks/hash)
cases `add+remove:eq` in `remove.rkt` and `for-each:eq` in `iterate.rkt`,
under the [MIT license](kernels/LICENSE-MIT.txt).

Ten other kernels adapt the algorithms in Racket's
[Shootout suite](https://github.com/racket/racket/tree/f50aa3eeb305e8018b419da2517615d756cc06dd/pkgs/racket-benchmarks/tests/racket/benchmarks/shootout).
The reference programs are `binarytrees-normal.rkt`, `lists.rkt`,
`heapsort.rkt`, `moments.rkt`, `spectralnorm-generic.rkt`,
`nbody-vec-generic.rkt`, `nsieve.rkt`, `nsievebits.rkt`, `partialsums.rkt`
and `pidigits.rkt`. The local versions use deterministic in-memory
inputs and check results in place of printing formatted output.

The contrast kernels are local versions of `ack`, `diviter`, `divrec`,
`ntakl`, `equal` and `mbrotZ`. The smaller Ackermann input bounds stack
depth. The equality workload draws on William Clinger's acyclic structure
tests and adds comparisons across sharing patterns and unequal leaves.
The complex Mandelbrot kernel scales integer grid points and adds the
complex origin. It uses the same full-grid check as the local `mbrot`.

Nboyer adapts the public-domain Boyer benchmark from Racket's common suite.
Parsing retains William Clinger's scanner, parser and license notice from
[R7RS parsing](https://github.com/ecraven/r7rs-benchmarks/blob/8ed2d74acc8828f91c5cb12afb41f6b8fbd403ce/src/parsing.scm).
Simplex is a local solver for the R7RS input. Kanren and dynamic are
portable subsets inspired by the corresponding Racket workloads. Kanren
implements finite-term relational search. Dynamic uses union by rank,
path compression and propagation of conflicting types to dynamic in a
unary Scheme subset. It omits the original self-analysis and source
transformation. Transducers is an original workload.

The original twelve [kernels](kernels/), graphs, paraffins, takl, triangle,
puzzle, takr2, scheme-c, scheme-i, the peval examples and ray are adapted from Racket's
[common benchmarks](https://github.com/racket/racket/tree/f50aa3eeb305e8018b419da2517615d756cc06dd/pkgs/racket-benchmarks/tests/racket/benchmarks/common)
under the [MIT license](kernels/LICENSE-MIT.txt). Original notices are
retained. The driver
replaces upstream file input, timing forms and repetition counts, shares
the two countdown expressions and uses matched Takeuchi inputs. Both
derivative workloads return the complete expression. Earley uses ten tokens
instead of fourteen to bound the number of trees materialized per batch.
Takl uses the same inputs as tak and cpstak. Triangle uses the 36 directed
jumps from Gabriel's benchmark and tallies final positions instead of retaining
complete move sequences. Puzzle uses the public-domain Gabriel/Baskett
piece order with compact offset vectors and a recursive search that returns
on the first solution. Its padded board size and trial count match the
R7RS puzzle input.

Graphs materializes the list and returns its length. Paraffins keeps the
upstream input size. Quicksort, mbrot, string-grow and gcbench are local implementations
inspired by the [R7RS benchmarks](https://github.com/ecraven/r7rs-benchmarks/tree/8ed2d74acc8828f91c5cb12afb41f6b8fbd403ce/src).
Their inputs or checks differ from the upstream drivers. Pnpoly is a local
implementation using the polygon and probes from that suite. Lazy-sieve
explores the primes workload with streams. Mperm adapts the public-domain
[Zaks permutation generator](https://github.com/ecraven/r7rs-benchmarks/blob/8ed2d74acc8828f91c5cb12afb41f6b8fbd403ce/src/mperm.scm)
to a single retained permutation set with an order-sensitive check. Mergesort
is a local immutable-list implementation inspired by Racket's `sort1`.
Cps-fib uses explicit continuation passing and ordinary addition. Counters,
kd-tree, matmul, simpson, range-query, stencil, sparse-mv, combinators,
scheduler and egcd are local workloads. Fannkuch is a local implementation
of the Fannkuch Redux algorithm.

The upstream FFT advances its complex phase after the inner loop over
`j` has finished. The original zero input hides this error. Our adaptation
advances the phase once per `j` and uses a unit impulse at sample 1
(vector index 2). For the positive-sign transform, bin k should equal
exp(2πik/1024). The check uses absolute tolerance 1e-9 per component at
bins 0, 128, 256, 512 and 768. A false result on native Racket also fails
the suite.
