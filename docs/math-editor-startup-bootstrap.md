# Math editor startup and the generated WebRacket bootstrap

This study tracks how WebRacket's generated Wasm affects editor startup.
It uses matched builds and browser traces to identify the work Chromium
does before the first edit. For example, splitting the same ordered global
writes into smaller bootstrap helpers changes the function bodies Chromium
compiles while preserving the order in which the globals are initialized.

The November 11 editor study observed a 2,058,886-byte `$entry-bootstrap` with zero
locals. Chromium spent 159 ms baseline-compiling that function in the retained
profile. Across startup it recorded 37,290 main-thread baseline compilation
events totaling 629 ms. The program module accounted for 36,673 events and
621 ms, including 142 application initializer helpers that took 75 ms to
compile. The rest of the program accounted for 36,530 events and 387 ms. The
explicit `WebAssembly.compile()` call measures a different interval from those
lazy compilation events.

## Candidate

The compiler partitions the final program's bootstrap into consecutive groups
of at most 8,000 folded expressions, keeping each original instruction intact.
A single instruction that exceeds the budget gets its own group. The original
bootstrap calls the generated zero-local helpers in order. The compiler applies
the partition after provider-fragment deduplication and the split-runtime
initialization ownership decisions, before emitting WAT. The measured candidate
used the existing 8,000-expression budget for application initializer helpers
as its starting point.

The matched control has a 2,072,443-byte bootstrap body. The candidate emits
80 helpers, the largest at 26,665 bytes, and a 322-byte dispatcher. Removing
the function boundaries yields the same 2,072,441 bytes of bootstrap
instructions. All 65,368 other function bodies match byte-for-byte. The two
program binaries differ in their function and code sections and in the
exported entry index. The largest of the 142 application initializer helpers
is 24,994 bytes in both builds.

The matched main Wasm grows by 878 bytes, from 21,635,926 to 21,636,804.
Gzip level 9 grows by 1,197 bytes, from 4,493,482 to 4,494,679. These static
sizes differ from the actual Brotli quality-11 response body, which shrinks
by 2,482 bytes, from 2,288,312 to 2,285,830. The core and FFI response bodies
are identical at 177,323 and 26,424 Brotli bytes, respectively.

## Startup measurements

Apple M4 Pro, Mac16,8, 48 GiB RAM, macOS 26.5 (25F71), Playwright-managed
headless Chromium 149.0.7827.55. Each sample uses a fresh browser process.
Warm samples prime and reload in that process. The loopback server pre-encodes
the tested responses with Brotli quality 11. Simulated-network runs use CDP
at 20 Mbit/s and 100 ms latency. Background load and power state were
uncontrolled. The process-tree RSS guard limit was 4 GiB and the highest
observed peak was 1,496 MiB.

Five samples per variant and condition, interleaved in alternating order.
All 30 ordinary samples and the two separate profiled samples passed the
public input, geometry, typed export and preview checks. Values are in
milliseconds as median [minimum–maximum].

| Condition and endpoint | Flat control | Batched |
| --- | ---: | ---: |
| Cold loopback, input ready | 1,045.2 [1,029.1–1,287.7] | 976.2 [942.3–1,049.8] |
| Cold loopback, geometry ready | 1,051.3 [1,035.3–1,296.6] | 981.8 [947.7–1,055.1] |
| Cold loopback, MathJax preview ready | 1,312.1 [1,267.4–1,696.3] | 1,355.6 [1,183.3–1,455.8] |
| Cold loopback, first edit to committed export | 30.0 [26.2–32.8] | 29.2 [28.4–30.0] |
| Warm reload, input ready | 283.8 [271.9–300.1] | 286.6 [276.7–288.4] |
| Warm reload, geometry ready | 286.3 [274.5–302.7] | 289.6 [279.4–291.0] |
| Warm reload, MathJax preview ready | 493.4 [473.7–508.0] | 492.9 [482.2–497.8] |
| Warm reload, first edit to committed export | 27.5 [25.0–44.0] | 27.9 [25.2–29.2] |
| Simulated network, input ready | 2,587.6 [2,565.9–2,608.6] | 2,517.3 [2,493.9–2,522.7] |
| Simulated network, geometry ready | 2,592.7 [2,571.4–2,614.0] | 2,522.6 [2,499.2–2,528.3] |
| Simulated network, MathJax preview ready | 3,176.2 [3,153.1–3,200.7] | 3,103.2 [3,078.7–3,110.1] |
| Simulated network, first edit to committed export | 27.7 [24.6–33.7] | 25.5 [24.9–28.2] |

Cold input readiness improved in four of five loopback pairs and all five
simulated-network pairs. Warm input readiness was 2.8 ms slower by group
median. Cold loopback preview readiness was 43.5 ms slower by group median,
with mixed paired results and overlapping ranges. The first-edit metric
starts at the `+` key event and ends at the committed `x+1+2` export. The
runner also records End-key and final-edit-key timing. The interaction begins
after initial preview readiness, so these samples cover that editor journey.

The main module's cold loopback `Response.arrayBuffer()` median was
33.7 → 32.7 ms, including body delivery and decoding. The browser resource
timings retain separate response-header and transfer timestamps. The tracer
leaves decoder CPU time unmeasured. Explicit compilation was
39.7 → 34.0 ms, instantiation was 23.9 → 22.6 ms, and the following
initialization callback was 883.1 → 812.4 ms. That callback includes
bootstrap, application/library initialization, and compilation on first call.
On simulated networking the body interval was 919.9 → 919.2 ms while the
initialization callback was 877.4 → 806.9 ms.

### Separate cold profiles

| Renderer main-thread baseline compilation | Flat control | Batched |
| --- | ---: | ---: |
| Bootstrap dispatcher and helpers | 154.480 ms | 80.576 ms |
| 142 application initializer helpers | 81.614 ms | 80.588 ms |
| 36,629 other identified program functions | 414.934 ms | 409.486 ms |
| All modules | 659.253 ms | 578.865 ms |
| All events | 37,402 | 37,482 |

The largest chunk took 1.136 ms to baseline-compile. From the start of
bootstrap compilation to the first application helper compilation, elapsed
time fell from 206.857 to 130.505 ms. The union of lazy compilation intervals
in that window fell from 171.971 to 94.573 ms. The residual was
34.886 → 35.932 ms and includes bootstrap execution and allocation,
intervening work, GC and scheduling. Allocator time remains unmeasured.
The ordinary timing samples use separate runs.

## Retained closures

In Node 26.3.1 with V8 lazy compilation enabled and tier-up disabled, a
WebRacket workload constructs and retains 600 distinct closures with their
constants and top-level bindings. The retain-only run compiled none of the
600 closure bodies. The invocation run compiled 597 uniquely identifiable
closure bodies. The other three function index and size pairs collide with
core-runtime functions in the trace. The independent result confirms that all
600 closures ran. Whole-process baseline compilation events rose from 8,793
to 9,401. The event counts include compiler-generated module initialization,
runtime and application functions.

The retain-only trace's largest individual compilation was a bridge-generated
module body with 4,836 Wasm locals and a 322,567-byte body. It took 560 ms in
that Node profile. The editor's application initializer helpers and source
map show where to look for the remaining work. Source locations alone are
insufficient to assign generated functions to providers because many entries
point into macro expansions or have no location. A follow-up should carry the
module-bridge binding ID and provider origin through lifting and constant
generation, report costs against those owners, and check initialization side
effects, exports and reflection before removing or deferring any work.
The matched bootstrap has 66,937 writes to generated `$symbol:label.*`
debug IDs, and other functions have 107,416 reads of that family. The
runtime uses these IDs in arity diagnostics. A more compact representation
could preserve those diagnostics and reduce interning work. The evidence
supports measuring that representation separately.

## Reproduction

The editor source and retained study are in the sibling `math-editor` checkout.
The candidate was built with Racket 9.3.0.2 and wasm-tools 1.243.0. The build used
writable copies of the editor's provider, runtime and compiled Racket caches
under `local/startup-bootstrap-20261111/`. The compiled artifact and the build
log are in that directory.

```sh
run="$PWD/local/startup-bootstrap-20261111"
racket='/Applications/Racket v9.3.0.2/bin/racket'
env PLTCOMPILEDROOTS="$run/racket-compiled" \
  A1_WEBRACKET_PROVIDER_CACHE_DIR="$run/provider-cache" \
  A1_WEBRACKET_RUNTIME_PROVIDER_CACHE_DIR="$run/runtime-cache" \
  python3 tools/run-guarded.py --timeout-sec 900 --rss-limit-mb 12000 -- \
  "$racket" ../math-editor/examples/math-editor-a1/tools/build-webracket-direct-host.rkt \
  --webracket-root "$PWD" --example demo --diagnostic-assets inline \
  --dest "$run/candidate"

node test/run-bootstrap-workload.mjs "$racket" \
  "$PWD/local/startup-bootstrap-workload/candidate/retain-600" 600 retain split
node test/run-bootstrap-workload.mjs "$racket" \
  "$PWD/local/startup-bootstrap-workload/candidate/call-600" 600 call split
```

The workload runner also accepts `monolithic`, `provider-runtime` and
`cache-reference`. It compares native Racket and two Wasm instances in one Node
process against the expected result. It checks ordered effects, symbol
interning, immutable constants, procedure names, cross-module identity and
instance isolation.

The raw trace and attribution files are under `local/startup-bootstrap-20261111/`.
`baseline-attribution-historical.json` describes the original editor trace.
`comparison-control/comparison.json` contains the paired browser results,
individual observation paths, ranges and served-byte counts.
`{matched-flat,candidate}-attribution-profile.json` contains profile attribution.
`workload-{retain,call}-{trace,attribution}.json` contains the closure
experiment. `attribute.mjs` matches Wasm function indices and binary body
sizes against the trace. The build manifest and input hashes are available in
`candidate/direct-build-manifest.json`.

From the WebRacket root, the matched control can be reproduced from the
candidate's WAT and verified independently. Use fresh output destinations for
the build and comparison.

```sh
node "$run/make-flat-control.mjs" "$run/candidate" \
  "$run/matched-flat" "$run/matched-flat-program.wat"

chromium="$HOME/Library/Caches/ms-playwright/chromium-1228/chrome-mac-arm64/Google Chrome for Testing.app/Contents/MacOS/Google Chrome for Testing"
node tools/measure-editor-bootstrap.mjs \
  --baseline "$run/matched-flat" \
  --baseline-manifest-sha256 72758765ccc93520dc7b5625c1f6ea5e36b318c14af7793b593ea5513300287a \
  --candidate "$run/candidate" --out "$run/comparison-control" \
  --playwright-managed-executable "$chromium" --samples 5
```

The control manifest hash is written by the first command. The recorded hash
above identifies this run's artifact and may differ when rebuilding.

## Verification and remaining work

The focused compiler checks passed 132 assertions across the bootstrap,
initializer batching, entry support, provider splice, runtime source,
runtime analysis and split cache modules. Six generated program lanes
passed native-oracle and two-instance checks, and their Wasm validated.
The exception fixture under `local/startup-bootstrap-20261111/` confirms
that both shapes throw the same Wasm tag and value after a cross-chunk
global read and skip later writes.

The broader `split-runtime.rkt` suite still has two failures. Its standalone
core fixture references the undefined `$hash-code-result->i32` helper.
Assembly fails and the subsequent Node check cannot open the expected Wasm.
The fixture exercises the split generator directly. The real split,
provider-runtime and cached provider lanes described above passed.
The failure log is `local/startup-bootstrap-20261111/split-runtime-unit.log`.

```sh
compiler=pkgs/webracket-lib/compiler
'/Applications/Racket v9.3.0.2/bin/raco' test \
  "$compiler/private/program-bootstrap.rkt" \
  "$compiler/runtime-wasm/"{initializer-batches,entry-support,provider-fragment-splice,runtime-source,runtime-analysis,split-runtime-cache}.rkt
```

The cold input and compile measurements support keeping the bounded change.
The next investigations are module/provider attribution and large inner
module initializer bodies. Loader concurrency remains a separate change.
This study covers one editor journey in Chromium. Milestone G qualification,
other browsers and devices, IME, assistive technology and additional
interaction paths remain open.

## Integration fingerprints

Both compiler builds are based on WebRacket revision
`89fc1d430c85b9f61a868d071521857ff9d7932b`. The candidate is an uncommitted
change. Its compiler-input fingerprint differs from the historical artifact
in two file records, `compiler/driver.rkt` and
`compiler/private/program-bootstrap.rkt`. Both manifests record the editor
input fingerprint `1f9dca95a52242bdb13142670d63b1b24e367b8c`.

| Build | Compiler-input fingerprint | Main Wasm SHA-256 |
| --- | --- | --- |
| Archived editor | `6dc1a84bf061171eea93c7d7b9ef15e6bff931d0` | `19c2d74e2dfd85659b042f1fa4ae8649b4be93b9aa7fbf2b68c9b2ef3112022a` |
| Matched control, derived from candidate | `31c9dedb578caf67b47038875de096663964ecaa` | `e40596492e6cd79a8df71aa4ef8b9ff5d8ca13b230c16a43402e84084c8f737f` |
| Compiler candidate | `31c9dedb578caf67b47038875de096663964ecaa` | `e61efc04c158f013a6976816d0f22e9019a8f0b93071770076f21186958b18c7` |

The candidate manifest SHA-256 is
`37739468e80580148ee4abb6e129ba6d5b327be5f4ce732e2de8cf8fe018f1e5`.
The two changed compiler files have the following SHA-256 hashes.

- `compiler/driver.rkt` `7cbe70b759eeba56d7c1044ea09e952c2e175551b912a029492bfd2956a8277e`
- `compiler/private/program-bootstrap.rkt` `e6aaabd050ce5a12fecd75dd0561c9ca662fdc0accef5170465d7afe21c1f05f`

## Work log

- 2026-11-11. Verified the archived editor build and trace. Confirmed that the
  prior zero-local bootstrap and application initializer batching were already
  present. The original trace shows that most of the baseline compilation
  events began after the bootstrap, during application initialization.
- 2026-11-11. Built the partitioned editor and compared generated sections with
  the archived build. The editor inputs and the core and FFI Wasm bytes match.
  The program has changes in its data, global and export sections, so the
  experiment uses a control derived from the candidate by flattening only its
  generated bootstrap helpers. The control has the same host and sidecars.
- 2026-11-11. The first benchmark attempt stopped during server preflight.
  The preload scanner mistook a generated JavaScript expression for an asset
  path. The completed run primed explicit asset URLs and retained its results
  separately. Cold input readiness improved by 69 ms on loopback and 70 ms on
  simulated networking. The matched cold profiles attributed most of the
  difference to reduced lazy compilation in the bootstrap.

## Unused loads in module initializers

The compiler identifies the lifted function of each generated module-bridge
initializer from its top-level closure binding. For a fixed-arity initializer,
it examines the generated body and local initialization expressions. An
unused formal or closure environment needs neither a local nor a load. The
arity guard still checks the full argument count. The remaining loads use the
original argument indices, and the caller evaluates all arguments in the
original order. Compiled provider fragment caches are versioned with this
change so reused provider code receives the same optimization.

The editor candidate removes 8,323 argument-array loads, 222 closure-field
loads, and their 8,545 locals. A matched control restores precisely those
loads and locals in the candidate's generated Wasm text before assembly.
Its host and sidecars have the same bytes as the candidate. The program
binary comparison finds 222 changed function bodies and 65,226 identical
bodies. Main Wasm size falls from 21,606,667 to 21,502,983 bytes.

The retained current editor artifact has the same editor source fingerprint
and runtime and FFI binary contents. Its program differs from the rebuilt
control in other sections and function bodies. The contemporaneous comparison
with that artifact measures the two served builds as a whole. The matched
comparison isolates the compiler change.

The regression runner compares generated adapter and provider/consumer
programs against native Racket and independent expected results. It checks
that an ignored formal's argument still runs its side effect, that retained
loads use the original slots, that the full arity guard is present, and that
provider initialization and closure capture work in split and monolithic
output.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
node test/run-module-initializer-prologue.mjs "$racket" \
  local/module-initializer-prologue/split split
node test/run-module-initializer-prologue.mjs "$racket" \
  local/module-initializer-prologue/monolithic monolithic
```

The 45 module-bridge ABI tests pass. The broader compiler suite reports the
same 11 closure-analysis assertion failures with this change and with the
previous compiler at `55abcf69f`.

The benchmark inputs, commands and audit scripts are retained under
`local/module-init-prologue-study/`. The matched control and candidate main
Wasm SHA-256 hashes for the final run are
`6707eda7ad47ae6c58211492c2a8d268796388ee03837b9497a61d61620ef758` and
`d05ac59270a4b261489d1bae238b824200dd59d567bc4560b6e61e7695b5ee37`.
The final candidate manifest records WebRacket base revision `55abcf69f`,
compiler input fingerprint `5255ac0cf3bc390a5b65a953c3721b6f56488695`, and editor
input fingerprint `1f9dca95a52242bdb13142670d63b1b24e367b8c`.

### Matched startup results

Apple M4 Pro, macOS 26.5, Playwright-managed Chromium 149.0.7827.55.
The loopback server pre-encoded Brotli responses. Each sample used a fresh
browser process, with a priming navigation before warm reloads. Five pairs
per condition alternated run order. Values are milliseconds as median
[minimum–maximum].

| Condition and endpoint | Control | Optimized |
| --- | ---: | ---: |
| Cold input ready | 985.7 [928.6–1,268.8] | 905.2 [882.5–913.9] |
| Cold geometry ready | 992.1 [933.9–1,276.8] | 910.5 [887.7–918.8] |
| Cold explicit Wasm compile | 33.6 [33.1–61.8] | 34.4 [32.0–39.4] |
| Cold initialization callback | 803.3 [779.7–833.6] | 747.3 [737.3–764.1] |
| Cold first typed key to export | 26.3 [24.9–32.0] | 28.5 [24.3–46.8] |
| Warm reload input ready | 262.3 [250.7–282.0] | 259.9 [254.4–285.3] |
| Warm initialization callback | 128.2 [125.7–145.7] | 130.0 [126.2–136.6] |
| Warm first typed key to export | 27.0 [26.7–34.6] | 26.1 [25.8–27.5] |

All 20 ordinary runs and both profiled runs passed the input, geometry,
typing and preview checks. The served main Wasm Brotli body fell from
2,285,779 to 2,250,578 bytes. Profile timings are recorded separately from
the ordinary samples.

| Baseline compilation in separate cold profiles | Control | Optimized |
| --- | ---: | ---: |
| 222 module initializer bodies | 202.528 ms | 153.034 ms |
| Application initialization, 36,411 events per build | 502.136 ms | 437.268 ms |
| Application initialization, enclosing lazy compilation time | 654.052 ms | 589.943 ms |

The module body compilation reduction is 49.494 ms, or 24.4%. Input
readiness improved in all five cold matched pairs. The paired median
improvement was 84.2 ms, with a 14.7–363.6 ms range. Warm results varied.
The first matched comparison, retained under `comparison-matched/`,
measured initializer compilation at 197.913 → 159.167 ms and cold input
readiness at 951.5 → 894.7 ms. The final comparison repeats the benchmark
after the legacy module-level code-generation fix and rebuild.

### Archived editor comparison

Three additional cold pairs compared the retained current editor artifact
against the final optimized build. The input-readiness group medians were
974.4 [963.4–1,198.3] → 1,007.5 [910.7–1,050.0] ms. Two pairs were faster
with the candidate, with a paired median improvement of 52.7 ms. The
initialization callback improved in all three pairs, with medians of
822.4 [806.5–829.8] → 762.4 [759.0–785.4] ms. Explicit Wasm compile times
varied in the candidate runs, from 36.2 to 74.2 ms. All six runs passed.

The five initial archive pairs, retained under `comparison-archived/`,
measured cold input readiness at 1,015.7 → 912.8 ms. The archive
comparisons include the upstream emission drift described above.

The paired browser receipts are
`local/module-init-prologue-study/comparison-final-matched/comparison.json` and
`local/module-init-prologue-study/comparison-final-archived/comparison.json`.
The first directory also contains `profile-comparison.json` with the
function-level profile and binary comparisons.

## Shared scratch for checked global reads

The compiler records the local generated by each checked top-level reference.
Once the Wasm functions have been assembled, it retains the first registered
scratch declaration per function, redirects the other reads to it, and drops
the scratch prologue stores. Each checked-read block still loads its boxed
binding before testing for undefined and uses that binding's original
diagnostic symbol. The local is initialized within every checked-read block,
and recursive or reentrant calls have separate Wasm frames. The existing
initializer batches and their local budgets remain in place.

The split and monolithic regression fixtures run the same Racket sources
natively and as Wasm. They check repeated reads in several functions and
initializer batches, a nested call, and an undefined read after a successful
one. The latter raises `exn:fail:contract:variable` naming `missing-later`.
Provider-runtime and isolated cache-reference workloads also pass. Reusing
the provider-runtime cache for the cache-reference workload triggered a
core materialization error during verification. A fresh cache passed.
The broader compiler suite has the same 11 closure-analysis assertion
failures as the preceding build.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
node test/run-checked-global-scratch.mjs "$racket" local/checked-global-scratch/split split
node test/run-checked-global-scratch.mjs "$racket" local/checked-global-scratch/monolithic monolithic
```

An independent diagnostic rewrite applies the same transformation to the
retained editor from the preceding section. The isolated pair shares the
host, editor inputs, runtime and FFI bytes, function names and indices, and
142 initializer helpers. Only the code section changes. Across 13,943
functions, 28,382 scratch declarations become 13,943, and all 28,382 scratch
prologue stores disappear. The Wasm is 223,466 bytes smaller, from
21,502,983 to 21,279,517 bytes. A second benchmark uses the new
compiler-generated artifact directly against the retained editor.

The compiler-built artifact has the same scratch counts and removes all
scratch prologue stores. Its main Wasm is 21,277,449 bytes and has other
emission differences from the retained editor. The isolated comparison
measures scratch reuse with those differences controlled.

The study directory is `local/checked-global-scratch-study/`.
`reproduce.txt` and `run-editor-benchmark.sh` retain the build, audit and
benchmark commands. The official candidate is based on WebRacket revision
`00f3b14d3`, compiler input fingerprint
`5fbd074dd74e5fbc2324094b5ba4b851c1c0008a`, and editor input fingerprint
`1f9dca95a52242bdb13142670d63b1b24e367b8c`. Its main Wasm SHA-256 is
`33c2a53b16083cc98e0a53e59155721ddfbe0c341bc580df939dab5d7d95ff06`.
The isolated optimized Wasm SHA-256 is
`981898756b6dc58ab838b8d8615dcfaec5204c6ee6eb8ee76a388ccfa6f61c3f`.

### Isolated scratch comparison

Five cold and five warm pairs ran in managed Chromium 149.0.7827.55 on
the same Apple M4 Pro with pre-encoded Brotli loopback responses. Cold
samples started a fresh process. Warm samples primed a page and then
reloaded in that process. The following values are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Shared scratch |
| --- | ---: | ---: |
| Cold input ready | 959.9 [938.4–1,252.9] | 915.2 [876.7–946.2] |
| Cold geometry ready | 966.6 [944.4–1,261.7] | 921.6 [882.0–951.9] |
| Cold explicit Wasm compile | 37.6 [34.8–48.2] | 34.7 [33.6–41.0] |
| Cold initialization callback | 773.0 [767.1–853.6] | 747.4 [724.7–750.2] |
| Cold first typed key to export | 28.9 [26.5–30.9] | 29.1 [26.8–30.4] |
| Warm reload input ready | 272.1 [254.0–287.5] | 276.2 [268.2–335.9] |
| Warm initialization callback | 134.0 [126.6–144.3] | 138.2 [132.7–185.7] |
| Warm first typed key to export | 28.7 [24.4–51.1] | 28.7 [26.9–29.7] |

One separate cold profile per build measured 433.277 → 414.213 ms of
baseline compilation across the same 36,411 application initialization
events. The 13,851 compiled functions with checked reads accounted for
265.646 → 242.938 ms of that time. The 77 affected entry initializer
helpers are included in that subtotal and accounted for 55.534 → 43.532 ms.
The served Brotli main Wasm body fell from 2,250,578 to 2,240,304 bytes.
All 22 ordinary and profiled samples passed the input, geometry, typed
export and preview checks.

### Compiler-built comparison

Five additional cold pairs used the retained editor and the artifact
emitted by the new compiler. Median input readiness was
941.4 [882.7–1,164.7] → 892.5 [842.0–922.9] ms. Three pairs improved, and
the median paired improvement was 37.8 ms. The initialization callback was
771.8 [731.4–802.7] → 726.8 [695.4–768.4] ms, and explicit Wasm compile
medians were 36.0 → 33.9 ms.

Separate cold profiles of these builds recorded 432.356 → 410.355 ms of
application initialization baseline compilation and
265.330 → 239.628 ms in the functions with checked reads. The compiler-built
artifact has other emission differences. Its served Brotli main Wasm
body was 2,252,176 bytes, versus 2,250,578 bytes in the retained editor.
All 12 ordinary and profiled runs passed.

The raw results and function-level profile summaries are in
`local/checked-global-scratch-study/comparison-isolated/` and
`local/checked-global-scratch-study/comparison-compiler/`.

## Single-value checks after closure allocation

Code generation recognizes the `closure` and `case-closure` forms after
closure conversion. Each allocates a Wasm struct, which `$expect-one-value`
would return unchanged. A single-target `let-values` can use its original
assignment directly. A single-target top-level `define-values` still
evaluates into a temporary before storing into the boxed global. Calls and
other right-hand sides retain their single-value checks. Zero- and
multiple-target bindings still validate their value counts.

The compiled provider-fragment cache version increases to 11 so that the
compiler regenerates existing cached initializer code.

The split and monolithic regression runs compare native Racket and Wasm.
They cover ordinary and case-lambda allocations, a single evaluation of an
indirect producer, and `exn:fail:contract:arity` with the received count
when a single target receives zero or two values. The broader compiler and
module-bridge ABI run reports the same 11 closure-analysis assertion
failures as the preceding build.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
node test/run-known-closure-single-value.mjs "$racket" local/known-closure-values/split split
node test/run-known-closure-single-value.mjs "$racket" local/known-closure-values/monolithic monolithic
```

The isolated comparison rewrites the retained shared-scratch editor's WAT.
It removes 3,719 calls across 655 functions, including 3,496 local
bindings and 223 top-level definitions. There are 3,700 ordinary closure
allocations and 19 case-closure allocations. All 104,168 remaining
single-value checks and 431 multiple-value checks are also present in the
compiler rebuild. The isolated rewrite changes only the main Wasm code
section, reducing the binary from 21,277,449 to 21,248,096 bytes. The
compiler rebuild is 21,249,105 bytes and has other emission differences,
including reordered function indices.

The build and benchmark commands are in
`local/closure-value-check-study/reproduce.txt`. The compiler-built
candidate uses base revision `d64ab7015`, compiler input fingerprint
`fdfbe02010d7a320171a3f1f6fd0bb888272912a`, and editor input fingerprint
`1f9dca95a52242bdb13142670d63b1b24e367b8c`. The retained editor,
isolated rewrite, and compiler-built main Wasm SHA-256 hashes are
`33c2a53b16083cc98e0a53e59155721ddfbe0c341bc580df939dab5d7d95ff06`,
`c07ae97c4d17e6f35603c871d83ce7dfb461d4699abfbf7e897c4a8d3a905928`, and
`9814d59bd343e557f55c17f19b3a4f397031672948784b5c4b9b936f60fb123a`.

### Isolated comparison

Playwright-managed Chromium 149.0.7827.55 ran seven cold and seven warm
pairs on the Apple M4 Pro using pre-encoded Brotli loopback responses.
Pair order alternated. Each sample had a fresh browser process, with a
priming navigation before warm reloads. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Closure checks elided |
| --- | ---: | ---: |
| Cold input ready | 862.1 [844.6–1,112.3] | 854.7 [845.0–879.8] |
| Cold geometry ready | 867.1 [849.8–1,121.7] | 859.7 [850.1–885.6] |
| Cold explicit Wasm compile | 33.5 [32.7–36.2] | 33.4 [32.8–34.4] |
| Cold initialization callback | 716.2 [698.0–752.3] | 704.6 [692.3–731.1] |
| Cold first typed key to export | 27.7 [24.6–31.6] | 26.2 [24.6–27.3] |
| Warm input ready | 257.6 [249.7–274.0] | 259.5 [249.9–281.4] |
| Warm initialization callback | 128.0 [126.0–135.3] | 129.4 [125.4–142.1] |
| Warm first typed key to export | 27.6 [24.6–33.8] | 25.2 [23.8–27.0] |

Input readiness improved in three of seven cold pairs and three of seven
warm pairs. The median paired change was 5.7 ms slower cold and 9.0 ms
slower warm. Cold initialization was 4.5 ms slower at the paired median.
The served Brotli main Wasm fell from 2,252,176 to 2,233,942 bytes.
All 28 ordinary runs and both profile runs passed input, geometry, typed
export and preview checks.

One cold trace per build captured 36,411 baseline compilation events
during application initialization. V8 compiled 465 of the 655 affected
functions during that window. Those functions contained 3,449 of the
removed checks and lost 27,463 bytes of function bodies. Timings below
are from the separate traces, in milliseconds.

| Compilation during application initialization | Current editor | Closure checks elided |
| --- | ---: | ---: |
| Baseline compilation in the 465 affected functions | 180.224 | 167.060 |
| Baseline compilation in all functions | 434.515 | 403.696 |
| Enclosing lazy compilation time | 588.717 | 547.198 |

### Compiler-built comparison

Five additional cold pairs compared the retained editor and the rebuilt
compiler artifact. The table includes the rebuild's other emission
differences. Timings are milliseconds as median [minimum–maximum].

| Endpoint | Current editor | Compiler rebuild |
| --- | ---: | ---: |
| Cold input ready | 899.1 [851.6–1,094.0] | 864.4 [846.2–872.3] |
| Cold geometry ready | 905.1 [857.3–1,103.2] | 869.6 [852.0–877.6] |
| Cold explicit Wasm compile | 33.9 [32.8–40.5] | 32.8 [32.7–33.8] |
| Cold initialization callback | 735.9 [703.1–745.2] | 713.4 [701.6–722.9] |
| Cold first typed key to export | 28.4 [26.8–30.6] | 25.4 [24.9–29.1] |

Three of five input-readiness pairs improved, with a median paired
improvement of 34.7 ms. The rebuilt Brotli main Wasm was 2,235,150 bytes.
Separate cold profiles measured 407.985 → 433.940 ms of baseline
compilation during application initialization. All ten ordinary runs and
both profile runs passed.

The raw results and function-level profile summaries are under
`local/closure-value-check-study/comparison-isolated/` and
`local/closure-value-check-study/comparison-compiler/`.

## Shared result local in entry initializer helpers

The compiler records the temporary for each single-target top-level
definition. After partitioning the initializers, the batch emitter reuses
one local for definitions whose Wasm block directly assigns the temporary
and reads it in the following boxed store. The assignment and read occur
in the same block, so each use initializes the non-null reference locally
and the helper can omit the undefined prefills. The RHS, boxed target, and
existing value check keep their original instruction order. Zero- and
multiple-target definitions use their own result locals.

The independent diagnostic rewrite of the retained editor shares 16,420
result assignments in 139 of 142 entry helpers. It removes 16,281
declarations and 16,420 prefills while preserving all 104,168 single-value
and 431 multiple-value checks in the main Wasm. The diagnostic changes
only the code section and shrinks it by 82,269 bytes, from 21,249,105 to
21,166,836 bytes for the full module. The comparison retains the original
initializer batches and Wasm function indices.

The split and monolithic regression runs verify 260 sequential boxed
definitions across multiple helpers. Each RHS reads the previous boxed
value and advances a counter exactly once. The runs also check successful
zero- and two-target definitions, and the errors when an indirect RHS
returns zero or two values to a single target. The initializer batching and
bootstrap tests pass. The broader compiler and module-bridge ABI run
reports the same 11 closure-analysis assertion failures as the retained
compiler.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
node test/run-known-closure-single-value.mjs "$racket" local/entry-result-scratch-study/test-split split
node test/run-known-closure-single-value.mjs "$racket" local/entry-result-scratch-study/test-monolithic monolithic
```

The compiler rebuild has the same scratch-local and value-check counts.
Its main Wasm is 21,197,044 bytes, with other emission differences
including reordered function indices. The rebuild uses base revision
`555f1acef`, compiler input fingerprint
`c76ef65f749fd472aafe726b7d0795ac56dab3df`, and editor input fingerprint
`1f9dca95a52242bdb13142670d63b1b24e367b8c`. The retained editor and compiler
rebuild main Wasm SHA-256 hashes are
`9814d59bd343e557f55c17f19b3a4f397031672948784b5c4b9b936f60fb123a` and
`19ada7278d35ebb3de49a950be33dd3c7b27ecc58ae98aae588fceb3dd4d3f28`.
The build, benchmark, and audit commands are in
`local/entry-result-scratch-study/reproduce.txt`.

### Isolated comparison

Playwright-managed Chromium 149.0.7827.55 ran seven cold and seven warm
pairs on the Apple M4 Pro with pre-encoded Brotli loopback responses. Each
sample used a fresh browser process, with a priming navigation before warm
reloads. Pair order alternated. Timings are milliseconds as median
[minimum–maximum].

| Endpoint | Current editor | Shared result local |
| --- | ---: | ---: |
| Cold input ready | 868.4 [849.2–1,101.9] | 838.5 [820.9–848.3] |
| Cold geometry ready | 873.8 [854.3–1,109.3] | 844.1 [826.0–854.0] |
| Cold explicit Wasm compile | 33.9 [32.7–35.7] | 33.4 [32.9–35.1] |
| Cold initialization callback | 718.7 [700.0–753.6] | 687.8 [673.3–699.5] |
| Cold first typed key to export | 26.3 [25.1–30.3] | 26.9 [25.4–31.7] |
| Warm input ready | 270.1 [253.6–298.7] | 266.6 [256.5–285.9] |
| Warm initialization callback | 132.3 [127.8–142.3] | 133.5 [129.6–143.8] |

All seven cold pairs improved input readiness and initialization callback
time. The median paired improvements were 25.4 ms and 28.7 ms,
respectively. Warm input readiness improved in three pairs, with a median
paired change of 2.9 ms slower. The Brotli main Wasm body fell from
2,235,150 to 2,232,975 bytes. All 28 ordinary and six profiled runs passed
input, geometry, typed export, and preview checks.

Three separate cold profile pairs each recorded 36,411 baseline
compilation events during application initialization. Timings are
milliseconds as median [minimum–maximum].

| Compilation during application initialization | Current editor | Shared result local |
| --- | ---: | ---: |
| Baseline compilation in 139 affected helpers | 61.238 [60.388–61.418] | 38.675 [38.129–40.565] |
| Baseline compilation in all 142 helpers | 65.762 [64.848–65.961] | 43.294 [42.494–45.252] |
| Baseline compilation in all functions | 404.046 [396.863–406.791] | 387.533 [380.452–398.465] |
| Enclosing lazy compilation time | 555.828 [536.074–559.911] | 538.167 [530.853–550.346] |

The affected helpers used 36.8% less baseline compilation time by group
medians. Across the three pairs, the median improvements were 22.259 ms
in those helpers and 16.411 ms across application initialization.

### Compiler-built comparison

Five cold pairs compared the same retained editor with the compiler
rebuild. The comparison includes the rebuild's other emission
differences. Timings are milliseconds as median [minimum–maximum].

| Endpoint | Current editor | Compiler rebuild |
| --- | ---: | ---: |
| Cold input ready | 865.4 [843.2–1,121.4] | 845.8 [813.2–873.1] |
| Cold geometry ready | 871.0 [848.4–1,129.2] | 850.9 [819.2–878.1] |
| Cold explicit Wasm compile | 33.9 [32.4–37.3] | 33.1 [32.5–35.4] |
| Cold initialization callback | 714.3 [698.6–782.6] | 694.8 [666.2–715.6] |

Four of five cold input-readiness pairs improved, with a median paired
improvement of 33.8 ms. The rebuilt Brotli main Wasm was 2,225,303 bytes.
Across three cold profile pairs, median baseline compilation was
61.068 → 37.761 ms in the affected helpers and 401.624 → 377.171 ms
across application initialization. All ten ordinary and six profiled runs
passed.

The raw results and function-level profile summaries are under
`local/entry-result-scratch-study/comparison-isolated/` and
`local/entry-result-scratch-study/comparison-compiler/`.

## Direct bridge operations in entry initializer helpers

After batching top-level initializers, code generation recognizes an exact
zero-argument startup call to an exported module-bridge thunk. It emits
the cell creation, checked cell read, or boxed alias read in the entry
helper. The helper still allocates the empty argument array after its
allocation probe, sets the original debug procedure name and value, and
runs the invocation probe before the bridge operation. The result uses
the existing single-value check and boxed store. The fixed call operands
prove the thunk's arity guard and unused environment load can be skipped
on this path. The exported wrapper retains its body and arity guard.
Calls that carry out module instantiation or other work retain their
original call path.

The isolated rewrite bypasses 16,101 calls in 139 entry helpers. They
comprise 8,101 cell allocations, 7,976 checked cell reads, and 24 boxed
alias reads. Only the main Wasm code section changes. All exported
functions and function indices are preserved, as are the 104,168
single-value and 431 multiple-value checks. Inlining increases the
main Wasm from 21,197,044 to 21,759,214 bytes because both the helpers and
the exported wrappers contain the bridge operations.

The compiler rebuild bypasses the same 16,101 calls and retains all
65,223 main Wasm export names and kinds. The rebuilt main Wasm is
21,759,725 bytes and includes other emission differences, including
reordered function indices. The runtime and FFI Wasm bytes match the
retained build.

The compiler rebuild uses base revision `b090be0ab`, compiler input
fingerprint `c53789c9681e9296c3f17282651a2bd1b60a2236`, and editor input
fingerprint `1f9dca95a52242bdb13142670d63b1b24e367b8c`. The retained
editor and compiler rebuild main Wasm SHA-256 hashes are
`19ada7278d35ebb3de49a950be33dd3c7b27ecc58ae98aae588fceb3dd4d3f28` and
`78f946b8308c085f13e7e3562513874d7524028781cc8e2925ead864ffca7fe1`.
Build, audit, and benchmark commands are in
`local/bridge-startup-bypass-study/reproduce.txt`.

The split and monolithic regression runs compare native Racket and Wasm
for a provider with mutable boxed state. They verify the preserved
wrapper exports, arity guards, checked-read operands, probe sequence,
and result stores. A separate watchdog probe in both layouts reaches
the inlined checked read with the original debug label and counters.
Restoring the old call at the probe site reproduces those counters and
the diagnostic, with the wrapper frame in the Wasm stack. The initializer
batching and bootstrap tests pass. The broader compiler and module-bridge
ABI run reports the same 11 closure-analysis assertion failures as the
retained compiler.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
node test/run-module-bridge-startup-bypass.mjs "$racket" local/bridge-startup-bypass-study/test-split split
node test/run-module-bridge-startup-bypass.mjs "$racket" local/bridge-startup-bypass-study/test-monolithic monolithic
```

### Isolated comparison

Playwright-managed Chromium 149.0.7827.55 ran seven cold and seven warm
pairs on the Apple M4 Pro using pre-encoded Brotli loopback responses.
Each sample used a fresh browser process, with a priming navigation
before warm reloads. Pair order alternated. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Direct bridge operations |
| --- | ---: | ---: |
| Cold input ready | 857.0 [850.5–1,145.5] | 810.0 [797.9–820.6] |
| Cold geometry ready | 862.1 [855.6–1,155.1] | 815.1 [803.1–826.3] |
| Cold explicit Wasm compile | 34.7 [32.9–36.1] | 33.7 [33.2–37.2] |
| Cold initialization callback | 701.6 [693.6–733.9] | 653.6 [646.7–667.6] |
| Cold first typed key to export | 28.5 [27.0–49.2] | 27.1 [25.8–32.9] |
| Warm input ready | 274.3 [260.6–303.0] | 257.2 [243.9–278.8] |
| Warm initialization callback | 136.9 [131.4–139.0] | 124.3 [120.8–135.0] |

Input readiness improved in all seven cold and all seven warm pairs.
The median paired improvements were 52.8 ms cold and 16.0 ms warm.
Cold initialization improved by a paired median of 47.7 ms. The Brotli
main Wasm grew from 2,225,303 to 2,258,052 bytes. All 28 ordinary and six
profiled runs passed input, geometry, typed export, and preview checks.

Three separate cold profile pairs recorded 36,411 → 20,310 baseline
compilation events during application initialization. Of those,
16,099 → 0 events matched the retained wrappers unambiguously.
Three events in the baseline and one in the candidate had ambiguous
function index and body size pairs. Timings are milliseconds as median
[minimum–maximum].

| Compilation during application initialization | Current editor | Direct bridge operations |
| --- | ---: | ---: |
| Baseline compilation in matched wrappers | 50.999 [50.615–51.771] | 0.000 [0.000–0.000] |
| Baseline compilation in all entry helpers | 41.768 [41.750–42.655] | 66.528 [66.473–68.341] |
| Baseline compilation in wrappers and entry helpers | 92.767 [92.365–94.426] | 66.528 [66.473–68.341] |
| Baseline compilation in all functions | 376.685 [373.449–379.524] | 351.411 [349.082–358.756] |
| Enclosing lazy compilation time | 523.478 [513.747–525.522] | 444.934 [442.875–453.697] |

The paired median reductions were 26.085 ms for the combined wrapper
and entry-helper baseline compilation, 24.367 ms for application baseline
compilation, and 71.825 ms for the enclosing lazy compilation intervals.

### Compiler-built comparison

Five additional cold pairs compared the retained editor with the
compiler rebuild, including its other emission differences. Timings are
milliseconds as median [minimum–maximum].

| Endpoint | Current editor | Compiler rebuild |
| --- | ---: | ---: |
| Cold input ready | 847.0 [824.5–1,061.2] | 800.8 [791.3–858.1] |
| Cold geometry ready | 852.2 [829.6–1,070.9] | 805.6 [797.0–863.1] |
| Cold explicit Wasm compile | 33.9 [33.1–35.8] | 34.5 [33.1–37.1] |
| Cold initialization callback | 693.3 [678.3–702.5] | 647.9 [630.0–684.4] |

Four of five input-readiness pairs improved, with a median paired
improvement of 43.7 ms. The rebuilt Brotli main Wasm was 2,247,824 bytes.
Across three cold profile pairs, baseline compilation was
96.311 → 66.896 ms in the wrappers and entry helpers together and
385.848 → 351.265 ms across application initialization. All ten ordinary
and six profiled runs passed.

The raw results and function-level profile summaries are under
`local/bridge-startup-bypass-study/comparison-isolated/` and
`local/bridge-startup-bypass-study/comparison-compiler/`.

## Definite assignment in module initializers

The compiler marks synthetic undefined prefills for non-null reference
locals in lifted module initializers. The analysis walks the remaining
prologue and folded Wasm body in evaluation order. A write establishes
assignment after its operands finish. Nested control frames inherit
assignment facts and discard new facts on exit, matching Wasm's
non-defaultable local validation. Exception regions use the assignments
proved before entry. A prefill is removed when every read has a proved
write. Local declarations, explicit initializers, and recursive-binding
placeholder stores stay in their original positions.

The isolated rewrite removes 9,979 of 16,374 synthetic prefills across
156 of the 222 module initializer bodies. It retains the 980 undefined
stores in the bodies, including recursive-binding placeholders. Only the
main Wasm code section changes, and function indices and exports are
preserved. Main Wasm shrinks from 21,759,725 to 21,684,558 bytes.

The compiler rebuild matches the independent proof for every initializer
when paired by bridge binding. Its main Wasm is 21,684,767 bytes and
includes other emission differences, including reordered function indices.
Runtime and FFI Wasm bytes match the retained build.

The split and monolithic fixtures verify ordered effects, a recursive
closure that reads a binding after initialization, and the existing error
when a recursive closure reads it before initialization. The fixture also
checks for a removed prefill and a retained prefill whose write and read
are in sibling Wasm blocks. The definite-assignment, batching, and
bootstrap tests pass. The broader compiler and module-bridge ABI run
reports the same 11 closure-analysis assertion failures as the retained
compiler.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
node test/run-module-init-prefills.mjs "$racket" local/module-init-prefill-study/test-split split
node test/run-module-init-prefills.mjs "$racket" local/module-init-prefill-study/test-monolithic monolithic
```

The compiler rebuild uses base revision `d82e2e202`, compiler input
fingerprint `21499f6a9b3202dd7a629eb53e884a71f890f78d`, and editor input
fingerprint `1f9dca95a52242bdb13142670d63b1b24e367b8c`. The retained
editor and compiler rebuild main Wasm SHA-256 hashes are
`78f946b8308c085f13e7e3562513874d7524028781cc8e2925ead864ffca7fe1` and
`954da09a12623dc15f340d0ce014e5b872b3619d943d79e2af34934b03156cbc`.
Build, audit, and benchmark commands are in
`local/module-init-prefill-study/reproduce.txt`.

### Isolated comparison

Playwright-managed Chromium 149.0.7827.55 ran seven cold and seven warm
pairs on the Apple M4 Pro using pre-encoded Brotli loopback responses.
Each sample used a fresh browser process, with a priming navigation
before warm reloads. Pair order alternated. The cold lane and the first
five warm observations overlapped a compiler regression test process.
Timings are milliseconds as median [minimum–maximum].

| Endpoint | Current editor | Prefills removed |
| --- | ---: | ---: |
| Cold input ready | 825.9 [794.7–1,075.0] | 834.0 [797.0–934.2] |
| Cold geometry ready | 831.2 [800.2–1,085.0] | 839.6 [802.4–939.6] |
| Cold explicit Wasm compile | 33.9 [32.7–38.4] | 35.3 [33.6–46.2] |
| Cold initialization callback | 662.5 [645.9–714.2] | 667.5 [643.9–691.1] |
| Warm input ready | 262.3 [257.2–276.4] | 259.3 [251.9–333.8] |
| Warm initialization callback | 128.9 [123.7–136.5] | 127.9 [122.4–133.8] |

The paired median change in input readiness was 19.4 ms slower cold
and 1.9 ms faster warm. The main Wasm Brotli body grew from 2,247,824 to
2,279,191 bytes. All 28 ordinary and six profiled runs passed input,
geometry, typed export, and preview checks.

Three separate cold profile pairs recorded 20,310 baseline compilation
events in each application initialization. Timings are milliseconds as
median [minimum–maximum].

| Compilation during application initialization | Current editor | Prefills removed |
| --- | ---: | ---: |
| Baseline compilation in the 156 affected module initializers | 137.910 [137.687–138.670] | 138.746 [138.172–139.632] |
| Baseline compilation in all 222 module initializers | 138.389 [138.161–139.155] | 139.240 [138.644–140.208] |
| Baseline compilation in all functions | 356.267 [354.688–356.684] | 361.302 [354.326–361.938] |
| Enclosing lazy compilation time | 450.892 [447.935–451.742] | 453.099 [443.049–456.174] |

The paired median changes were 0.836 ms slower in the affected initializers
and 4.618 ms slower across application initialization.

### Cold repeat

Seven more cold pairs used the same isolated artifacts after the compiler
test process exited. Timings are milliseconds as median
[minimum–maximum].

| Endpoint | Current editor | Prefills removed |
| --- | ---: | ---: |
| Cold input ready | 803.8 [784.5–1,047.9] | 794.8 [771.6–874.2] |
| Cold geometry ready | 808.6 [789.8–1,056.0] | 799.7 [776.8–879.3] |
| Cold explicit Wasm compile | 34.9 [33.3–37.5] | 33.4 [33.2–37.1] |
| Cold initialization callback | 646.9 [638.0–695.0] | 645.6 [625.6–729.8] |

Four of seven pairs improved input readiness. The paired median
improvement was 11.1 ms, with differences ranging from 253.1 ms faster
to 86.3 ms slower. The initialization callback improved by a paired
median of 4.1 ms. All 14 runs passed.

### Compiler-built comparison

Five cold pairs compared the retained editor with the compiler rebuild,
including its other emission differences. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Compiler rebuild |
| --- | ---: | ---: |
| Cold input ready | 811.5 [776.1–1,009.6] | 784.6 [780.0–849.5] |
| Cold geometry ready | 816.9 [780.9–1,017.2] | 790.4 [785.0–854.7] |
| Cold explicit Wasm compile | 33.6 [33.5–36.2] | 33.5 [32.7–38.1] |
| Cold initialization callback | 657.3 [631.0–661.3] | 636.7 [632.8–679.4] |

Three of five cold input-readiness pairs improved, with a median paired
improvement of 19.1 ms. The rebuilt Brotli main Wasm was 2,292,005 bytes.
Across three cold profile pairs, baseline compilation was
140.963 → 135.115 ms in the affected module initializers and
362.827 → 351.162 ms across application initialization. All ten ordinary
and six profiled runs passed.

The browser receipts and profile summaries are in
`local/module-init-prefill-study/comparison-isolated/`,
`local/module-init-prefill-study/comparison-isolated-cold-repeat/`, and
`local/module-init-prefill-study/comparison-compiler/`.

## Deferred interning for private undefined-binding diagnostics

Code generation tracks binding-name symbols used by the undefined-reference
raiser. After bridge startup lowering, it identifies symbols whose generated
globals are used only as arguments to that raiser. The compiler stores those
names as exact UTF-8 bytes in one passive data segment. A failing read passes
its name's byte offset and length to a cold helper. The helper decodes and
interns the name through the existing symbol table, then tail-calls the
original raiser with the canonical symbol. This preserves the exception type,
message, and identifier. Shared names, including console bridge symbols,
continue to use eager interning.

The isolated rewrite packs 7,997 names into 182,187 bytes and redirects
36,416 error sites. It removes the corresponding eager initializers, symbol
globals, and individual data segments. Main Wasm shrinks from 21,684,767 to
21,552,472 bytes. The isolated comparison preserves existing bootstrap
chunk boundaries. A compiler rebuild can repartition those chunks after
the eager instructions disappear.

The split and monolithic regressions verify the exact diagnostic message
and `exn:fail:contract:variable` identifier for an undefined Unicode
binding. A checked read of a bound `unsafe-undefined` value still succeeds.
The console bridge fixture retains eager interning of its shared symbol,
and the module bridge fixture keeps the startup bypass, value checks,
boxed stores, and debug probe order. The focused Racket suite passed 81
checks. The broader compiler and module-bridge ABI run reports the same
11 closure-analysis assertion failures as the retained compiler.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
study=local/lazy-undefined-diagnostics-study
node test/run-checked-global-scratch.mjs "$racket" "$study/test-scratch-split" split
node test/run-checked-global-scratch.mjs "$racket" "$study/test-scratch-monolithic" monolithic
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-bridge-split" split
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-bridge-monolithic" monolithic
```

The compiler rebuild matches all 36,416 binding name and call-site counts
from the independent rewrite. Its main Wasm is 21,551,387 bytes. The
rebuild emits six fewer bootstrap functions and one new private helper,
and includes other emission differences such as reordered function
indices. Runtime and FFI Wasm bytes match the retained build.

The compiler rebuild uses base revision `6be8fdcb8`, compiler input
fingerprint `25cbe238d1a3e0652b507a6fb07b949d4bf103a8`, and editor input
fingerprint `1f9dca95a52242bdb13142670d63b1b24e367b8c`. The retained
editor and compiler rebuild main Wasm SHA-256 hashes are
`954da09a12623dc15f340d0ce014e5b872b3619d943d79e2af34934b03156cbc` and
`f56edf1392be29c48eecfe7b9ecd05735e7a602378a4e5f3a59f312107fbfb75`.
Build, audit, and benchmark commands are in
`local/lazy-undefined-diagnostics-study/reproduce.txt`.

### Isolated comparison

Playwright-managed Chromium 149.0.7827.55 ran seven cold and seven warm
pairs on the Apple M4 Pro using pre-encoded Brotli loopback responses.
Each sample used a fresh browser process, with a priming navigation
before warm reloads. Pair order alternated. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Deferred interning |
| --- | ---: | ---: |
| Cold input ready | 820.3 [802.4–1,024.2] | 806.0 [775.7–832.1] |
| Cold geometry ready | 825.9 [808.0–1,033.1] | 811.8 [781.6–838.6] |
| Cold explicit Wasm compile | 34.2 [32.8–37.8] | 32.7 [32.0–33.9] |
| Cold initialization callback | 662.0 [647.7–680.3] | 653.9 [629.5–672.3] |
| Cold first typed key to export | 27.3 [25.9–43.1] | 28.6 [25.4–32.7] |
| Warm input ready | 263.6 [247.7–280.1] | 262.3 [246.1–302.2] |
| Warm initialization callback | 128.3 [123.5–136.8] | 127.4 [117.7–129.2] |

Six of seven cold input-readiness pairs improved, with a paired median
improvement of 6.9 ms. The cold initialization callback improved by a
paired median of 7.3 ms. Warm input readiness improved in two pairs and
was 7.0 ms slower at the paired median. The main Wasm Brotli body grew
from 2,292,005 to 2,292,984 bytes. All 28 ordinary and six profiled runs
passed input, geometry, typed export, and preview checks.

Three separate cold profile pairs measured compilation during the
initialization callback. Timings are milliseconds as median
[minimum–maximum].

| Profile endpoint | Current editor | Deferred interning |
| --- | ---: | ---: |
| Baseline compilation in seven original diagnostic chunks | 7.282 [7.216–7.501] | 1.037 [1.020–1.046] |
| Baseline compilation in all bootstrap functions | 80.010 [78.150–81.838] | 72.668 [72.617–77.562] |
| Elapsed time from entry to application initialization | 129.577 [124.818–133.308] | 116.695 [116.070–127.090] |
| Baseline compilation in the full callback | 437.633 [424.236–440.466] | 428.870 [420.974–429.778] |
| Enclosing lazy compilation time in the full callback | 545.512 [529.034–549.763] | 530.814 [521.926–535.490] |

The paired median reductions were 6.262 ms in the original diagnostic
chunks, 5.533 ms across bootstrap function compilation, and 8.763 ms in
the full callback baseline compilation. The private error helper had zero
compilation events during successful startup.

### Compiler-built comparison

Five cold pairs compared the retained editor with the compiler rebuild,
including its other emission differences. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Compiler rebuild |
| --- | ---: | ---: |
| Cold input ready | 810.3 [801.0–1,009.1] | 808.4 [802.0–814.0] |
| Cold geometry ready | 815.4 [806.5–1,016.5] | 814.1 [807.8–819.6] |
| Cold explicit Wasm compile | 33.6 [32.9–36.2] | 33.8 [33.1–35.8] |
| Cold initialization callback | 658.2 [656.8–666.8] | 652.0 [649.3–655.2] |

Three of five cold input-readiness pairs improved, with a median paired
improvement of 7.6 ms. The initialization callback improved in all five
pairs, by a paired median of 6.7 ms. The rebuilt Brotli main Wasm was
2,284,369 bytes. Across three cold profile pairs, baseline compilation
was 79.880 → 75.398 ms in bootstrap functions and 450.249 → 435.790 ms
in the full initialization callback. The number of compiled bootstrap
functions fell from 81 to 75. All ten ordinary and six profiled runs
passed.

The browser receipts and profile summaries are under
`local/lazy-undefined-diagnostics-study/comparison-isolated/` and
`local/lazy-undefined-diagnostics-study/comparison-compiler/`.

## Direct cell operations inside linklet initializers

Code generation recognizes exact nullary calls from lifted linklet
initializers to the exported cell-read and cell-constructor wrappers.
Each call becomes a result block that allocates the original empty argument
array, runs the original debug updates and invocation probe, and performs
the same runtime cell operation. A dedicated local in each affected read
initializer holds the checked boxed load. It is assigned before its check
and read. Diagnostic lowering still uses the original binding name. The
surrounding assignments, value-count checks, and boxed stores retain their
order. The exported wrappers keep their original bodies. A failure in
the copied boxed load has the linklet initializer's Wasm frame and the
original binding name and debug label.

The isolated rewrite bypasses 4,186 checked cell-read calls and 188
cell-constructor calls across 116 of the 222 linklet initializers. The
checked reads keep their `$module-variable-ref/no-check` call, including
that primitive's type and undefined checks. Only the 116 initializer
bodies change in the Wasm code section. Function indices and exports stay
the same. Main Wasm grows from 21,551,387 to 21,792,049 bytes because the
operations also appear in the retained wrappers.

The split and monolithic regressions exercise both exact wrapper shapes
inside linklet initializers. They compare native Racket and Wasm output and
check retained exports and arity guards, lazy undefined-binding diagnostics,
value checks, and allocation and invocation probe order. The focused
Racket suite passed 21 checks. The broader compiler and module-bridge ABI
run reports the same 11 closure-analysis assertion failures as the retained
compiler.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
study=local/linklet-cell-wrapper-study
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-split" split
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-monolithic" monolithic
```

The compiler rebuild matches the independent proof for each linklet
binding. Its main Wasm is 21,793,431 bytes and includes other emission
differences such as reordered function indices. All 65,223 Wasm export
names and kinds are preserved. Runtime and FFI Wasm bytes match the retained
build. The rebuild uses base revision
`89c7842d8`, compiler input fingerprint
`4a55195ba00a5c93cb4089650c9d8959991fe796`, and editor input fingerprint
`1f9dca95a52242bdb13142670d63b1b24e367b8c`.

The retained editor and compiler rebuild main Wasm SHA-256 hashes are
`f56edf1392be29c48eecfe7b9ecd05735e7a602378a4e5f3a59f312107fbfb75` and
`70a081726102a128330b65e985d25eb1885daa9a17e735b420881724b95fd42a`.
Build, audit, and benchmark commands are in
`local/linklet-cell-wrapper-study/reproduce.txt`.

### Isolated comparison

Playwright-managed Chromium 149.0.7827.55 ran seven cold and seven warm
pairs on the Apple M4 Pro using pre-encoded Brotli loopback responses.
Each sample used a fresh browser process, with a priming navigation
before warm reloads. Pair order alternated. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Linklet wrapper bypass |
| --- | ---: | ---: |
| Cold input ready | 794.1 [766.3–1,015.6] | 784.0 [765.0–813.1] |
| Cold geometry ready | 799.5 [771.9–1,024.2] | 790.3 [770.0–819.3] |
| Cold explicit Wasm compile | 33.6 [32.5–35.8] | 33.0 [32.2–34.2] |
| Cold initialization callback | 639.4 [619.3–663.5] | 634.2 [617.3–654.0] |
| Cold first typed key to export | 28.2 [25.6–44.7] | 27.3 [25.0–28.2] |
| Warm input ready | 260.5 [248.6–272.4] | 255.2 [243.1–265.9] |
| Warm initialization callback | 124.6 [121.5–128.9] | 121.4 [114.3–127.4] |

Input readiness improved in four of seven cold pairs and six of seven
warm pairs. The paired median improvements were 3.8 ms cold and 5.5 ms
warm. The cold initialization callback improved by a paired median of
8.7 ms. The main Wasm Brotli body grew from 2,284,369 to 2,305,111 bytes.
All 28 ordinary and six profiled runs passed input, geometry, typed export,
and preview checks.

Three separate cold profile pairs each recorded 20,310 → 15,936 baseline
compilation events during application initialization. All 4,374 selected
wrappers were uniquely attributed in the baseline and zero compiled in
the optimized startup. Timings are milliseconds as median
[minimum–maximum].

| Profile endpoint | Current editor | Linklet wrapper bypass |
| --- | ---: | ---: |
| Baseline compilation in selected wrappers | 15.709 [15.484–15.922] | 0.000 [0.000–0.000] |
| Baseline compilation in 116 affected initializers | 132.078 [131.809–133.175] | 153.385 [153.248–154.538] |
| Baseline compilation in all initializers and selected wrappers | 150.995 [150.967–152.628] | 156.981 [156.780–158.113] |
| Baseline compilation in all application initialization functions | 343.664 [343.292–348.104] | 359.358 [352.715–360.295] |
| Enclosing lazy compilation time in application initialization | 436.317 [433.662–441.050] | 437.286 [434.043–448.261] |

The paired median increases were 21.363 ms for the affected initializer
bodies, 5.785 ms for all initializer bodies and the selected wrappers,
and 11.254 ms across application baseline compilation. The paired median
change in enclosing lazy compilation was 0.381 ms slower.

### Compiler-built comparison

Five cold pairs compared the retained editor with the compiler rebuild,
including its other emission differences. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Compiler rebuild |
| --- | ---: | ---: |
| Cold input ready | 790.8 [761.1–1,011.1] | 781.1 [763.5–822.3] |
| Cold geometry ready | 796.1 [767.1–1,020.2] | 786.2 [768.9–828.3] |
| Cold explicit Wasm compile | 32.9 [32.5–35.6] | 33.1 [32.6–34.5] |
| Cold initialization callback | 635.0 [616.2–657.7] | 629.8 [619.1–663.7] |

Three of five input-readiness pairs improved, with a paired median
improvement of 1.7 ms. The initialization callback was 6.0 ms slower at
the paired median. The rebuilt Brotli main Wasm was 2,288,755 bytes.
Across three cold profile pairs, combined initializer and selected wrapper
baseline compilation was 153.921 → 160.659 ms, and all application baseline
compilation was 354.048 → 367.872 ms. All ten ordinary and six profiled
runs passed.

Browser receipts and profile summaries are under
`local/linklet-cell-wrapper-study/comparison-isolated/` and
`local/linklet-cell-wrapper-study/comparison-compiler/`.

## One store for checked single-value linklet bindings

For ordinary single-target `let-values` in lifted linklet initializers,
code generation checks whether the raw RHS is assigned directly to a
local and then read back for the single-value check. It folds that check
into the assignment. The RHS still runs once in its original position,
and the same check raises on a wrong value count. The assignment stores
the checked result into the fresh local. The enclosing Wasm block and
the initialization order stay in place. Recursive, zero-target, and
multiple-target bindings and boxed stores retain their existing code
generation. Compiled provider fragments use cache version 12 so cached
WAT is regenerated.

The isolated rewrite fuses 12,459 pairs across all 222 linklet
initializers. It preserves all 104,168 single-value checks, 431
multiple-value checks, and 7,375 undefined-valued stores in those
initializers. Only the 222 initializer bodies change in the Wasm code
section. Function indices and exports are preserved. Main Wasm shrinks
from 21,793,431 to 21,730,820 bytes.

The split and monolithic fixtures verify ordered effects, recursive
placeholders, and `exn:fail:contract:arity` when a single-target RHS returns
zero or two values. The bridge fixture verifies that checked cell reads,
probe order, and exports survive the fusion. The focused Racket suite passed
27 checks. The broader compiler and module-bridge ABI run reported the
same 11 closure-analysis assertion failures as the retained compiler.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
study=local/linklet-value-store-fusion-study
node test/run-module-init-prefills.mjs "$racket" "$study/test-split" split
node test/run-module-init-prefills.mjs "$racket" "$study/test-monolithic" monolithic
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-bridge-split" split
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-bridge-monolithic" monolithic
```

The compiler rebuild matches the independent rewrite for every linklet
binding and retains all 65,223 Wasm export names and kinds. Its main Wasm
is 21,730,990 bytes and includes other emission differences such as
reordered function indices. The rebuild uses base revision `f94edbded`,
compiler input fingerprint `25a4cbb4a3b961a1264cd6b9f675ba6e3a8f2bf8`,
and editor input fingerprint `1f9dca95a52242bdb13142670d63b1b24e367b8c`.

The retained editor and compiler rebuild main Wasm SHA-256 hashes are
`70a081726102a128330b65e985d25eb1885daa9a17e735b420881724b95fd42a` and
`cc9ea7c156a408507ce5bdb0f0db9aa90c78509a34d6330e351aaecc5e0d9bac`.
Build, audit, and benchmark commands are in
`local/linklet-value-store-fusion-study/reproduce.txt`.

### Isolated comparison

Playwright-managed Chromium 149.0.7827.55 ran seven cold and seven warm
pairs on the Apple M4 Pro using pre-encoded Brotli loopback responses.
Each sample used a fresh browser process, with a priming navigation
before warm reloads. Pair order alternated. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Fused store |
| --- | ---: | ---: |
| Cold input ready | 801.2 [759.2–1,028.6] | 776.7 [756.9–805.1] |
| Cold geometry ready | 806.8 [764.5–1,037.6] | 781.6 [762.1–810.2] |
| Cold explicit Wasm compile | 33.8 [32.7–39.4] | 33.0 [32.7–35.1] |
| Cold initialization callback | 631.5 [616.8–663.8] | 623.5 [614.7–657.8] |
| Cold first typed key to export | 26.7 [24.7–36.5] | 24.6 [24.2–29.9] |
| Warm input ready | 256.5 [240.9–263.5] | 255.2 [237.9–267.1] |
| Warm initialization callback | 125.7 [117.6–135.5] | 121.3 [116.4–126.9] |

Input readiness improved in six of seven cold pairs and four of seven
warm pairs. The paired median improvements were 23.6 ms cold and 6.5 ms
warm. The cold initialization callback improved by a paired median of
6.2 ms. Main Wasm Brotli bytes fell from 2,288,755 to 2,280,109. All 28
ordinary and six profiled runs passed input, geometry, typed export, and
preview checks.

Three separate cold profile pairs recorded 15,936 baseline compilation
events in each application initialization. Timings are milliseconds as
median [minimum–maximum].

| Profile endpoint | Current editor | Fused store |
| --- | ---: | ---: |
| Baseline compilation in all 222 linklet initializers | 158.583 [155.394–161.433] | 158.959 [155.804–160.763] |
| Baseline compilation in all application initialization functions | 358.018 [348.519–364.192] | 358.402 [350.645–366.334] |
| Enclosing lazy compilation time in application initialization | 438.226 [428.444–444.918] | 437.938 [429.532–448.080] |

The paired median changes were 0.376 ms slower in the linklet
initializers, 2.126 ms slower across application baseline compilation,
and 1.088 ms slower in enclosing lazy compilation time.

### Compiler-built comparison

Five cold pairs compared the retained editor with the compiler rebuild,
including its other emission differences. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Compiler rebuild |
| --- | ---: | ---: |
| Cold input ready | 815.4 [759.0–1,005.2] | 793.1 [762.0–797.7] |
| Cold geometry ready | 820.8 [764.1–1,013.7] | 798.9 [767.0–803.5] |
| Cold explicit Wasm compile | 34.8 [33.1–36.2] | 33.0 [32.9–33.8] |
| Cold initialization callback | 646.5 [616.0–658.6] | 643.1 [615.4–644.9] |

Four of five cold input-readiness pairs improved, with a median paired
improvement of 22.6 ms. The paired median improvement in the cold
initialization callback was 13.4 ms. The rebuilt Brotli main Wasm was
2,276,220 bytes. Across three cold profile pairs, baseline compilation
was 159.756 → 159.203 ms in the linklet initializers and
360.141 → 362.364 ms across application initialization. All ten ordinary
and six profiled runs passed.

Browser receipts and profile summaries are under
`local/linklet-value-store-fusion-study/comparison-isolated/` and
`local/linklet-value-store-fusion-study/comparison-compiler/`.

## Discarded empty argument arrays in entry helpers

An inlined bridge operation in an entry helper no longer creates the
empty `$Args` array that its wrapper would have received. The operation
keeps the original allocation tick before the debug-name update,
current-procedure update, invocation tick, and bridge operation. The
probe still counts the logical allocation at the same point for debug
budgets. Boxed stores and value-count checks keep their original order.
The separate linklet-initializer bypass retains its allocation, as do
ordinary calls that pass arguments to a callee.

The isolated rewrite removes 16,101 discarded arrays across 139 of the
142 entry helpers. It preserves the 4,374 discarded allocations in the
linklet initializers, every value-count check, and the order of the debug
probes in each helper. Only those 139 Wasm function bodies change. Main
Wasm shrinks from 21,730,990 to 21,586,079 bytes. Function indices and
exports are preserved.

The split and monolithic bridge regression runs verify the standalone
entry allocation probe, the complete probe sequence, and the retained
array allocation in linklet initializers. A watchdog probe also compares
the new output against a control that restores the seven discarded arrays
in its fixture. Both trap at `label.98` with three argument-array probes
and two invocation probes. The focused Racket suite passed 21 checks.
The broader compiler and module-bridge ABI run reported the same 11
closure-analysis assertion failures as the retained compiler.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
study=local/entry-discarded-args-study
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-split" split
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-monolithic" monolithic
```

The compiler rebuild matches all 16,101 rewrites and the original probe
order per entry helper. It retains all 65,223 Wasm export names and kinds.
Main Wasm is 21,584,999 bytes and includes other emission differences,
including reordered function indices. Runtime and FFI Wasm bytes match
the retained build.

The rebuild uses base revision `f6963542f`, compiler input fingerprint
`2cf8992b3ca4a975aa32ffdb9b6d956c5110b755`, and editor input fingerprint
`1f9dca95a52242bdb13142670d63b1b24e367b8c`. The retained editor and compiler
rebuild main Wasm SHA-256 hashes are
`cc9ea7c156a408507ce5bdb0f0db9aa90c78509a34d6330e351aaecc5e0d9bac` and
`ba510ca9ff0b3e26f0d28d70a9c16dd76181fd58bc6c0f0723678627669586e8`.
Build, audit, and benchmark commands are in
`local/entry-discarded-args-study/reproduce.txt`.

### Isolated comparison

Playwright-managed Chromium 149.0.7827.55 ran seven cold and seven warm
pairs on the Apple M4 Pro using pre-encoded Brotli loopback responses.
Each sample used a fresh browser process, with a priming navigation
before warm reloads. Pair order alternated. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Discarded arrays removed |
| --- | ---: | ---: |
| Cold input ready | 767.5 [751.7–1,013.3] | 762.2 [755.2–800.1] |
| Cold geometry ready | 772.8 [756.7–1,021.6] | 768.4 [760.1–805.9] |
| Cold explicit Wasm compile | 33.0 [31.9–35.6] | 32.8 [32.6–33.1] |
| Cold initialization callback | 621.2 [611.0–668.2] | 618.8 [609.2–652.2] |
| Cold first typed key to export | 25.2 [23.8–29.0] | 27.8 [24.7–41.8] |
| Warm input ready | 243.8 [238.2–251.2] | 245.7 [235.6–274.4] |
| Warm initialization callback | 119.4 [115.6–121.7] | 119.4 [115.7–130.3] |

Input readiness improved in four of seven cold pairs and four of seven
warm pairs. The paired median improvements were 12.3 ms cold and 2.6 ms
warm. The cold initialization callback improved by a paired median of
10.8 ms. Main Wasm Brotli bytes grew from 2,276,220 to 2,280,211. All 28
ordinary and six profiled runs passed input, geometry, typed export, and
preview checks.

Three separate cold profile pairs recorded 15,936 baseline compilation
events in each application initialization. Timings are milliseconds as
median [minimum–maximum].

| Profile endpoint | Current editor | Discarded arrays removed |
| --- | ---: | ---: |
| Baseline compilation in 139 affected entry helpers | 60.156 [59.076–60.565] | 57.317 [56.358–57.435] |
| Baseline compilation in all 142 entry helpers | 64.178 [63.102–64.591] | 61.517 [60.339–61.832] |
| Baseline compilation in all application initialization functions | 355.206 [351.254–357.638] | 347.323 [343.015–349.859] |
| Enclosing lazy compilation time in application initialization | 434.270 [429.928–440.885] | 425.203 [421.983–426.603] |

All three pairs improved in the affected helpers, with a median paired
reduction of 2.839 ms. The paired median reductions were 7.883 ms across
application baseline compilation and 9.067 ms in enclosing lazy
compilation time.

### Compiler-built comparison

Five cold pairs compared the retained editor with the compiler rebuild,
including its other emission differences. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Compiler rebuild |
| --- | ---: | ---: |
| Cold input ready | 780.1 [759.1–1,008.1] | 765.5 [748.4–781.4] |
| Cold geometry ready | 785.5 [764.7–1,015.8] | 771.7 [753.5–786.6] |
| Cold explicit Wasm compile | 32.7 [32.1–37.5] | 33.0 [32.3–33.3] |
| Cold initialization callback | 629.1 [615.2–668.1] | 619.5 [607.2–633.2] |

Three of five cold input-readiness pairs improved, with a paired median
improvement of 14.6 ms. The cold initialization callback improved by a
paired median of 12.7 ms. The rebuilt Brotli main Wasm was 2,311,470 bytes.
Across three cold profile pairs, baseline compilation was
59.219 → 56.839 ms in the affected entry helpers and
349.050 → 348.112 ms across application initialization. All ten ordinary
and six profiled runs passed.

Browser receipts and profile summaries are under
`local/entry-discarded-args-study/comparison-isolated/` and
`local/entry-discarded-args-study/comparison-compiler/`.

## Single-value checks after entry cell creation

An entry helper can store the result of a proven `$module-variable-make`
call directly into its boxed binding. The primitive still validates the
symbol argument and returns a `$ModuleVariable` struct on success. The
single-value check would return that struct unchanged. The helper keeps
the original allocation and invocation probes, constructor call, result
assignment, and boxed store in order. Reads, aliases, and linklet
initializer calls retain their result checks.

The isolated rewrite removes 8,101 single-value checks across 119 of
142 entry helpers. Main Wasm shrinks from 21,584,999 to 21,560,696 bytes.
Only the affected helper bodies change. Function indices, exports, the
87,949 single-value checks outside entry helpers, and all 431 multiple-
value checks are preserved. The rewritten helpers keep every boxed store
and the same allocation and invocation probe order.

The split and monolithic fixtures check the direct constructor stores,
retained read and alias checks, original primitive operands, probe order,
and exports. A separate negative probe supplies the fixnum `17` at an
optimized constructor site and compares with a control that restores the
result check. Both report the same `module-variable-make` contract error
with expected `symbol?` and given `17`. The focused Racket suite passed 21
checks. The broader compiler and module-bridge ABI run reported the same
11 closure-analysis assertion failures as the retained compiler.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
study=local/entry-cell-value-check-study
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-split" split
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-monolithic" monolithic
```

The compiler rebuild matches the isolated rewrite at all 8,101 sites and
retains all 65,223 Wasm export names and kinds. Main Wasm is 21,563,630
bytes and includes other emission differences, including reordered
function indices. Runtime and FFI Wasm bytes match the retained build.

The rebuild uses base revision `efabc7706`, compiler input fingerprint
`370ca5e2c28389ad7e9d0f649f7ae0adad6b44a2`, and editor input fingerprint
`1f9dca95a52242bdb13142670d63b1b24e367b8c`. The retained editor and compiler
rebuild main Wasm SHA-256 hashes are
`ba510ca9ff0b3e26f0d28d70a9c16dd76181fd58bc6c0f0723678627669586e8` and
`104ab1973bc970ee54ba5e1940b5ceaa2bcb41884d4cb2a17b6b9eb124eb921f`.
Build, audit, and benchmark commands are in
`local/entry-cell-value-check-study/reproduce.txt`.

### Isolated comparison

Playwright-managed Chromium 149.0.7827.55 ran seven cold and seven warm
pairs on the Apple M4 Pro using pre-encoded Brotli loopback responses.
Each sample used a fresh browser process, with a priming navigation
before warm reloads. Pair order alternated. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Constructor checks removed |
| --- | ---: | ---: |
| Cold input ready | 778.5 [745.9–1,057.6] | 769.2 [746.9–807.9] |
| Cold geometry ready | 783.6 [751.3–1,066.9] | 774.2 [751.8–813.7] |
| Cold explicit Wasm compile | 32.9 [32.3–35.0] | 32.9 [32.4–35.9] |
| Cold initialization callback | 629.9 [606.2–688.0] | 617.9 [604.9–647.0] |
| Cold first typed key to export | 27.2 [24.0–30.5] | 26.3 [23.9–29.5] |
| Warm input ready | 248.2 [234.8–327.1] | 240.4 [233.7–252.0] |
| Warm initialization callback | 122.5 [113.6–125.5] | 119.0 [114.4–123.0] |

Input readiness improved in five of seven cold pairs and six of seven
warm pairs. The paired median improvements were 4.4 ms cold and 8.4 ms
warm. The cold initialization callback improved by a paired median of
8.5 ms. Main Wasm Brotli bytes grew from 2,311,470 to 2,311,766. All 28
ordinary and six profiled runs passed input, geometry, typed export, and
preview checks.

Three separate cold profile pairs recorded 15,936 baseline compilation
events in each application initialization. Timings are milliseconds as
median [minimum–maximum].

| Profile endpoint | Current editor | Constructor checks removed |
| --- | ---: | ---: |
| Baseline compilation in 119 affected entry helpers | 48.400 [48.290–49.184] | 45.651 [45.379–46.259] |
| Baseline compilation in all 142 entry helpers | 60.860 [60.550–61.673] | 58.242 [57.672–58.801] |
| Baseline compilation in all application initialization functions | 346.785 [341.036–347.138] | 347.040 [341.339–348.171] |
| Enclosing lazy compilation time in application initialization | 421.844 [414.431–424.736] | 425.890 [417.638–430.929] |

The affected helpers compiled faster in all three pairs, with a median
paired reduction of 2.911 ms. Across application initialization, baseline
compilation was 0.303 ms slower at the paired median and enclosing lazy
compilation was 4.046 ms slower.

### Compiler-built comparison

Five ordinary cold pairs and three separate cold profile pairs compared
the compiler rebuild with the same retained editor. Timings are
milliseconds as median [minimum–maximum]. The last column shows the
median of the differences within pairs.

| Endpoint | Current editor | Compiler rebuild | Paired change |
| --- | ---: | ---: | ---: |
| Cold input ready | 773.2 [747.0–984.6] | 762.6 [754.8–771.1] | −2.6 |
| Cold geometry ready | 778.1 [752.9–992.5] | 767.8 [759.7–777.2] | −1.5 |
| Cold explicit Wasm compile | 32.6 [32.4–35.9] | 32.3 [31.5–32.6] | −1.1 |
| Cold initialization callback | 626.1 [604.4–626.9] | 620.4 [612.3–630.5] | +3.6 |
| Baseline compilation in 119 affected entry helpers | 48.714 [48.100–49.738] | 46.597 [45.024–47.110] | −2.628 |
| Baseline compilation in all 142 entry helpers | 61.283 [60.381–62.481] | 59.313 [57.485–60.035] | −2.446 |
| Baseline compilation in all application initialization functions | 349.014 [341.223–357.406] | 351.309 [340.427–356.973] | −0.433 |

The affected helpers compiled faster in each profile pair. The rebuild
includes other emission changes, so the isolated comparison measures the
effect of removing these checks alone. Main Wasm shrank by 21,369 bytes
raw and 27,390 bytes with Brotli. All 16 compiler-built comparison runs
passed input, geometry, typed export, and preview checks.

The browser receipts and profile summaries are under
`local/entry-cell-value-check-study/comparison-isolated` and
`local/entry-cell-value-check-study/comparison-compiler`.

## Initialization profile after entry cell check removal

Three fresh cold profiles in Chromium 149.0.7827.55 used the
manifest-verified compiler build with the code committed in `0a7a9bb1d`.
All three passed input, geometry, typed export, and preview checks.
The application window starts at the first `$entry-initialize0` compile
event and ends when the program initialization callback returns. Baseline
compile times sum renderer-thread V8 events. The lazy-compile union includes
baseline compilation and its enclosing work. The explicit
`WebAssembly.compile()` call finished earlier, with a median of 33.2 ms.

The callback took a median of 708.5 ms, including 432.2 ms of baseline
compilation and 523.6 ms within lazy-compile intervals. The portion before
the application window accounted for 77.7 ms of baseline compilation.
The bootstrap dispatcher and its chunks accounted for 74.5 ms of that.

| Function group in the application window | Compile events per run | Baseline median (ms) | Range (ms) |
| --- | ---: | ---: | ---: |
| Lifted linklet initializer bodies | 222 | 159.040 | 159.018–160.980 |
| Other lifted closure bodies | 12,972 | 110.506 | 109.525–111.524 |
| Entry initializer helpers | 142 | 59.978 | 59.731–60.036 |
| Other lifted functions | 2,142 | 20.576 | 20.364–20.846 |
| Runtime and FFI sidecars | 456 | 3.424 | 3.334–3.514 |
| Ambiguous module matches | 2 | 0.013 | 0.013–0.013 |
| Entire application window | 15,936 | 353.425 | 352.187–356.823 |

The first three groups account for about 93% of application baseline
compilation. No baseline events were unmatched. Each root maps to its
source module through the bridge manifest. Descendants are attributed
when the generated closure references identify a unique owner.

| Heaviest individual function | Module | Wasm body bytes | Baseline median (ms) |
| --- | --- | ---: | ---: |
| `$label.183494` | `core/editor-state.rktl` | 69,458 | 13.562 |
| `$label.142345` | `api/direct-math-field` | 57,720 | 11.871 |
| `$label.148606` | `browser/geometry` | 64,462 | 11.585 |
| `$label.193016` | `browser/element` | 61,425 | 10.584 |
| `$label.195507` | `regexp` | 46,786 | 7.663 |
| `$label.132519` | `api/direct-field-menu` | 43,029 | 6.752 |

Including attributable descendants, the largest source totals were
`api/direct-math-field` (17.3 ms), `regexp` (16.3 ms),
`core/editor-state.rktl` (15.0 ms), `browser/geometry` (12.7 ms), and
`browser/element` (12.6 ms).

The preceding editor's three profile traces had the same 15,936
application compile events. Their entry helper median was 61.3 ms and
their application total was 349.0 ms. These are different trace sets.
The paired benchmark above measures the change attributable to the
constructor-check removal.

### Next candidates

- Remove the 4,374 discarded empty argument arrays in 116 linklet
  initializers, using the same transformation as for the entry helpers.
  Keep the allocation probe in place before the debug updates, invocation
  probe, and cell operation. Keep the checked loads and value checks.
  The same single-value proof used in entry helpers also applies to the
  188 inlined cell constructors in these linklet initializers.
- Reuse a single zero-length argument array at the remaining 7,735
  proven direct nullary calls from linklet initializers. Their callees
  only use the array to check arity. Keep the arity check, allocation
  probe, closure operand, and callee effects. Of these calls, 916 use
  the dummy closure and 6,819 use a closure with captured values.
- Benchmark bypassing the 5,178 exact wrappers that return their first
  captured value. Compiling those wrappers cost 14.7 ms in these traces.
  Require a proven closure shape at each call site and keep the original
  closure, debug updates, probes, surrounding checks, and exports. A
  matched comparison can measure the trade-off with larger callers.
- Reuse same-type compiler temporaries with disjoint lifetimes in the
  largest linklet initializers. A static interval allocation on the 222
  roots suggests 22,483 local declarations could use 12,323 slots. Start
  with compiler-generated closure and binding temporaries. Preserve Wasm
  definite assignment, recursive placeholders, and reference lifetimes.
  The slot estimate needs validation and a matched performance test.
- Investigate deferring debug-label interning. The bootstrap includes
  66,937 debug-label initializations. Fifty chunks dominated by those
  initializations took 52.3 ms of baseline compilation. Deferral would
  require checking every reader of the name and keeping the same label
  available to probes, errors, and FFI diagnostics at the point of use.
  The 65 syntax-literal provider roots used only 0.46 ms in these traces.

The run receipt, full attribution, preceding-build attribution, and
reproduction commands are under `local/editor-init-profile-after-cell-checks/`.
The local slot estimate is in `linklet-local-reuse-estimate.json` in that
directory, with its calculation in `estimate-linklet-local-reuse.py`.
The direct-call classification and timings are in
`root-nullary-shapes.json` and `attribution-with-shapes.json`.

## Discarded empty argument arrays in linklet initializers

An inlined linklet cell read or constructor previously ran the argument
allocation tick, allocated an empty `$Args` array, and dropped it before
running the copied operation. The bridge emitter now uses the same code
as for inlined entry calls. It emits the tick, the debug-name and
current-procedure updates, the invocation tick, and the original cell
operation in order. Checked loads, constructor validation, and enclosing
value-count checks and stores keep their original instruction order.
Calls that still pass an argument array to a callee retain that array.

The split and monolithic bridge fixtures verify the exact sequence,
operands, and exported wrappers, including the undefined-binding and
value checks around the linklet operations. The focused Racket suite
passed 27 checks.

```sh
racket='/Applications/Racket v9.3.0.2/bin/racket'
study=local/linklet-discarded-args-study
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-split" split
node test/run-module-bridge-startup-bypass.mjs "$racket" "$study/test-monolithic" monolithic
```

The isolated rewrite removes 4,374 arrays in 116 of the 222 linklet
initializers, covering 4,186 checked cell reads and 188 constructors.
It preserves all 89,745 argument-array probes, 85,697 invocation probes,
96,067 single-value checks, and 431 multiple-value checks in the main
Wasm. The audit checks the copied operations and probe order for each
initializer. All 142 entry helpers and 65,223 Wasm exports are preserved.
Main Wasm shrinks from 21,563,630 to 21,524,263 bytes. Only the affected
function bodies change.

The compiler rebuild removes the same 4,374 arrays. Comparing all 222
linklet initializer bodies after the array rewrite, with generated local
and literal names and diagnostic byte offsets resolved, finds the same
instruction sequences. The rebuild retains the 65,223 exports. It also
has other emission differences elsewhere in the program. Main Wasm is
21,521,882 bytes. The runtime and FFI Wasm contents match the baseline.

Both builds use editor input fingerprint
`1f9dca95a52242bdb13142670d63b1b24e367b8c`. The rebuild uses base revision
`94e12d879` and compiler input fingerprint
`bbc4e455aa23fcde0d36b66381fe5fb01221fee4`. The main Wasm SHA-256 hashes
for the baseline and rebuild are
`104ab1973bc970ee54ba5e1940b5ceaa2bcb41884d4cb2a17b6b9eb124eb921f` and
`e3a6f212d75b328e4fd5817b4edd4bfeed8fc0b0f63b902361fa98ca5fccba47`.
Build, audit, and benchmark commands are in
`local/linklet-discarded-args-study/reproduce.txt`.

### Isolated comparison

Playwright-managed Chromium 149.0.7827.55 ran seven cold and seven warm
pairs on the Apple M4 Pro with pre-encoded Brotli loopback responses.
Each sample used a fresh browser process, with a priming navigation
before warm reloads. Pair order alternated. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Discarded arrays removed |
| --- | ---: | ---: |
| Cold input ready | 821.2 [791.9–1,013.8] | 790.6 [769.4–867.5] |
| Cold geometry ready | 827.2 [797.5–1,021.8] | 795.8 [774.6–873.3] |
| Cold explicit Wasm compile | 34.5 [32.4–54.0] | 32.9 [31.9–40.8] |
| Cold initialization callback | 651.3 [642.2–688.2] | 645.8 [618.7–666.4] |
| Cold first typed key to export | 28.3 [26.0–31.4] | 28.1 [25.0–41.4] |
| Warm input ready | 257.9 [246.3–268.1] | 253.2 [244.8–282.6] |
| Warm initialization callback | 123.0 [117.6–128.0] | 120.0 [118.7–127.1] |

Input readiness improved in five of seven cold pairs and four of seven
warm pairs. The paired median improvements were 18.2 ms cold and 6.7 ms
warm. Cold explicit compilation and the initialization callback improved
by paired medians of 1.5 ms and 9.1 ms. Main Wasm Brotli bytes fell from
2,284,080 to 2,270,657. All 28 ordinary and six profiled runs passed input,
geometry, typed export, and preview checks.

Three separate cold profile pairs recorded 15,936 baseline compilation
events during application initialization in every run. Baseline
durations sum V8 renderer-thread events. Enclosing lazy compilation
includes that baseline work.

| Profile endpoint | Current editor | Discarded arrays removed | Median paired change (ms) |
| --- | ---: | ---: | ---: |
| Baseline compilation in 116 affected linklet initializers | 157.292 [153.000–162.241] | 150.646 [147.765–154.288] | −6.646 |
| Baseline compilation in all 222 linklet initializers | 160.835 [156.489–165.942] | 154.200 [151.232–158.166] | −6.635 |
| Baseline compilation across application initialization | 359.445 [347.222–376.737] | 352.175 [341.097–358.554] | −7.270 |
| Enclosing lazy compilation during application initialization | 439.389 [424.806–481.113] | 431.483 [419.261–439.735] | −7.906 |

Each endpoint improved in all three pairs. The affected initializers
compiled 5.235–7.953 ms faster in the individual pairs.

### Compiler-built comparison

Five ordinary cold pairs and three separate cold profile pairs compared
the compiler rebuild with the same retained editor. Timings are
milliseconds as median [minimum–maximum].

| Endpoint | Current editor | Compiler rebuild | Median paired change (ms) |
| --- | ---: | ---: | ---: |
| Cold input ready | 776.7 [764.4–1,046.0] | 755.6 [745.3–785.1] | −31.4 |
| Cold geometry ready | 782.5 [769.6–1,053.4] | 761.0 [750.9–790.1] | −31.6 |
| Cold explicit Wasm compile | 32.6 [32.3–36.5] | 32.8 [32.6–33.2] | +0.2 |
| Cold initialization callback | 628.3 [617.1–651.8] | 603.8 [600.5–626.4] | −25.4 |
| Baseline compilation in 116 affected linklet initializers | 151.868 [150.106–154.837] | 148.355 [147.291–161.813] | −1.751 |
| Baseline compilation in all 222 linklet initializers | 155.361 [153.522–158.353] | 151.839 [150.808–165.647] | −1.683 |
| Baseline compilation across application initialization | 344.285 [339.892–351.907] | 343.181 [339.783–380.223] | +3.289 |

Cold input readiness improved in all five pairs, with individual
improvements from 9.4 to 260.9 ms. The affected initializers compiled
faster in two of three profile pairs. Main Wasm shrank by 41,748 bytes
raw and grew by 21,330 bytes with Brotli. The rebuild also reordered
function indices and changed the export, element, code, and data
sections. The isolated comparison measures the array rewrite alone.
All 16 compiler-built runs passed input, geometry, typed export, and
preview checks.

Browser receipts and profile summaries are under
`local/linklet-discarded-args-study/comparison-isolated` and
`local/linklet-discarded-args-study/comparison-compiler`.

## Sole-capture wrappers in linklet initializers

The compiler matches a linklet initializer that allocates a closure with
one captured local, stores it in `$closedapp-clos`, and calls the matching
zero-argument wrapper. The wrapper's only work after its debug and arity
prologue is to return capture slot zero. The initializer can read that
slot directly and leave the exported wrapper intact.

The initializer keeps the original closure and free-array allocation and
the store to `$closedapp-clos`. It loads the closure operand before the
logical argument-allocation tick, then keeps that reference on the Wasm
stack through the original debug-name and current-procedure updates and
invocation tick. The capture read uses that reference after the probes.
The known empty argument list satisfies the wrapper's arity guard, and
the inlined capture read needs no argument array. The surrounding
value-count check and store consume the result in their original order.

The isolated rewrite bypasses 5,178 calls in 150 of 222 linklet
initializers. It keeps every closure allocation and all 29,393
`$closedapp-clos` stores, 89,745 argument allocation ticks, 96,067
single-value checks, and 431 multiple-value checks. At each bypass the
invocation tick and debug writes move to the caller in the original
order. They also remain in the exported wrapper body. Only the 150
initializer bodies change. Main Wasm grows from 21,521,882 to 21,600,024
bytes with the inline copies.

The compiler rebuild matches the rewrite at all 5,178 sites. An
independent comparison of all 222 root bodies, resolving generated
names and diagnostic offsets, finds the same instruction sequences
after the rewrite. All 65,223 export names and kinds and the exact
wrapper bodies are preserved. Main Wasm grows to 21,599,954 bytes.
The rebuild also reorders function indices and changes other program
emission. Runtime and FFI Wasm bytes match the baseline.

The split and monolithic fixtures exercise captures of imported
bindings and verify their closure and free-array allocation, scratch
store, original probe order, value check, and wrapper export. The
fixtures also verify that a wrapper that reads a module variable keeps
its call. All 27 focused Racket checks passed.

Both builds use editor input fingerprint
`1f9dca95a52242bdb13142670d63b1b24e367b8c`. The rebuild uses base revision
`11ccce349` and compiler input fingerprint
`79ff370df6c0a71385bb6a71ee8cc8a6dd75202a`. Main Wasm SHA-256 hashes
for the baseline and rebuild are
`e3a6f212d75b328e4fd5817b4edd4bfeed8fc0b0f63b902361fa98ca5fccba47` and
`90580b10728a71f749c104f720799abada9186ad0dc22402c0f3bcad4d4a3ba8`.
Build, audit, and benchmark commands are in
`local/linklet-capture-forwarding-study/reproduce.txt`.

### Isolated comparison

Playwright-managed Chromium 149.0.7827.55 ran seven cold and seven warm
pairs on the Apple M4 Pro with pre-encoded Brotli loopback responses.
Each sample used a fresh browser process, with a priming navigation
before warm reloads. Pair order alternated. Timings are milliseconds as
median [minimum–maximum].

| Endpoint | Current editor | Capture wrappers bypassed | Median paired change (ms) |
| --- | ---: | ---: | ---: |
| Cold input ready | 779.4 [764.5–1,087.5] | 758.8 [727.8–770.3] | −36.7 |
| Cold geometry ready | 785.2 [769.2–1,098.7] | 764.4 [732.7–775.7] | −36.5 |
| Cold explicit Wasm compile | 33.1 [32.3–35.4] | 32.9 [32.5–39.1] | −0.3 |
| Cold initialization callback | 626.0 [610.5–657.2] | 607.4 [582.1–611.4] | −28.4 |
| Warm input ready | 253.1 [246.1–389.3] | 250.2 [242.5–284.6] | −5.5 |
| Warm initialization callback | 121.8 [119.4–181.4] | 121.6 [116.9–126.1] | −0.6 |

Input readiness improved in all seven cold pairs and four of seven warm
pairs. Cold initialization improved in all seven pairs. Main Wasm Brotli
bytes grew from 2,305,410 to 2,308,873. All 28 ordinary and six profiled
runs passed input, geometry, typed export, and preview checks.

Three separate cold profile pairs recorded 15,936 → 10,758 baseline
compilation events during application initialization. In every baseline
trace, 5,176 events uniquely match the bypassed wrappers and two match
both a wrapper and another Wasm module by index and body size. No
candidate events match the wrappers. Baseline durations sum V8
renderer-thread events. The lazy compilation union includes that work.

| Profile endpoint | Current editor | Capture wrappers bypassed | Median paired change (ms) |
| --- | ---: | ---: | ---: |
| Baseline compilation in 150 affected linklet initializers | 155.110 [149.691–155.725] | 156.934 [154.376–161.951] | +4.685 |
| Baseline compilation in uniquely matched wrappers | 15.121 [14.493–15.572] | 0 | −15.121 |
| Baseline compilation in affected initializers and wrappers | 170.231 [164.184–171.297] | 156.934 [154.376–161.951] | −9.808 |
| Baseline compilation across application initialization | 352.685 [339.770–360.649] | 342.817 [335.351–355.308] | −4.419 |
| Enclosing lazy compilation during application initialization | 430.910 [415.453–441.600] | 402.959 [401.772–423.977] | −13.681 |

The affected initializer bodies took longer to compile in all three
pairs. Their combined compilation with the wrappers fell in every pair
by 8.280–14.363 ms. Application-wide baseline compilation improved in
two pairs, and enclosing lazy compilation improved in all three.

### Compiler-built comparison

Five ordinary cold pairs and three separate cold profile pairs compared
the compiler rebuild with the same retained editor. Timings are
milliseconds as median [minimum–maximum].

| Endpoint | Current editor | Compiler rebuild | Median paired change (ms) |
| --- | ---: | ---: | ---: |
| Cold input ready | 767.5 [762.7–1,017.6] | 742.8 [728.5–836.3] | −28.0 |
| Cold geometry ready | 772.6 [767.9–1,026.2] | 749.2 [734.3–841.7] | −28.1 |
| Cold explicit Wasm compile | 33.9 [32.9–34.3] | 33.0 [32.5–33.6] | −1.0 |
| Cold initialization callback | 614.3 [610.5–656.1] | 594.6 [586.1–648.4] | −18.0 |
| Baseline compilation in 150 affected linklet initializers | 150.963 [149.058–153.405] | 151.429 [148.871–151.864] | +0.466 |
| Baseline compilation in affected initializers and wrappers | 165.845 [163.372–168.632] | 151.429 [148.871–151.864] | −14.416 |
| Baseline compilation across application initialization | 343.762 [336.893–348.648] | 329.320 [323.376–331.756] | −14.442 |
| Enclosing lazy compilation during application initialization | 420.989 [413.472–429.281] | 387.946 [385.418–392.890] | −33.043 |

Cold input readiness improved in four of five pairs. The compile-event
counts and wrapper attribution match the isolated comparison. Main Wasm
grew by 78,072 bytes raw and shrank by 12,941 bytes with Brotli. The
compiler rebuild also reorders functions and changes other emission,
so the isolated comparison measures the bypass alone. All 16
compiler-built runs passed input, geometry, typed export, and preview
checks.

Browser receipts and profile summaries are under
`local/linklet-capture-forwarding-study/comparison-isolated` and
`local/linklet-capture-forwarding-study/comparison-compiler`.
