# Parallel expansion and Wasm compilation

Separate compilation accepts `--jobs N`, with a default of `1`:

```sh
racket webracket.rkt --separate-modules --jobs 4 \
  --project-root app --prefix app --artifact-cache local/app-cache \
  --dest local/app app/main.rkt
```

## Small runnable example

`test/repro-parallel-wasm` contains five small modules. `main.rkt` imports
`left.rkt` and `right.rkt`, which share `shared.rkt`, plus a hygienic macro from
`macros.rkt`. The example checks initialization order, shared object identity, and
macro expansion. Its unused test submodule must neither run nor add a runtime
dependency.

From the repository root, make a working copy once, then build it with an explicitly
selected installed Racket executable:

```sh
mkdir -p local/parallel-example
cp -R test/repro-parallel-wasm local/parallel-example/source
python3 tools/verify-separate.py build local/parallel-example/source/main.rkt \
  --project-root local/parallel-example/source --prefix app \
  --cache local/parallel-example/build --jobs 4 \
  --racket /path/to/installed/racket
node local/parallel-example/build/output/main.js
```

The exact output is:

```text
shared-init
left-init
right-init
main-init
41
42
true
#<void>
```

Repeat the build command with `--jobs 1` or `--jobs 2`. The cache should report zero
expansions, compilations, assemblies, links, and worker processes. Changing the
worker limit does not invalidate artifacts.

In the working copy's `shared.rkt`, change `(define (answer) 41)` to
`(define (answer) 42)` and rebuild. Only `app/shared` should compile, and execution
should print `42` and `43` in place of `41` and `42`. Its consumers retain their
binaries and interface hashes. The `parallel` regression suite automates these
checks, including source-free recovery and browser execution; the verification
runner saves the browser cases for a separate `browser` invocation.

This example is small enough for routine development. Worker startup can outweigh
the benefit on such a small build, so use it to check behavior rather than to
estimate throughput on larger applications.

For example, one local measurement with installed Racket 9.3.0.2 and empty
artifact caches (reusing the host bytecode cache) gave:

| Worker limit | Complete CLI build | Link step |
| --- | ---: | ---: |
| 1 | 10.78 s | 9.93 ms |
| 2 | 11.20 s | 9.49 ms |
| 4 | 10.76 s | 10.17 ms |

The previous four-worker Wasm build with serial expansion took 10.77 s. This tiny
example shows no measurable overall speedup. All configurations produced
1,120,285 bytes of core Wasm and 87,210 bytes of module Wasm with identical output.
Changing worker limits on the subsequent no-op builds took 2.23–2.45 s and started
no workers. The dedicated expansion regression uses a barrier inside two macros
to verify actual overlap without relying on timing differences.

## Experimental Wasm thread workers

`--wasm-worker-backend threads` selects parallel threads for Wasm emission and
assembly. `processes` remains the default. Expansion continues to use the process
pool. The thread backend requires Racket CS 8.18.0.2 or later with parallelism
enabled; it reports an error if that support is unavailable.

```sh
python3 tools/verify-separate.py build local/parallel-example/source/main.rkt \
  --cache local/parallel-example/build --jobs 8 --wasm-worker-backend threads \
  --racket /path/to/installed/racket
```

Each persistent thread has a separate namespace and compiler module instances.
Compiled declarations are attached without sharing the mutable instances:
identifier counters, primitive registrations, and constant tables must remain
private to each worker. Prepared data and results travel in memory. The
coordinator still owns graph mutation and publication. Worker errors and
cancellation shut down the pool and its assembler subprocesses.

Changing the backend does not invalidate cached artifacts. A no-op build starts
no worker threads or processes. Receipts report `workerBackend`, `workerThreads`,
`workerProcesses`, and `peakWorkers`. `workerStartupMilliseconds` sums startup
intervals, which can overlap; `workerStartupWallMilliseconds` measures the span
from pool entry until its final worker is ready, including setup. That span can
overlap useful work. Compare `workerPoolMilliseconds` and complete CLI time to
assess the actual benefit, alongside process-tree memory measurements.

The thread backend shares a Racket runtime, including garbage collection and
synchronization costs. Lower startup cost does not guarantee higher compilation
throughput. Keep the process backend available when evaluating workloads.

Run the existing incremental, source-free, and browser-producing regression with:

```sh
python3 tools/verify-separate.py tests test/test-parallel-wasm.rkt \
  --wasm-worker-backend threads --racket /path/to/installed/racket
```

Then run the reported browser cases with the runner's `browser` subcommand.

Browser cases default to Chromium. Use `--engine safari` for installed Safari
via `/usr/bin/safaridriver`, or `--engine firefox` for installed Firefox via
WebDriver. For example:

```sh
python3 tools/verify-separate.py browser local/verify-separate/runs/RUN/browser-cases.json --engine safari
```

Safari must allow remote automation. The runner checks actual console output,
errors, Wasm requests and requested DOM actions, and closes its WebDriver session.
It captures console events in the served test response without modifying the
generated loader on disk. Separate loaders check interface markers directly in
the validated Wasm export section before instantiation: this also works when a
browser cannot reflect exported GC reference types through `Module.exports`.

For a focused Chromium startup investigation, add `--startup-profile` to the
browser command. Add `--trace-startup` to also save a Chromium trace beside each
case's receipt. These options work with the same exact-output assertions as an
ordinary browser check. Tracing affects timings, so keep a separate run without
these options when comparing overall startup latency. Neither option changes
the deployed files.

Separate units carry compiler-owned binding roles through lowering and worker
serialization. This lets startup optimizations recognize module initializers
and bridge cells after their identifiers become stable artifact names. The
roles are internal compiler data: public interfaces and initialization order
stay the same, and source-free Wasm recovery reconstructs the roles from the
published expansion artifact. No application option is needed.

An initial comparison on the five-module example, using installed Racket
9.3.0.2, gave these mean complete CLI times over two runs per configuration.
Each run used empty artifact/output directories and reused host bytecode; the
backend order was reversed on the repeat:

| Job limit | Process backend | Thread backend |
| --- | ---: | ---: |
| 1 | 9.50 s | 9.74 s |
| 2 | 10.43 s | 10.03 s |
| 4 | 10.23 s | 10.14 s |
| 8 | 9.92 s | 10.35 s |

The one-job process backend runs in the coordinator. With eight jobs, this
example has only five Wasm units. Its mean Wasm worker startup span fell from
0.67 s to 0.35 s with threads, while the whole Wasm pool took 1.39 s with processes
and 1.88 s with threads. Mean sampled peak aggregate RSS for the complete builds
was 1,652 MiB and 1,679 MiB respectively; these totals include expansion processes
and can count shared pages more than once. All sixteen builds produced the exact
expected output. Core Wasm was 1,120,285 bytes and module Wasm 87,209–87,210 bytes.
These small-workload measurements establish lower startup cost, not a general
compilation speedup or a math-editor result.

## Worker pool and artifact ownership

Up to N persistent Racket workers expand independent source files. A file and all
its submodules form one expansion job. The coordinator owns dependency discovery,
cache validation, and artifact publication. Workers request dependency artifacts
as expansion encounters imports; a shared dependency is expanded once.

Racket's documented `module-prefetch` log events let the coordinator queue sibling
imports early. These are hints from the real require transformer, not a scan of
unexpanded source. Actual resolver requests remain authoritative, including
imports introduced by macros. Native host expansion bindings and WebRacket runtime
provider substitutions retain their existing selection rules.

A worker waiting for a dependency suspends its exact expansion context and can
work on another file. It can resume any ready context, even an older one needed by
a newer job. This avoids exhausting the worker pool with waiting consumers and
does not restart macro expansion. Each context has a separate namespace,
parameter environment, logger, and provider scratch cache. Suspended contexts use
memory; the worker bound limits active CPU work and process count, not the number
of waiting modules.

After expansion and interface preparation, a second pool of up to N workers
compiles prepared modules and assembles Wasm. The two pools do not overlap. The
coordinator installs completed interfaces in dependency order, validates inputs,
links, and publishes the result. Core and protocol preparation remain serial.
With one job, expansion and emission run in the coordinator without worker
processes.

## Reusing expansion validation

Dependency discovery can return overlapping trees of expansion interfaces. Each
build and each isolated expansion reuses parsed, validated manifests. A lookup
still hashes the current file contents: replacing a manifest, even with the same
size and timestamp, cannot reuse an earlier validation result. Binary directories
are checked again on each discovery reply or recovery call, with one check for
interfaces that share a directory in that batch.

Only newly added declarations need their aliases, host inputs, and phase
dependencies installed and checked. A catalog change clears its phase fingerprint
memo. Adding an executable declaration in place of an opaque runtime interface
also rechecks existing dependencies. Family refresh and source-free recovery
share phase fingerprints only within their fixed catalogs. These caches do not
retain namespace instances or execute dormant submodules, and they are not
persisted across builds.

A November 30, 2026 comparison on the same frozen 312-file math-editor workload
used installed Racket 9.3.0.2, eight process workers, empty artifact/output
directories, reused host bytecode, and no compile server. The saved baseline and
the validation-reuse build measured:

| Stage | Before | After |
| --- | ---: | ---: |
| Complete CLI build | 501.74 s | 152.89 s |
| Expansion and preparation | 446.93 s | 90.65 s |
| Wasm worker pool | 39.95 s | 48.83 s |
| Linking | 0.169 s | 0.175 s |
| No-op CLI rebuild | 13.01 s | 9.32 s |

This single cold-build comparison reduced complete build time by 69.5% (3.28
times faster). It does not show a Wasm-emission speedup. Both builds expanded the
same 143 source families and compiled the same 141 runtime modules. Browser
startup and editing passed, and the no-op build preserved all 144 published
files' bytes and modification times while starting no workers. Core Wasm remained
1,447,437 bytes; module Wasm totaled 30,924,666 bytes after the change. The external
editor workload is a manual integration benchmark, not a regression-suite input.

Wasm workers receive serialized lowered forms, binding maps, interfaces, and
compiler options. They do not expand dependency sources, discover providers,
publish shared cache records, or acquire the build coordinator's lock. Serialization preserves
shared and uninterned binding identities. Each job writes to its own private
generation; only complete artifacts are eligible for publication.

Changing `--jobs` does not change compilation options, interface hashes, or cache
keys. A no-op build starts no workers. Source-free recovery and compile-only builds
use the same worker path. Unselected submodules remain unselected.

Worker errors identify the module and its saved log. Errors and interruptions stop
the other workers and their assembler processes. A worker also monitors its parent
connection so it can stop if the coordinator disappears. Previously published
builds remain usable after a failed compilation.

`--timings` and `build.json` report the requested limit, actual worker process
count, peak active workers, worker events, and pool elapsed time. Per-module compile
and assembly times are summed per-module elapsed durations and can overlap; compare total
wall time and `workerPoolMilliseconds` to assess speedup.
`workerStartupMilliseconds` is the sum of worker startup durations.
Expansion has separate `expansionWorkerProcesses`, `peakExpansionWorkers`,
`expansionWorkerEvents`, `expansionWorkerStartupMilliseconds`, and
`expansionPoolMilliseconds` fields. Expansion events distinguish start, suspend,
resume, and finish. `expansionMilliseconds` sums per-file work excluding dependency
waits; the expansion pool's wall time also includes graph preparation. Concurrent
per-file durations must not be added to pool wall times.

Use the repository verification runner for measurements:

```sh
python3 tools/verify-separate.py build app/main.rkt --jobs 4 \
  --project-root app --prefix app --cache local/app-benchmark \
  --racket /path/to/installed/racket --profile-memory
python3 tools/verify-separate.py tests --suite parallel --racket /path/to/installed/racket
python3 tools/verify-separate.py tests --suite full --jobs 4 --racket /path/to/installed/racket
```

Memory profiling samples coordinator and descendant RSS once per second. Shared
pages can be counted more than once, so this measures aggregate process RSS rather
than unique physical memory. Worker startup and extra memory can outweigh the
benefit for small builds. Dependency chains, core preparation, linking, and
publication still limit the possible speedup. Use the small example to verify
behavior; larger workloads need their own measurements.
