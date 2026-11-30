# Parallel Wasm compilation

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

## Worker pool and artifact ownership

The coordinator expands sources, discovers dependencies, and prepares module
interfaces. Up to N persistent Racket workers then compile prepared modules and
assemble Wasm. The coordinator installs completed interfaces in dependency order,
validates inputs, links, and publishes the result. Core and protocol preparation
remain serial. With one job, emission runs in the coordinator without starting a
worker process.

Workers receive serialized lowered forms, binding maps, interfaces, and compiler
options. They do not expand dependency sources, discover providers, publish shared
cache records, or acquire the build coordinator's lock. Serialization preserves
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
benefit for small builds. Expansion remains serial, so workloads dominated by
expansion have a limited overall speedup.
