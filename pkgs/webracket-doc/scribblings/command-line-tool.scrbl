#lang scribble/manual

@(require scribble-tools
          "webracket-scribble-utils.rkt")

@title{Command-Line Tool}

This chapter documents the current WebRacket command-line compiler.
For installation and first-run walkthroughs,
see the website Quick Start and Installation pages.
For practical guidance on build caches, worker settings, and publishing an
application, see @secref["development-and-deployment"].

There are two ways the compiler can be invoked from the command line.
Either as a direct shell command or as a @shell-code{raco} subcommand.

@itemlist[
  @item{@shell-code{webracket <arguments>}}
  @item{@shell-code{raco webracket <arguments>}}
 ]

@margin-note{In order to add the Racket launchers to your PATH environment variable,
you can use DrRacket. In the menu "Help" choose the menu item 
"Configure Command Line for Racket".}
The @shell-code{webracket} command is installed as a "launcher" when the 
@racket[webracket] package is installed. Alternatively, you can invoke
the compiler as @shell-code{raco webracket}. The two ways of invoking
the compiler are equivalent.

The arguments for the @shell-code{webracket} command are:

@itemlist[
  @item{One source file plus optional flags (compile mode).}
  @item{No source file together with @(flag "--list-primitives") (listing mode).}
]

Use @shell-code{webracket --help} or @shell-code{raco help webracket} for a
concise overview.

Use @shell-code{webracket --help-full} or @shell-code{raco webracket --help-full}
for a complete reference.


@section{Overview}

The overall goal is to compile a WebRacket source file, such as a
@tt{#lang webracket/base} module, to WebAssembly.

@margin-note{The "reusable runtime" is program independent and can be used by multiple programs.}
By default, WebRacket writes a small set of files that work together:
a program @tt{.wasm} file, a reusable runtime @tt{.wasm} file, and a
generated host file. Programs that use direct JavaScript FFI wrappers
also get a reusable FFI @tt{.wasm} file.


@itemlist[
  @item{Node mode: a @tt{.js} host file that loads and runs the program and
        runtime Wasm modules in the terminal.}
  @item{Browser mode: a @tt{.html} host file that loads and runs the program
        and runtime Wasm modules in the browser.}
]

So the normal output is a small set of files that work together.

To keep source directories tidy, use @shell-code{--dest <dir>} to
write the generated files to a separate directory:

@shellblock{
webracket --browser --dest generated program.rkt
}


@section[#:tag "production-builds"]{Production Builds}

Development builds keep Wasm debugging names. Use @tt{--production} to
omit them from generated Wasm files. This preset keeps the shared runtime
interface and Racket reflection, including procedure names, realms, arities
and primitive tables. Wasm stack traces and profiles may show numeric indices.
An explicit @tt{--no-strip-wasm-names} overrides the preset in either order.
The compiler leaves externally hosted and cache-referenced runtimes alone.

@shellblock{
webracket --browser --production --dest local/app main.rkt
racket -l webracket/precompress -- --dest local/deploy local/app/main.html
}

Run the second command when preparing a deployment. It compresses the
loader and referenced Wasm files with Brotli and reuses unchanged files.
See @secref["brotli-deployment"] for server configuration.

For a single application whose Wasm modules are all known at link time,
@tt{--closed-world} additionally allows the linker to omit private core
exports unused by the package. It preserves host entry points, initialization
hooks and the Racket primitive inventory. The option works independently
of @tt{--production} and requires a final link with a local split runtime.
It is incompatible with @tt{--no-split-runtime}, @tt{--split-runtime-core-url},
@tt{--split-runtime-cache-reference} and @tt{--compile-only}.

@shellblock{
webracket --browser --production --closed-world --dest local/app main.rkt
}

Use the shared runtime when several applications share one deployment or
when additional Wasm modules or host code may need private core exports.
Specializing applications independently can increase the total download
across a site. With @tt{--separate-modules}, changing only
@tt{--closed-world} relinks the application while retaining reusable artifacts.

@section[#:tag "separate-compilation"]{Separate Module Compilation}

Separate module compilation is an opt-in, experimental build mode. It emits an
independent Wasm artifact for each runtime-reachable module or code phase,
including library providers, and links them against a shared core runtime.
Unchanged artifacts can be reused across builds. Modules and macros also work
in ordinary compilation; @tt{--separate-modules} selects this artifact workflow.

Start with the normal CLI below. The manual artifact commands and earlier
prototype entry points are described later in this section.

@subsection[#:tag "separate-module-builds"]{Automatic Artifact Builds}

Use @tt{--separate-modules} to opt into incremental artifact builds through
the normal compiler command. For example, create these two files:

@filebox["app/counter.rkt"
@verbatim|{
#lang webracket/base
(provide answer)
(define (answer) 41)
}|]

@filebox["app/main.rkt"
@verbatim|{
#lang webracket/base
(require "counter.rkt")
(displayln (answer))
}|]

Build and run the Node version, or build a browser loader:

@shellblock{
webracket --separate-modules --node --run --jobs 4 \
  --artifact-cache local/library-cache --dest local/app app/main.rkt
webracket --separate-modules --browser --jobs 4 \
  --artifact-cache local/library-cache --dest local/browser app/main.rkt
}

The program prints @tt{41}, followed by the host's @tt{#<void>} completion result.
Repeating the same build reuses unchanged artifacts.
Changing @tt{counter.rkt} to return @tt{42} rebuilds that module and relinks;
@tt{main.rkt}'s Wasm remains reusable because its imported interface is unchanged.
Serve the browser output directory over HTTP to run @tt{main.html}.

This mode requires module input (@tt{#lang} or @tt{module}); bootstrap scripts
continue to use ordinary compilation. The normal command remains unchanged
without @tt{--separate-modules}. Graph options described below, including
@tt{--artifact-index}, @tt{--artifact-cache}, @tt{--artifact-only},
@tt{--compile-only}, @tt{--submodule}, and @tt{--jobs}, are available with this flag.

The command publishes @tt{main.js} or @tt{main.html} for @tt{main.rkt}, using
the usual @tt{--dest} and @tt{--host-file} naming rules, with content-addressed
Wasm files beside the host. Copy the host and those Wasm files to deploy it;
the loader does not depend on producer paths or private build caches.
Node resolves those files relative to its loader, independent of the working
directory. Unchanged public files retain their timestamps, and the loader is
replaced only after all required binaries have been published. @tt{--run}
propagates the Node program's exit status.

@tt{--timings} reports expansion, code generation, assembly, linking, and
publication separately. @tt{build.json} also records actual work counts and
the published @tt{host}; @tt{linkedHost} identifies its private generation.
@tt{--compile-only} publishes no loader and cannot be combined with
@tt{--run} or @tt{--host-file}.

Separate-module builds run locally. Set @tt{WEBRACKET_COMPILE_SERVER=0}
or leave it unset. Built-in Node and browser imports are supported; custom
@tt{--ffi} files, VFS configuration, and the console bridge are not yet
supported by this linker. The command rejects those options, single
@tt{--wasm-file}/@tt{--wat-file} outputs, alternative split-runtime modes,
and legacy pipeline/cache overrides that it cannot honor. Use
@tt{--artifact-cache} for sharing library artifacts. Optimization options,
@tt{--strip-wasm-names}, debug instrumentation, and provider substitutions
are passed to artifact compilation.

The build driver starts with one root source and discovers its runtime and
expansion dependencies. It coordinates the artifact compiler and linker. For
compiler development, the same driver can also be invoked directly:

@shellblock{
racket pkgs/webracket-lib/compiler/build-modules.rkt --node --prefix demo --project-root app --dest local/app app/main.rkt
}

The project root defaults to the source directory. Logical module identities
combine @tt{--prefix} with the source path relative to that root, without
@tt{.rkt}. Add owned collections with repeated @tt{--collection name directory}
options. Use @tt{--alias collection/name module/id} to select a provider under
another collection name. For example, an owned @tt{webracket/function} provider
can be selected for @tt{racket/function} with an alias. The driver does not scan
or compile every file in those directories.

Installed collections are discovered through Racket's active collection and
package resolver. Ordinary library imports need no collection roots or aliases.
The existing WebRacket provider substitution policy still applies; explicit
aliases and artifact indexes take precedence. Host language support stays in
the host namespace. Runtime adapters introduced by expansion, such as keyword
procedure support, receive their own artifacts.
Discovery does not add new provider substitutions or make unsupported library
behavior compatible. For example, @tt{--alias racket/function webracket/function}
selects the existing function adapter; its installed source is found automatically.

Discovery happens during expansion, so it also handles imports introduced by
macros. A missing owned dependency is built before the suspended expansion
continues. Earlier transformer effects are not replayed. Each containing file
expands once in its own namespace. Dependencies used only at compile time produce expansion
artifacts but no Wasm. Runtime initialization follows the resolved linklet
graph, retaining imports needed only for their effects and initializing shared
dependencies once.

The output contains @tt{artifact-index.rktd}, an @tt{artifacts/} directory, and
@tt{build.json}. The index uses relative artifact paths and includes transitive
expansion and runtime dependencies. Copy the index and artifacts directory to
publish a package; do not copy @tt{.build-cache/} or producer sources.
Consume packages with repeated @tt{--artifact-index} options:

@shellblock{
racket pkgs/webracket-lib/compiler/build-modules.rkt --node --prefix demo --artifact-index local/library/artifact-index.rktd --dest local/app app/main.rkt
}

Published identities take precedence over source lookup. The driver uses their
compiled artifacts without falling back to a producer checkout. Installed
Racket language support is still required. A stale published expansion graph
reports which package module needs rebuilding. @tt{--compile-only} permits
compilation with dependency Wasm binaries absent. Its report lists the core
and runtime interfaces to pass to @tt{link-modules.rkt}; that separate link
operation needs no source or expansion artifacts.

When a published entry has no runtime interface, the driver recovers its
selected code phase from the compiled directory and generates Wasm in its
own cache. Recovery neither expands source nor executes module bodies or
transformers. Published packages remain unchanged. The manifest preserves
canonical imports, private bindings, and the lexical context needed to decode
syntax source locations; that context does not require access to producer files.

@subsection[#:tag "separate-module-caches"]{Caches and Incremental Rebuilds}

Use @tt{--artifact-cache directory} to share library expansion artifacts,
recovered reports, and generated Wasm between applications. The default is
@tt{.build-cache/generated} under the destination. Live builds recheck the
selected installation, source and textual include contents, expansion inputs,
and dependency interfaces. An implementation edit that preserves the interface
rebuilds its own Wasm; macro changes also invalidate affected expansions.
Recovery tracks the complete compiled directory and selected
module identity. Wasm reuse tracks the selected report, dependency interfaces,
initialization order, compiler options, target, and core ABI. Unused phase or
submodule edits can require fresh recovery while preserving existing Wasm.
Input integrity and expansion dependencies are validated before cache reuse.

The following files serve different purposes:

@itemlist[
  @item{@tt{.build-cache/} under @tt{--dest} holds private build state,
        extraction reports, and working generations for that application.}
  @item{@tt{--artifact-cache} selects the shared library store. It holds both
        publishable library packages and private recovery/build caches. Its
        entries distinguish compiler, host Racket, target, and compiler options.}
  @item{Published @tt{.wri} files describe runtime interfaces; @tt{.wre} and
        @tt{.zo} files preserve expansion interfaces and compiled Racket code.
        These are dependency inputs for source-free compilation. They are not
        disposable private caches when the producer sources are unavailable.}
  @item{The public host file and its Wasm files are the deployment output.
        Running them does not require private caches or expansion artifacts.}
]

Host Racket can also reuse its compiled language and library dependencies during
expansion. User modules keep opaque runtime imports, so host bytecode reuse does
not allow a consumer to inline a dependency's runtime implementation. Host
bytecode compatibility is checked separately from the Wasm runtime ABI.

A no-op build still checks inputs and artifact integrity. Zero expansion,
compilation, and linking counts therefore do not imply zero elapsed time.
Changing @tt{--jobs} changes scheduling only and does not invalidate artifacts.

@subsubsection{Validation Within a Build}

Overlapping dependency requests reuse parsed, validated manifests. Every
manifest lookup checks the current file contents, including replacements with
the same size and timestamp. Dependency binaries are checked again when their
artifacts are supplied or recovered. Phase fingerprints are reused only while
the dependency catalog is unchanged; adding an executable declaration in place
of an opaque runtime interface rechecks existing dependencies.

This validation cache exists only within a build or isolated expansion. It does
not share namespace instances, replay macro effects, or run dormant submodules.
Corrupt artifacts and stale expansion dependencies still report errors.

@subsubsection{Publishing and Cleaning Caches}

The shared store contains a @tt{libraries-...} package for each compiler,
host, target, and option combination. @tt{build.json}'s @tt{libraryIndex} names
the package index. These packages contain portable relative artifact paths;
installation locations and extraction reports are kept separately in private
cache directories. To publish the store, copy its @tt{libraries-...}
directories. Private caches and library sources are unnecessary.

Between builds, private caches can be removed to reclaim space; the next build
will repeat the work whose cache entries were removed. Already published hosts
and Wasm files remain runnable. Preserve published package indexes and their
referenced @tt{.wri}, @tt{.wre}, @tt{.zo}, and @tt{.wasm} files when relying on
source-free dependencies. Removing an entire shared artifact store also removes
its published library packages.

The ordinary pipeline's @tt{--provider-cache-dir}, @tt{--clear-provider-cache},
and @tt{--compiled-output-cache-max-*} options do not manage this store.
Use @tt{--artifact-cache} for separate-module builds.

Pass @tt{--artifact-only} to discover installed dependencies exclusively from
that published store. The application source and installed Racket language
support remain necessary. Missing catalog entries report an error instead of
probing a producer checkout. A missing library Wasm file, previously unused
phase, or submodule can be generated from its compiled expansion directory,
without modifying the published package:

@shellblock{
racket pkgs/webracket-lib/compiler/build-modules.rkt --node --artifact-cache local/library-store --artifact-only --prefix app --dest local/app app/main.rkt
}

These discovery options are also available through
@tt{webracket --separate-modules}.

The manual @tt{compile-artifact} operation takes a @tt{.wre} input instead
of source. Supply runtime dependency interfaces with @tt{--interface}, and
the complete expansion family and its dependencies with
@tt{--expansion-interface}. Its optional @tt{--recovery-cache} retains recovered
reports. For example, for a single-module family:

@shellblock{
racket pkgs/webracket-lib/compiler/compile-module.rkt --node --runtime local/sdk/core.wri --interface local/sdk/module-protocol.wri --dest local/library-wasm compile-artifact local/library/library.wre
}

Older expansion manifests remain readable. Artifact-only compilation accepts
them when their stored metadata can be recovered exactly; otherwise it asks
for the package to be republished. An advertised runtime artifact with invalid
bytes still reports an integrity error.

Repeating the root command checks content fingerprints and reuses unchanged
stages. An unchanged build performs no recovery, expansion, compiler invocation, assembly,
or linking. Runtime implementation edits rebuild the changed module and
relink. Macro and shifted-dependency edits invalidate affected expansions;
unchanged generated runtime code retains its Wasm bytes and timestamp.
Resolution changes, added and removed imports, host inputs, and compiler
configuration are also tracked. Unreachable source edits do not trigger work.

@subsection[#:tag "separate-module-workers"]{Parallel Workers and Timings}

Separately compiled browser applications prepare up to four Wasm artifacts
concurrently. @tt{--browser-load-concurrency N} changes that limit; @tt{1}
prepares them sequentially. A slot covers fetching the complete response,
native Wasm compilation, and interface validation. Instantiation and module
initialization retain dependency order, and a shared artifact is fetched and
compiled once. A failed preparation stops queued work and prevents application
entry; outstanding native compilations may finish because the browser API
does not provide cancellation.

This browser setting is independent of @tt{--jobs}, which controls Racket
compiler workers. Changing only @tt{--browser-load-concurrency} regenerates
the loader and reuses compiled module artifacts. The standalone
@tt{link-modules.rkt} command also accepts the option, including when dependency
sources are unavailable. It requires a positive integer no greater than
@tt{9007199254740991}; the normal CLI also requires @tt{--browser} and
@tt{--separate-modules}. More concurrent loads can reduce network waits, but
the best limit depends on the browser, device, and connection.

@tt{--jobs N} limits the number of active compiler workers in each stage.
@tt{N} must be a positive integer; the default, @tt{1}, runs expansion and Wasm
compilation in the coordinator. Larger values use persistent Racket processes:

@shellblock{
webracket --separate-modules --browser --jobs 8 --timings \
  --artifact-cache local/library-cache --dest local/app app/main.rkt
}

First, up to @tt{N} workers expand independent source files. A file and its
submodules form one expansion job. When expansion needs a dependency, the worker
suspends that exact context and can work on another file. The coordinator
resolves the dependency and resumes the waiting context without repeating macro
effects. Imports introduced by macros are discovered during real expansion;
a shared dependency is expanded once.

After expansion and graph preparation, a second pool of up to @tt{N} workers
compiles prepared runtime modules and assembles Wasm. The two pools do not
overlap. Dependency discovery, shared cache publication, and linking remain
coordinator operations. Core and protocol preparation remain serial. Compiler
workers do not add parallel execution to the generated application.

Each expansion context has its own namespace and parameter environment. Waiting
contexts still consume memory, so @tt{--jobs} bounds active workers, not total
memory or the number of suspended modules. More workers need not make small
builds faster: startup, dependencies, and coordination can dominate. A no-op
build starts no workers.

Workers write private artifact generations. The coordinator validates completed
results before publishing them. A failure or interruption stops the workers and
leaves the previously published application usable. For the normal CLI,
@tt{build.json}'s @tt{host} names the public loader under @tt{--dest}, while
@tt{linkedHost} identifies its private generation. The direct build driver
returns the private loader. Use separate output directories for concurrent
builds; writes to a shared artifact store are coordinated by its build lock.

@tt{--timings} and @tt{build.json} report the actual work performed:

@itemlist[
  @item{@tt{expansions}, @tt{compilations}, @tt{assemblies}, and @tt{links}
        count work rather than the number of cached artifacts examined.}
  @item{@tt{expansionPoolMilliseconds} measures expansion and graph preparation
        elapsed time. @tt{workerPoolMilliseconds} measures the Wasm worker stage.}
  @item{@tt{expansionMilliseconds}, @tt{compileMilliseconds}, and
        @tt{assemblyMilliseconds} sum per-job elapsed work. Parallel jobs overlap;
        these sums must not be added to the pool times or treated as wall time.}
  @item{@tt{expansionWorkerProcesses}, @tt{workerProcesses},
        @tt{peakExpansionWorkers}, and @tt{peakWorkers} describe worker use.
        @tt{expansionWorkerEvents} records starts, suspensions, resumptions, and
        finishes; @tt{workerEvents} records Wasm jobs.}
  @item{@tt{linkMilliseconds}, @tt{sdkMilliseconds}, and
        @tt{publicationMilliseconds} report linking, runtime preparation, and
        public-output copying. @tt{validationAndSchedulingMilliseconds} covers
        remaining validation and coordination work.}
]

Per-module events and Wasm sizes are also recorded. Compile-only reports omit
dependency binary sizes. Compare complete command elapsed time and stage wall
times when choosing a worker count. Actual dependency cycles remain unsupported.

On November 30, 2026, the same frozen 312-file math-editor workload was measured
with eight process workers, installed Racket 9.3.0.2, empty artifact/output
directories, reused host bytecode, and the compile server disabled. One cold run
before and one after validation reuse gave:

@tabular[#:sep @hspace[2]
 (list (list @bold{Measurement} @bold{Before} @bold{After})
       (list "Complete CLI build" "501.74 s" "152.89 s")
       (list "Expansion and preparation" "446.93 s" "90.65 s")
       (list "Wasm worker stage" "39.95 s" "48.83 s")
       (list "Linking" "0.169 s" "0.175 s")
       (list "No-op CLI rebuild" "13.01 s" "9.32 s"))]

The complete cold build was 3.28 times faster in this comparison. Both builds
expanded 143 source families and compiled 141 runtime modules. The Wasm stage
did not improve; this measurement shows the benefit of reducing repeated
expansion validation, not a universal speedup from adding workers.

@subsection[#:tag "submodule-artifacts"]{Submodule Artifacts}

Expansion artifacts and the build driver support @tt{module}, @tt{module*}, and
@tt{module+}, including nested submodules. Racket expands the containing file
once; each reachable runtime submodule then has its own interface and Wasm artifact.
The expansion manifests refer to the complete native linklet directory, which
preserves lexical bindings and compile-time code. Publish the complete artifact
index so consumers can declare the family without reading its source. Manual
compilation requires the @tt{.wre} interfaces for the complete dependency
family, including its containing module and siblings.

Imports can use @tt{(submod "library.rkt" child)}, relative @tt{"."} and
@tt{".."} paths, and collection aliases. A module identity consists of a logical
file identity and a sequence of submodule names. Artifact catalogs encode the
names separately from file paths, so a child named @tt{tools} cannot collide
with a file named @tt{library/tools.rkt}. Top-level identities are unchanged;
phase-zero submodule runtime interfaces use version 3, expansion manifests
use version 4, and build indexes use version 2. The core Wasm ABI is unchanged.

Select an entry with @tt{--submodule}; repeat the option for nested names:

@shellblock{
racket pkgs/webracket-lib/compiler/build-modules.rkt --node --prefix demo --submodule main --dest local/app app/library.rkt
}

The manual compiler accepts the same selector with @tt{--expansion} or
@tt{compile-expansion}; the standalone linker accepts it with @tt{--root}.
Selecting an independent child does not initialize its parent merely because
they share a file. A @tt{module*} with @tt{#f} shares the parent's private
bindings through canonical module cells. Racket combines repeated @tt{module+}
fragments in source order. Unselected @tt{main} and @tt{test} bodies remain
dormant, and only the runtime modules reachable from the selected entry are
linked. Expansion still processes the containing file and its compile-time
dependencies, including those of unused children.

An edit re-expands the containing file, then compares each module separately.
Changing one child's runtime body emits only that child's Wasm when other
modules' generated code and interfaces remain unchanged. Macro and shifted
dependency changes invalidate affected consumers. Editing an unused
@tt{module+ test} body updates expansion artifacts without emitting application
Wasm or relinking. A no-op build performs none of those stages. Containment
alone creates no dependency edge; actual dependency cycles remain unsupported.

@subsection[#:tag "manual-module-artifacts"]{Manual Runtime and Provider Artifacts}

The manual artifact commands expose the stages coordinated by
@tt{--separate-modules}. The current core/provider interface separates the core
from library implementations and does not use an application profile. Prepare
the core and the module protocol in separate operations:

@shellblock{
racket pkgs/webracket-lib/compiler/compile-module.rkt --node --dest local/core prepare-core -
racket pkgs/webracket-lib/compiler/compile-module.rkt --node --runtime local/core/core.wri --dest local/protocol compile-protocol -
}

The core package contains @tt{core.wri} and @tt{core.wasm}. Its interface records
the shared GC types, typed exports, global mutability, value tags, target, and
semantic ABI version. Function bodies, provider implementations, provider
inventories, and installation paths do not determine that ABI. Changes to
calling conventions that preserve Wasm signatures require a semantic ABI
version change.

Compile a provider with a stable identity and any collection aliases:

@shellblock{
racket pkgs/webracket-lib/compiler/compile-module.rkt --node --runtime local/core/core.wri --module-id webracket/bool --module-path racket/bool --interface local/protocol/module-protocol.wri --dest local/bool compile-provider pkgs/webracket/bool.rkt
}

The interface publishes all public runtime values, including re-export origins.
Its identity and @tt{--module-path} aliases resolve collection imports from the
catalog before filesystem lookup. Pass dependency interfaces with repeated
@tt{--interface} options to either @tt{compile-provider} or @tt{compile}.
Compilation requires only the core interface, the dependency interfaces, the
source being compiled, and the installed host language support. Dependency
sources, bytecode, caches, and Wasm binaries may be unavailable.

Link with @tt{--runtime local/core/core.wri} and the provider and user-module
interfaces. The linker loads only the graph reachable from @tt{--root}, orders
initialization, and instantiates each canonical provider once. Modules compiled
with different provider catalogs can link together when their required
interfaces and core ABI agree. Side-effect-only imports remain initialization
dependencies. Relative file imports, collection imports, renamed exports, and
live mutable re-exports share the same module-cell protocol.

After an implementation edit, compile that provider and relink. A private
dependency change updates its initialization requirements without changing its
public fingerprint. Consumer binaries remain reusable while their required
interfaces match. Repeating a compilation validates the extraction inputs and
reuses the existing Wasm when the build key matches; unrelated catalog entries
do not force compilation. Reports separate extraction, compilation, assembly,
and linking times and include binary and interface sizes.

Without @tt{--expansion}, this remains an experimental acyclic runtime-value
interface: syntax exports and explicit expansion-time imports are rejected. Use
@tt{--browser} consistently for a browser artifact set. Version 1 runtime bundles
remain supported by the earlier @tt{prepare-runtime} workflow; the two interface
versions cannot be mixed within a graph.

@subsection[#:tag "compiled-expansion-artifacts"]{Compiled Expansion Artifacts}

Add @tt{--expansion} to @tt{compile-provider} or @tt{compile} to publish and
consume macro bindings. Alongside the Wasm binary and @tt{.wri} runtime
interface, this writes a @tt{.wre} expansion manifest and a @tt{.zo} file.
The latter is Racket's serialized linklet directory, preserving phase linklets,
binding metadata, and the language's runtime-configuration submodule. It is
not reconstructed from macro source or decompiled transformer expressions.

A dependency used only during expansion needs no Wasm artifact or core:

@shellblock{
racket pkgs/webracket-lib/compiler/compile-module.rkt --module-id demo/helper --dest local/helper compile-expansion helper.rkt
racket pkgs/webracket-lib/compiler/compile-module.rkt --node --expansion --runtime local/core/core.wri --module-id demo/macros --interface local/protocol/module-protocol.wri --expansion-interface local/helper/helper-*.wre --dest local/macros compile-provider macros.rkt
}

Pass @tt{--expansion-interface} for each compile-time dependency, including
transitive dependencies. A runtime dependency's @tt{.wri} names its companion
@tt{.wre}; place both files and the named @tt{.zo} together. Consumers need
their own source, these published interfaces and expansion directories, and
installed host language support. Dependency sources, original build trees,
private caches, and Wasm binaries may be absent. Collection aliases and
relative imports resolve through the artifact catalog before source loading.

The prototype supports ordinary macro exports, procedural transformers,
@tt{begin-for-syntax}, transitive @tt{for-syntax} imports, macro re-exports, and
rename transformers. Racket's indirect exports identify private runtime
bindings referenced by macros. Those bindings use module cells; bytecode slot
numbers are not part of the Wasm interface. Expansion visits modules without
running their phase-zero initialization. Compile-time output is captured in
the JSON report's @tt{expansionOutput} field.

Core primitive re-exports, including renamed exports, retain their canonical
core bindings. Library operations such as @tt{format} retain their provider
ownership.

Expansion fingerprints track syntax separately from runtime implementations.
Integer import shifts compose across dependency paths; label shifts track
binding metadata without including executable bodies. A body
edit can therefore change a directory's bytes without invalidating ordinary
consumers. Changed macro source locations remain observable expansion inputs;
they can require re-expansion even when the generated runtime code is
unchanged. Wasm reuse depends on that generated code and its interfaces, so
re-expansion alone does not force code generation or assembly. Rebuild stale
expansion dependencies before compiling their consumers.

Host compatibility records Racket's version and VM separately from the core
Wasm ABI. Reports include expansion, code-generation, and assembly times,
cache counts, and separate directory, manifest, interface, and Wasm sizes.
Linking still needs only runtime interfaces and Wasm binaries: all expansion
artifacts and sources may be removed before linking. Dependency cycles remain
outside this prototype's scope.

The build driver supports @tt{for-template}, @tt{for-label}, and integer
@tt{for-meta} shifts. A negative shift can bring a @tt{begin-for-syntax}
value into runtime: the compiler emits the corresponding code-phase linklet
as a separate Wasm artifact. Each module and code phase has distinct cells
and initializes once. Re-exports retain the defining phase's cells.
Dependencies reached through a phase with no code are still followed, so
runtime side effects behind a transformer helper are preserved.

Phase-zero identities remain unchanged. Other code phases append
@tt["@"] and the integer phase to the complete module identity, for example
@tt["demo/library@1"]. Their runtime interfaces use version 4; expansion
manifests use version 4 and retain individual phase fingerprints and portable
import identities. The core ABI is unchanged. Only runtime-reachable phases
produce Wasm. Publish the complete expansion family; a consumer can generate
missing runtime artifacts from its compiled directories, including previously
unused phases and submodules. Label-only dependencies produce no runtime artifact.

@subsection{Legacy Source-Tree Prototype}

The earlier @tt{separate-modules.rkt} entry point remains available for
prototype development. Its restrictions and cache layout below apply only to
that entry point. Use @secref["separate-module-builds"] for current applications.

This source-tree prototype compiles each local runtime module to its own Wasm
binary. It uses the shared core runtime and one bundle for library providers.
From the repository root, run:

@shellblock{
racket pkgs/webracket-lib/compiler/separate-modules.rkt --node --run --dest local/separate test/separate-modules/main.rkt
}

Use @(flag "--browser") instead of @(flag "--node --run") to generate an HTML
loader. Serve the output directory over HTTP. Node and browser artifacts have
separate cache entries.

Each declared runtime export has a stable module-variable cell identity.
The versioned interface does not expose private generated names or function
implementations. The loader checks interface fingerprints, shares the runtime
and value representation, and initializes modules in dependency order.

The output @tt{main.modules.json} records each module's interface fingerprint,
binary hash, size, compilation and assembly counts, and elapsed time. The
@tt{.separate-module-cache} directory holds reusable artifacts. An unchanged
module needs no lowering, compilation, or assembly. Editing an implementation
keeps its consumers' binaries when their imported bindings still exist.
An unchanged output binary is left untouched.

Source extraction reuses compiled Racket host dependencies. User modules are
compiled from source against opaque declarations of their dependencies' public
bindings, so a consumer cannot inline an implementation from a user @tt{.zo}
file. Renamed exports and local re-exports preserve binding identity and live
mutation. Extraction reports are cached by source contents, imported interfaces,
host dependencies, and compiler policy. The @tt{extraction} records in
@tt{main.modules.json} include report-cache hits, actual host-file loads, and
phase timings. Changed host dependencies rebuild a private host environment
under the provider cache before extraction resumes.

This is an opt-in prototype for acyclic runtime dependencies between ordinary
@tt{#lang webracket/base} modules. Local syntax exports and explicit expansion
dependencies, including @racket[for-syntax] and @racket[include], are rejected.
The prototype does not yet support dependency cycles, the console bridge, or
combining its output with the other provider-module modes. It does not change
the ordinary compiler entry point.

@subsection{Legacy Bundled Runtime Artifacts}

The version 1 artifact workflow bundles library providers with a runtime
profile. It is retained for compatibility; current builds use the independent
core and provider artifacts in @secref["manual-module-artifacts"]. For a version 1
package, prepare a runtime from a profile that exercises the provider bindings
the application needs:

@shellblock{
racket pkgs/webracket-lib/compiler/compile-module.rkt --node --dest local/sdk prepare-runtime test/separate-modules/runtime-profile.rkt
}

This profile selects the module protocol and exception-handler helpers. The
profile body is discarded. The portable runtime package consists of
@tt{runtime.wri}, @tt{providers.wasm}, and @tt{core.wasm}. A different provider
profile requires a new runtime package; compilation reports unavailable provider
bindings instead of discovering and compiling additional providers silently.

Compile each source with an explicit logical module identity and dependency
interfaces. Identities are project-relative paths without @tt{.rkt}, such as
@tt{demo/counter}; they must agree with relative file imports within the project.
They do not depend on the checkout directory or which module is the application
root.

@shellblock{
racket pkgs/webracket-lib/compiler/compile-module.rkt --node --runtime local/sdk/runtime.wri --module-id demo/counter --dest local/artifacts compile test/separate-modules/counter.rkt
racket pkgs/webracket-lib/compiler/compile-module.rkt --node --runtime local/sdk/runtime.wri --module-id demo/main --interface local/artifacts/counter-*.wri --dest local/artifacts compile test/separate-modules/main.rkt
}

Each invocation emits one @tt{.wasm} file, its versioned @tt{.wri} interface,
and a @tt{.compile.json} diagnostic report. Dependency sources, @tt{.zo} files,
extraction caches, and dependency Wasm binaries are unnecessary during
compilation. Supply interfaces for re-export origins as well as direct imports.
Compiled host support for the Racket language and its macros remains available.

Link the finished artifacts in a separate invocation:

@shellblock{
racket pkgs/webracket-lib/compiler/link-modules.rkt --root demo/main --runtime local/sdk/runtime.wri --dest local/linked local/artifacts/*.wri
node local/linked/main.js
}

Linking checks interface fingerprints, required exports, binary digests, and
the shared runtime ABI, then orders initialization and writes a loader. It does
not extract sources, compile modules, or assemble Wasm. All application sources
and compilation caches may be unavailable. Artifact packages can be moved before
linking; each interface locates its binary by a relative filename.

Every module artifact exports both @tt{initialize} and @tt{entry}. Its body runs
once whether it is used as a dependency or selected as the root. Public
fingerprints exclude implementation imports and binary contents. After changing
one module's implementation, compile that module again and relink the existing
consumer artifacts. The consumer sources are unnecessary, provided their
required public interfaces still match.

Use @(flag "--browser") for runtime preparation and each module compilation to
produce a browser artifact set; linking then writes @tt{main.html}. Serve the
linked directory over HTTP. Runtime preparation, compilation, and linking each
report their own elapsed milliseconds. The reports exclude process startup.
This artifact path has the same runtime-only, acyclic scope as the source-tree
prototype and currently supports relative file imports between user modules.

@section{Quick Start (CLI)}

Minimal compile:

@shellblock{
webracket --node program.rkt
}

Compile and run immediately in Node mode:

@shellblock{
webracket --node --run program.rkt
}

In most cases, you will want to use @shell-code{--dest generated} as well.


@section{Common Tasks}

Compile with default output names:

@shellblock{
webracket --node program.rkt
}

Choose explicit output files:

@shellblock{
webracket --node --wat-file out/program.wat --wasm-file out/program.wasm --host-file out/program.js program.rkt
}

Choose a destination directory for the default outputs:

@shellblock{
webracket --node --dest out program.rkt
}

Explicit @shell-code{--wat-file}, @shell-code{--wasm-file}, and @shell-code{--host-file}
options still take precedence over @shell-code{--dest}.

Target browser host generation:

@shellblock{
webracket --browser program.rkt
}

Browser output must be served over HTTP. In most cases, you will want to use
a local web server during development. If you attempt to open the host @tt{.html} file
directly, the browser security policy will block the loading of the WebAssembly files.

@margin-note{The console bridge installs a global object @tt{WR} in the
JavaScript environment. You can use this to inspect and call exposed WebRacket bindings
from the JavaScript console. This is mainly useful while debugging.}
Target browser host generation with the browser console bridge enabled:

@shellblock{
webracket --browser --console-bridge program.rkt
}

@section{Compiler Debugging}

Dump compiler passes (limit to 25 dumps):

@shellblock{
webracket --node --dump-passes tmp/passes --dump-passes-limit 25 program.rkt
}

Print timing information:

@shellblock{
webracket --node --timings program.rkt
}

Timing tables show elapsed seconds to three decimal places. Compiler pass
times exclude the cost of counting intermediate nodes and writing pass dumps;
that diagnostic overhead is reported separately below the pass table. Use
builds without pass dumps when comparing compilation performance.

Write pretty-formatted WAT (default is a single line):

@shellblock{
webracket --node --pretty-wat program.rkt
}

Print all known primitives:

@shellblock{
webracket --list-primitives
}



@section{Output Files And Defaults}

For input @tt{program.rkt} in ordinary compilation, default outputs are listed
below. Separate-module builds use the host and content-addressed artifacts
described in @secref["separate-module-builds"].

@itemlist[
  @item{@tt{program.wat}: Text-form WebAssembly for the program module. Useful
        for inspection and debugging.}
  @item{@tt{program.wasm}: Binary WebAssembly for the program module, produced
        from @tt{program.wat}.}
  @item{@tt{webracket-runtime-<fingerprint>.wasm}: Reusable runtime module.
        The fingerprint is stable for identical runtime contents, so multiple
        programs can share the same runtime file.}
  @item{@tt{webracket-ffi-<fingerprint>.wasm}: Optional reusable FFI module,
        emitted when direct JavaScript FFI wrappers are active.}
  @item{@tt{program.wasm.map.sexp}: Label-map metadata used to map generated
        code labels back to source-oriented information.}
  @item{@tt{program.js} (Node mode default): Host support file that loads the
        program module and any reusable runtime/FFI modules, then provides the
        environment needed to run in Node.js.}
  @item{@tt{program.html} (browser mode default): Host support file that loads
        the program module and any reusable runtime/FFI modules, then provides
        the environment needed to run in a browser.}
]


@section{Complete Option Reference}

Separate compilation:

@itemlist[
  @item{@(flag "--separate-modules"): Build independent module artifacts with
        incremental reuse. Requires module input and a local compiler.}
  @item{@(flag "--project-root <dir>"): Root of owned project sources;
        defaults to the input file's directory.}
  @item{@(flag "--prefix <name>"): Logical prefix for project module identities.}
  @item{@(flag "--artifact-index <path>"): Use a published dependency index;
        repeat for multiple packages.}
  @item{@(flag "--artifact-cache <dir>"): Shared library artifact store;
        defaults to @tt{.build-cache/generated} under @tt{--dest}.}
  @item{@(flag "--artifact-only"): Discover library dependencies exclusively
        from the published artifact store.}
  @item{@(flag "--compile-only"): Compile against dependency interfaces without
        linking or reading dependency Wasm. Publishes no loader.}
  @item{@(flag "--collection <name> <dir>"): Add an owned collection source
        root; repeat for multiple collections.}
  @item{@(flag "--alias <collection/name> <module-id>"): Map a collection import
        to a logical module identity; repeat for multiple aliases.}
  @item{@(flag "--submodule <name>"): Select an entry submodule; repeat for
        nested names.}
  @item{@(flag "--jobs <N>"): Maximum active workers per expansion or Wasm
        stage. Requires a positive integer; defaults to @tt{1}.}
  @item{@(flag "--browser-load-concurrency <N>"): Maximum concurrent browser
        artifact preparations. Defaults to @tt{4}; requires @tt{--browser}.
        Changing this limit affects only the loader.}
]

These graph and worker options require @tt{--separate-modules}. See
@secref["separate-compilation"] for examples, supported option combinations,
cache behavior, and publication.

Run behavior:

@itemlist[
  @item{@(flag "-r") / @(flag "--run"): Run the compiled program after generation (Node mode only).}
]

Target selection (mutually exclusive):

@itemlist[
  @item{@(flag "-n") / @(flag "--node"): Generate Node host output (default).}
  @item{@(flag "-b") / @(flag "--browser"): Generate browser host output.}
]

Output path options:

@itemlist[
  @item{@(flag "--wat-file <path>"): Explicit program WAT output path.}
  @item{@(flag "--wasm-file <path>"): Explicit program WASM output path.}
  @item{@(flag "--host-file <path>"): Explicit generated host output path.}
  @item{@(flag "--dest <dir>"): Write the default outputs under @tt{<dir>}.}
]

Debug and inspection options:

@itemlist[
  @item{@(flag "-v") / @(flag "--verbose"): Verbose compiler messages.}
  @item{@(flag "--list-primitives"): Print sorted primitive names and exit.}
  @item{@(flag "--console-bridge"): In browser mode, install @tt{globalThis.WR} so the browser console can inspect and call exposed WebRacket bindings.}
  @item{@(flag "--no-console-bridge"): Disable the browser console bridge (default).}
  @item{@(flag "--label-map-forms"): Include heavyweight source form payloads in @tt{.wasm.map.sexp}.}
  @item{@(flag "--no-label-map-forms"): Omit source form payloads in @tt{.wasm.map.sexp} (default).}
  @item{@(flag "--dump-passes <dir>"): Write per-pass dumps to @tt{<dir>}.}
  @item{@(flag "--dump-passes-limit <n>"): Limit pass dumps; @tt{0} means no dumps.}
  @item{@(flag "--timings"): Print timing breakdown for compilation stages.}
  @item{@(flag "--no-pretty-wat"): Write @tt{.wat} without pretty formatting (default).}
  @item{@(flag "--pretty-wat"): Write @tt{.wat} with pretty formatting.}
  @item{@(flag "--production") omits Wasm debugging names by default.
        See @secref["production-builds"].}
  @item{@(flag "--strip-wasm-names") removes custom @tt{name} sections.
        @(flag "--no-strip-wasm-names") keeps them.}
  @item{@(flag "--closed-world") limits private runtime exports to the linked package.}
]

Virtual filesystem options:

@itemlist[
  @item{@(flag "--vfs-file VFS=PATH"): Preload a Node host file into a VFS file.}
  @item{@(flag "--vfs-url VFS=URL"): Fetch a URL into a VFS file.}
  @item{@(flag "--vfs-text VFS=TEXT"): Embed inline text as a VFS file.}
  @item{@(flag "--vfs-base64 VFS=BASE64"): Embed small inline base64 bytes as a VFS file.}
  @item{@(flag "--vfs-mkdir VFS"): Create an empty VFS directory.}
  @item{@(flag "--vfs-dir VFS=PATH"): Preload a Node host directory into a VFS directory.}
  @item{@(flag "--vfs-tar-file VFS=PATH"): Mount a Node host tar archive as a read-only VFS subtree.}
  @item{@(flag "--vfs-tar-url VFS=URL"): Mount a tar archive fetched by URL as a read-only VFS subtree.}
]

Sources ending in @tt{.tar.gz} or @tt{.tgz} are treated as gzip-compressed tar
archives. For a tutorial and compatibility notes, see @secref["files-and-vfs"].

@section{Legacy Standard Library And Manual FFI}

Most module-based programs should use @racket[require] forms in the source
module instead of manual standard-library or @tt{.ffi} command-line flags.
The following options remain available for legacy inputs and diagnostics.

Legacy standard library inclusion:

@itemlist[
  @item{@(flag "--stdlib"): Include the legacy standard library.}
  @item{@(flag "--no-stdlib"): Do not include the legacy standard library (default).}
]

Manual FFI:

@itemlist[
  @item{@(flag "--ffi <file>"): Add an @tt{.ffi} input file; may be repeated.}
]

Legacy examples:

@itemlist[
  @item{@shell-code{webracket --node --stdlib program.rkt}}
  @item{@shell-code{webracket --node --ffi dom --ffi standard program.rkt}}
  @item{@shell-code{webracket --list-primitives --ffi dom --ffi standard}}
]

@section{Internal And Advanced Options}

These options are mainly for compiler development, module-bridge debugging,
performance investigation, and staged-provider experiments. They are useful
when reducing WebRacket bugs, but ordinary programs usually should not need
them.

Compiler tool environment options:

@itemlist[
  @item{@(flag "--exec-path-from-shell"): First look for required compiler executables in the inherited process environment; if one is absent, import @tt{PATH} and @tt{MANPATH} from the login shell and try again (default). Inherited path entries retain precedence over login-shell entries.}
  @item{@(flag "--no-exec-path-from-shell"): Look for required compiler executables only in the current process environment. This is useful for tests, CI, and environment managers that already provide the desired @tt{PATH}.}
]

Module and provider options for the ordinary pipeline are listed below.
Separate-module builds use the artifact store described in
@secref["separate-module-caches"].

@itemlist[
  @item{@(flag "--webracket-module-bridge"): Force @tt{#lang webracket/base} or @tt{#lang webracket/full} through the module bridge.}
  @item{@(flag "--provider-substitutions"): Enable Goal 1 provider substitutions (default).}
  @item{@(flag "--no-provider-substitutions"): Disable Goal 1 provider substitutions for diagnostics.}
  @item{@(flag "--provider-cache-dir <dir>"): Use @tt{<dir>} for provider-slice caches.}
  @item{@(flag "--compiled-output-cache-max-bytes <bytes>"): Retain at most @tt{<bytes>} of complete compilation-output bundles (default: 1073741824).}
  @item{@(flag "--compiled-output-cache-max-entries <count>"): Retain at most @tt{<count>} complete compilation-output bundles (default: 12). The cache prunes after a successful write, evicting least-recently-used safe entries. A bundle currently being written, locked by another compiler, incomplete, malformed, or containing unexpected files is retained; consequently these limits are best-effort rather than a hard disk quota. A limit of 0 retains the just-written bundle but evicts other eligible bundles.}
  @item{@(flag "--provider-cache-report"): Print provider-cache entries and exit.}
  @item{@(flag "--clear-provider-cache"): Delete the provider cache directory before compiling.}
  @item{@(flag "--force-provider-cache-refresh"): Regenerate provider cache artifacts even when fingerprints match.}
]

Staged provider options:

@itemlist[
  @item{@(flag "--io-format-provider"): Compose the staged original-Racket @tt{io/format} provider.}
  @item{@(flag "--no-io-format-provider"): Disable the staged @tt{io/format} provider for debugging.}
  @item{@(flag "--expander-read-provider"): Compose the staged original-Racket @tt{expander/read} provider. This is needed by programs that use datum @racket[read].}
  @item{@(flag "--no-expander-read-provider"): Disable the staged @tt{expander/read} provider (default).}
  @item{@(flag "--expander-read-syntax-provider"): Compose the private staged original-Racket @tt{read-syntax} provider.}
  @item{@(flag "--no-expander-read-syntax-provider"): Disable the private staged @tt{read-syntax} provider (default).}
]

Runtime output options:

@itemlist[
  @item{@(flag "--split-runtime"): Emit separate program and runtime Wasm modules (default).}
  @item{@(flag "--no-split-runtime"): Emit one monolithic Wasm module.}
  @item{@(flag "--split-runtime-cache-reference"): In Node split-runtime mode,
        read the stable runtime Wasm directly from the runtime cache. This requires the cache to be prewarmed.}
  @item{@(flag "--no-split-runtime-cache-reference"): Write the
        content-addressed runtime Wasm file next to the program output (default).}
  @item{@(flag "--split-runtime-core-url <url>"): In browser split-runtime mode,
        fetch a prewarmed runtime Wasm file from @tt{<url>} instead of writing a local runtime file.}
  @item{@(flag "--no-split-runtime-core-url"): Write the browser runtime Wasm file next to the program output (default).}
  @item{@(flag "--split-runtime-core-only"): Split only registered core-runtime helpers into the runtime module.}
  @item{@(flag "--no-split-runtime-core-only"): Use the classified runtime/program split strategy (default).}
  @item{@(flag "--split-runtime-provider-module"): Experimental: for module-language input,
        emit a separate, cached @tt{webracket-providers-<fingerprint>.wasm} alongside
        the runtime and application. The loader initializes the shared runtime once,
        then the providers, then the application. Application edits that preserve the
        provider bundle and exported interface reuse the provider binary.
        Requires @(flag "--split-runtime") and cannot be combined with
        @(flag "--split-runtime-core-only") or @(flag "--split-runtime-provider-runtime").}
  @item{@(flag "--no-split-runtime-provider-module"): Disable the separate provider module (default).}
  @item{@(flag "--split-runtime-provider-runtime"): For module-language input, merge cached module-bridge provider fragments into the runtime module.}
  @item{@(flag "--no-split-runtime-provider-runtime"): Keep module-bridge provider fragments in the program module (default).}
  @item{@(flag "--split-runtime-ffi-module"): Explicitly emit active direct FFI
        wrappers as a separate FFI Wasm module. This is the default in compatible split-runtime modes when FFI wrappers are active.}
  @item{@(flag "--no-split-runtime-ffi-module"): Keep active direct FFI wrappers in the program module,
        or in the shared runtime when @(flag "--split-runtime-provider-module") is enabled.}
]



Experimental compiler options:

@itemlist[
  @item{@(flag "--alpha-rename-profile"): Print alpha-rename/pass1 counters and helper timings.}
  @item{@(flag "--simplify-profile"): Print simplify-LFE rule and shape diagnostics.}
  @item{@(flag "--enable-simplify"): Run the early simplify-LFE pass.}
  @item{@(flag "--debug-allocations"): Emit allocation instrumentation, disabled by default.
        In an instrumented build, @tt{(webracket-debug-allocation-budget! n)}
        resets the allocation counters and enables counting with a positive budget.
        Exhausting the budget traps; zero disables counting.
        A positive budget in a build without instrumentation raises an error
        asking for this flag. Use the same option when prewarming a split runtime.}
  @item{@(flag "--debug-procedures"): Emit procedure debug IDs and invocation probes,
        disabled by default and independent of @(flag "--debug-allocations").
        In an instrumented build, @tt{(webracket-debug-invoke-budget! n)}
        resets the invocation counter and enables counting with a positive budget.
        Exhausting the budget logs the current procedure and traps; zero disables counting.
        A positive budget without instrumentation raises an error asking for this flag.
        Ordinary procedure names and arity checks are available in both modes.
        Callback debug-ID lookup returns @racket[#f] when no debug ID is present.
        Use the same option when prewarming a split runtime.}
  @item{@(flag "--frontend-cache"): Cache serialized post-unexpand frontend syntax in the project provider cache. This is experimental and opt-in.}
  @item{@(flag "--no-frontend-cache"): Disable frontend syntax caching (default).}
  @item{@(flag "--module-bridge-elide-public-cells"): Expose safe module-bridge public exports as plain values.}
  @item{@(flag "--tree-shake"): Tree-shake runtime primitives (default).}
  @item{@(flag "--no-tree-shake"): Do not tree-shake runtime primitives.}
  @item{@(flag "--tree-shake-report <file>"): Write the runtime primitive report to @tt{<file>}.}
  @item{@(flag "--letrec-basic"): Use the basic letrec lowering strategy.}
  @item{@(flag "--letrec-waddell"): Use the Waddell letrec lowering strategy.}
  @item{@(flag "--letrec-scc"): Use the SCC letrec lowering strategy (default).}
  @item{@(flag "--print-top-level-results"): Print each top-level expression result with @racket[print].}
  @item{@(flag "--list-provider-slices"): Print original-Racket provider slices and exit.}
]

Local server options:

The local compile server reduces compiler startup costs by keeping one
Racket process warm across repeated compiles.  It is especially useful
with prewarmed split-runtime caches, where the user program can avoid
both rebuilding the shared runtime and reloading the compiler process.
Starting the server does not by itself route compiles through it;
set @tt{WEBRACKET_COMPILE_SERVER=1} to route ordinary compile commands
through the server.  Server state defaults to a checkout-local
@filepath{tmp/webracket-compile-server-...} directory; set
@tt{WEBRACKET_COMPILE_SERVER_STATE_DIR} to choose a different location.

@itemlist[
  @item{@(flag "--server-start"): Run the local compile server in the foreground.}
  @item{@(flag "--server-status"): Print local compile server status and exit.}
  @item{@(flag "--server-stop"): Stop the local compile server and exit.}
]

@section{Command-Line Examples}

@itemlist[
  @item{@shell-code{webracket --node program.rkt}}
  @item{@shell-code{webracket --list-primitives}}
  @item{@shell-code{webracket --node --run program.rkt}}
  @item{@shell-code{webracket --browser program.rkt}}
  @item{@shell-code{webracket --node --wat-file out/program.wat --wasm-file out/program.wasm --host-file out/program.js program.rkt}}
  @item{@shell-code{webracket --node --dest out program.rkt}}
  @item{@shell-code{webracket --node --dump-passes tmp/passes --dump-passes-limit 25 program.rkt}}
  @item{@shell-code{webracket --node --timings program.rkt}}
  @item{@shell-code{webracket --node --pretty-wat program.rkt}}
  @item{@shell-code{webracket --node --vfs-tar-file /assets=./assets.tgz program.rkt}}
  @item{@shell-code{webracket --browser --vfs-tar-url /assets=https://example.com/assets.tgz program.rkt}}
  @item{@shell-code{webracket --browser --expander-read-provider program.rkt}}
]


@section{Operational Constraints}

@itemlist[
  @item{@(flag "--run") cannot be used together with @(flag "--browser").}
  @item{Compile mode requires exactly one source filename.}
  @item{Listing mode (@(flag "--list-primitives")) requires no source filename.}
  @item{When using @(flag "--run") in Node mode, a working @tt{node} executable with WebAssembly @tt{exnref} support is required.}
  @item{A working @tt{wasm-tools} installation is required for WAT-to-WASM assembly.}
  @item{Output paths must be distinct: the program WAT, program WASM, label-map, and host output files cannot collide.}
  @item{Output locations must be writable.}
  @item{@(flag "--dump-passes-limit <n>") requires an exact nonnegative integer.}
]

See @secref["Installation"] for Node version guidance. Current Node 24 LTS
and Node 26 enable WebAssembly @tt{exnref} by default; older supported Node
lines may require @(flag "--experimental-wasm-exnref").
