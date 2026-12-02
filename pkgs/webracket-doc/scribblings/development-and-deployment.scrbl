#lang scribble/manual

@(require (only-in scribble-tools shellblock)
          (for-label racket/base racket/contract/base
                     web-server/dispatch web-server/http
                     (only-in web-server/web-server serve)
                     (prefix-in lift: web-server/dispatchers/dispatch-lift)
                     webracket-lib/deployment/serve))

@title[#:tag "development-and-deployment"]{Development and Deployment}

Use separate compilation with persistent build caches to reuse unchanged
modules while developing an application. When deploying a browser application,
enable compression and HTTP caching, and start with the default of four
concurrent Wasm loads. Compiler workers and browser load concurrency control
different stages: the former affect build time, while the latter affects page
startup.

Separate compilation is an experimental option for module programs. Ordinary
compilation also supports modules and remains useful for small applications,
bootstrap programs, and features not yet supported by the separate linker.
See @secref["separate-compilation"] for its capabilities and limitations.

@local-table-of-contents[]

@section[#:tag "development-build-workflow"]{Reusing Work During Development}

Choose a stable output directory and artifact-cache directory for each
application. The following command uses the two-file application from
@secref["separate-module-builds"]. Run it from the directory containing
@filepath{app/}, with the installed @tt{webracket} command on your @tt{PATH}:

@shellblock{
webracket --separate-modules --browser --jobs 4 --timings \
  --browser-load-concurrency 4 \
  --artifact-cache local/library-cache --dest local/app app/main.rkt
}

Repeat the same command after edits. Keep the output directory so the compiler
can reuse the application's build state, and keep the artifact cache so it
can reuse compiled libraries. Deleting either before every build repeats work.
Host Racket's compiled language and library code is another source of reuse;
its bytecode cache is separate from the Wasm artifact cache.

The default compiler worker count is @tt{1}. Try @tt{--jobs 4} for a larger
application and compare @tt{--jobs 8} if the machine has enough cores and
memory. More workers can increase memory use and need not improve a small
build. The default worker backend uses processes when the count exceeds one;
keep that backend unless evaluating the experimental thread backend.
Changing @tt{--jobs} changes scheduling without invalidating artifacts.
See @secref["separate-module-workers"] for the worker options.

Use @tt{--timings} and the generated @filepath{build.json} to check which work
was performed:

@itemlist[
  @item{An unchanged build performs no expansion, compilation, assembly, or
        linking. It still validates its inputs and saved artifacts.}
  @item{An implementation change that preserves a module's interface rebuilds
        that module and relinks the application.}
  @item{Changes to macros, imports, interfaces, or compiler options can require
        more work because dependent modules may need to be rebuilt.}
]

Use separate output directories for builds that run at the same time. A shared
artifact cache can serve multiple applications; its entries distinguish the
compiler, host Racket, target, and compiler options.

Private build caches can be removed between builds to reclaim space. Preserve
published dependency packages when their sources are unavailable: their
indexes and referenced interface, expansion, bytecode, and Wasm files are
inputs to future builds. Removing an entire shared artifact store also removes
the published library packages it contains. See
@secref["separate-module-caches"] for cache locations and cleanup details.

To run the example locally, open a second terminal in the project directory
and serve its generated output over HTTP:

@shellblock{
cd local/app
raco static-web
}

With the default port, open @url{http://localhost:8000/main.html}. Test the
application's behavior after rebuilding, as well as checking the build report.

@section[#:tag "deploying-browser-applications"]{Deploying a Browser Application}

Publish the generated HTML loader, the Wasm files it references, and the
application's other assets, such as stylesheets, fonts, and images. Preserve
their relative paths. For separate compilation, the @tt{host} field in
@filepath{build.json} identifies the public loader; @tt{linkedHost} identifies
an internal build generation. The browser does not need the producer sources,
private build caches, or compiled expansion artifacts.

Serve the application over HTTP or HTTPS. Wasm responses should have
@tt{Content-Type: application/wasm}, the
@hyperlink["https://www.iana.org/assignments/media-types/application/wasm"]{registered
media type}. Opening a generated page directly as a @tt{file://} URL is not the
supported browser workflow.

@subsection{Compression and HTTP Caching}

Enable Brotli compression for Wasm and HTML, with a fallback for clients that
do not accept it. Precompressing static files avoids doing that work on each
request. Configure the server to select the representation accepted by the
client; creating @filepath{.br} files alone does not enable compressed delivery.

A Brotli-encoded Wasm response should include these headers:

@verbatim{
Content-Type: application/wasm
Content-Encoding: br
Vary: Accept-Encoding
}

Send @tt{Content-Encoding: br} only for a body actually encoded with Brotli.
When the server negotiates the encoding, @tt{Vary: Accept-Encoding} keeps the
representations distinct in HTTP caches. See
@hyperlink["https://developer.mozilla.org/en-US/docs/Web/HTTP/Reference/Headers/Content-Encoding"]{Content-Encoding}
and @hyperlink["https://developer.mozilla.org/en-US/docs/Web/HTTP/Reference/Headers/Vary"]{Vary}
for the HTTP behavior.

Separate compilation gives Wasm files names derived from their contents. For
public files whose bytes never change at the same URL, use:

@verbatim{
Cache-Control: public, max-age=31536000, immutable
}

For HTML served at a stable URL, use @tt{Cache-Control: no-cache} with an
@tt{ETag} or @tt{Last-Modified} validator. This permits storage while requiring
validation before reuse; it does not mean that the response cannot be cached.
Use a similar policy for other files that can change at the same URL, or give
them names derived from their contents. In particular, do not apply
@tt{immutable} to an ordinary build's stable @filepath{main.wasm} URL if a later
build will replace its contents. See the
@hyperlink["https://developer.mozilla.org/en-US/docs/Web/HTTP/Reference/Headers/Cache-Control"]{HTTP
caching guidance} for these directives.

Upload new Wasm files before switching the HTML that references them. Retain
older files long enough for existing loaders and rollback; avoid deleting them
as part of the same deployment that replaces the HTML.

@subsection[#:tag "brotli-deployment"]{Preparing and Serving Compressed Files}

WebRacket includes a preparation command and a server built on Racket's
@hyperlink["https://docs.racket-lang.org/web-server/index.html"]{web-server}.
They work with ordinary and separate browser builds, including Web Easy
applications. See @secref["deployment-tool-requirements"] for dependencies.

After building the application, prepare its public loader and referenced Wasm
files in a separate deployment directory:

@shellblock{
racket -l webracket/precompress -- \
  --dest local/app-deployment local/app/main.html
racket -l webracket/serve -- --port 8000 local/app-deployment
}

Open @url{http://localhost:8000/main.html}. The preparation command accepts
@tt{--quality} from @tt{0} to @tt{11}, with @tt{11} as the default. Lower
qualities usually prepare faster but produce larger files. Add other assets
explicitly with repeated @tt{--asset} arguments, relative to the loader's
directory:

@shellblock{
racket -l webracket/precompress -- \
  --quality 11 --asset assets/site.css --asset assets/logo.svg \
  --dest local/app-deployment local/app/main.html
}

The command finds literal local Wasm URLs in the generated loader. It does not
scan application code, stylesheets, or JavaScript for other assets. Only the
loader, its referenced Wasm files, and explicitly selected assets are included;
private build files are excluded. Inputs must use relative paths within the
loader's directory, without symbolic links.

The prepared directory contains @filepath{deployment.json} and an
@filepath{objects/} directory with original files and Brotli representations.
Deploy that entire directory with this server. The manifest maps the original
URLs to those objects; a generic static-file server cannot serve this layout
without equivalent routing. Preparation and serving need no application
sources, interface files, or compiler caches. Serving does not load a Brotli
encoder or compress responses.

Repeated preparation verifies and reuses unchanged objects. A change to one
input recompresses that input; a change to the quality or encoder version
invalidates compression reuse. Preparation verifies decompression against the
original bytes before publishing the new manifest. An unchanged run preserves
file contents and timestamps. An unsuccessful run leaves the previous manifest
in place; unused staged objects may remain. Run one preparation process per
deployment directory at a time.

The server negotiates Brotli using @tt{Accept-Encoding}, including quality
values and exclusions, and serves the original representation when appropriate.
It returns @tt{406} when neither representation is acceptable. Responses use
the original media type, accurate byte lengths, @tt{Vary: Accept-Encoding}, and
distinct ETags for each encoding. Conditional requests and @tt{HEAD} are
supported. Range requests receive the complete representation with status
@tt{200}; partial responses are not implemented.

Only Wasm URLs with a verified content digest in their filename receive
@tt{immutable} caching. Stable HTML and other URLs revalidate. Preparation
retains previously published immutable Wasm URLs so older loaders can still
fetch them. It does not prune deployment history automatically. Keep older
files for the lifetime of those loaders and any rollback you need before
retiring an old deployment directory.

The server validates and loads a snapshot into memory at startup, including
both representations. Allow memory for the total prepared payload. Restart
the server after preparing a new deployment; an existing server continues to
serve its original snapshot. Invalid or missing objects prevent startup.
The default listen address is @tt{127.0.0.1}; use @tt{--listen} to select another
address. For delivery comparisons, @tt{--identity-only} disables Brotli, and
@tt{--log-requests} reports the encoding and body-byte count for each response.

Use HTTPS in production. Browsers can omit Brotli support from their HTTP
requests; for example, the tested Safari used the original representation on
local HTTP and Brotli on HTTPS. Supply a certificate and private key together
to enable HTTPS directly:

@shellblock{
racket -l webracket/serve -- --port 8443 \
  --certificate certificate.pem --key private-key.pem local/app-deployment
}

Use a certificate trusted by the clients, or terminate HTTPS at a reverse proxy
that preserves the negotiated response headers. A test with a self-signed
certificate does not establish production certificate trust.

@subsubsection[#:tag "brotli-existing-server"]{Using an Existing Racket Server}

Run the preparation command from @secref["brotli-deployment"] as part of your
deployment step. Keep your existing HTTP listener and add the prepared
deployment to its routing with this module:

@defmodule[webracket-lib/deployment/serve]

For a server that serves only the prepared application, pass
@racket[(make-deployment-dispatcher "local/app-deployment")] as the
@racket[#:dispatch] argument to @racket[serve].

For a project with API or servlet routes, use
@racket[make-deployment-handler] in its request routing. Construct the handler
once at server startup. This complete example keeps an @tt{/api/health} route
and sends other requests to the prepared application:

@racketmod[racket/base
(require web-server/dispatch
         web-server/http
         web-server/web-server
         (prefix-in lift: web-server/dispatchers/dispatch-lift)
         (only-in webracket-lib/deployment/serve make-deployment-handler))

(define deployment
  (make-deployment-handler "local/app-deployment"))

(define (health req)
  (response/xexpr '(p "ok")))

(define-values (app app-url)
  (dispatch-rules
   [("api" "health") health]
   [else deployment]))

(define stop
  (serve #:listen-ip "127.0.0.1"
         #:port 8000
         #:dispatch (lift:make app)))

(dynamic-wind void (lambda () (sync never-evt)) stop)
]

Save the example as @filepath{server.rkt} and run @tt{racket server.rkt} from
the project directory containing @filepath{local/app-deployment}. Visit
@url{http://localhost:8000/main.html} for the application and
@url{http://localhost:8000/api/health} for the API response. In an existing
project, keep its routes before the deployment fallback. When its servlet
already accepts a request and returns a response, call @racket[deployment]
directly for asset requests; @racket[lift:make] is needed only to adapt that
kind of handler to the lower-level dispatcher interface used by @racket[serve].

The deployment handler returns a @tt{404} response for an unknown URL; it does
not fall through to another dispatcher. Route requests for other static-file
directories before this fallback too. The example serves the application at
the URL root. Mounting it under a prefix such as @tt{/app/} requires your router
to remove that prefix from asset requests before passing them to the handler.

Keep the project's HTTPS configuration or HTTPS reverse proxy. Preserve
@tt{Content-Encoding}, @tt{Vary}, @tt{Content-Type}, @tt{Content-Length},
@tt{ETag}, and @tt{Cache-Control} on these responses. Recreate the handler when
publishing a new snapshot, for example by restarting the server after
preparation finishes.

To check negotiation independently of a browser, compare these requests:

@shellblock{
curl -I -H 'Accept-Encoding: br' http://localhost:8000/main.html
curl -I -H 'Accept-Encoding: identity' http://localhost:8000/main.html
}

The first response should include @tt{Content-Encoding: br}; the second should
omit @tt{Content-Encoding}. Both should include @tt{Vary: Accept-Encoding},
with different ETags and lengths for the two representations. Then inspect a
fresh HTTPS browser load: Wasm responses should retain
@tt{Content-Type: application/wasm} and use Brotli when the browser requests it.
Check transferred bytes and application interactions, then repeat the visit
with the browser cache enabled. An explicit @tt{curl} header on HTTP verifies
server negotiation, not a browser's willingness to request Brotli over HTTP.

For dynamically generated responses, the optional
@hyperlink["https://docs.racket-lang.org/web-server-compress/index.html"]{@tt{web-server-compress}}
package provides @tt{wrap-brotli-compress}, which wraps a request-to-response
handler and compresses its responses while serving them. Apply it to dynamic
routes separately. Prepared WebRacket assets already have compressed
representations and should bypass that middleware.

@defproc[(make-deployment-handler [directory path-string?]
                                [#:brotli? brotli? boolean? #t]
                                [#:log log procedure? void])
         (-> request? response?)]{
Creates a request handler from a prepared deployment. Validates and loads both
representations before returning. The handler handles @tt{GET} and @tt{HEAD},
maps @tt{/} to the prepared loader, and returns @tt{404} for unlisted URLs or
@tt{405} for other methods. Brotli negotiation is enabled by default; passing
@racket[#f] for @racket[brotli?] makes only the original representation
available. The optional @racket[log] function receives a hash describing each
response. The handler retains its snapshot until replaced and needs no
application sources, compiler caches, or Brotli encoder.}

@defproc[(make-deployment-dispatcher [directory path-string?]
                                   [#:brotli? brotli? boolean? #t]
                                   [#:log log procedure? void]) procedure?]{
Creates a Racket web-server dispatcher with the same snapshot, negotiation,
and routing behavior as @racket[make-deployment-handler]. Supply the returned
dispatcher to @racket[serve] as its @racket[#:dispatch] argument.}

@subsection{Browser Load Concurrency}

Separately compiled browser applications prepare up to four Wasm files at
once by default. The loader overlaps downloading and native Wasm compilation
while preserving instantiation and module initialization order. This does not
make the application's own code run in parallel.

Keep the default unless measurements on the target application justify a
different value. To compare eight concurrent loads, rebuild with the same
directories and a different loader setting:

@shellblock{
webracket --separate-modules --browser --jobs 4 --timings \
  --browser-load-concurrency 8 \
  --artifact-cache local/library-cache --dest local/app app/main.rkt
}

Changing only @tt{--browser-load-concurrency} regenerates the loader and reuses
the compiled Wasm files. Use @tt{1} as a sequential comparison. This setting
is independent of @tt{--jobs}; increasing the number of compiler workers does
not change the browser's load limit. The browser setting applies only to
separate compilation.

@section[#:tag "measuring-browser-startup"]{Measuring Browser Startup}

Measure the application you intend to deploy, with the compression and cache
headers used by its server. Check both a first visit in a fresh browser profile
and repeat visits with caching enabled. Inspect response headers and transferred
bytes, and verify that the interface and important interactions work in each
supported browser.

Use the same Wasm files when comparing load limits, and run timing batches
sequentially while other builds are stopped. Define the endpoint of each
measurement. The first visible interface, the first usable interaction, and a
browser paint metric describe different stages of startup. Browser cache reuse
also does not eliminate application initialization on a new page load.

The following measurements illustrate the choices for a Web Easy workspace
application. They are medians in seconds for five fresh browser loads per
configuration, using identical Wasm files with different load limits:

@tabular[#:style 'boxed #:sep @hspace[2]
  (list
    (list @bold{Delivery} @bold{1 load} @bold{4 loads} @bold{8 loads})
    (list "Local, uncompressed" "0.522" "0.492" "0.479")
    (list "Broadband, uncompressed" "9.100" "7.260" "7.057")
    (list "Broadband, Brotli" "3.354" "1.630" "1.540")
    (list "Constrained network, Brotli" "11.545" "6.076" "5.924"))]

The application had 37 Wasm files totaling 15,669,110 bytes uncompressed and
2,508,225 bytes with Brotli quality 11. At four concurrent loads, enabling
compression reduced broadband cold startup from 7.260 to 1.630 seconds;
increasing the load limit from four to eight then reduced it to 1.540 seconds.
Compression had the larger effect. Using eight loads was not uniformly faster:
the smaller local example took 0.539 seconds with eight loads, compared with
0.496 seconds with four.

With four loads, median warm startup was 0.191 seconds on broadband and 0.309
seconds on the constrained network. All 37 Wasm files were served from the
browser cache, with zero Wasm response-body bytes transferred. These samples
used five measured repeat visits after two excluded warmup visits.

The measurements were recorded on 1 December 2026 for WebRacket revision
@tt{aaa05ca84343}, using Chromium 149.0.7827.55 on an Apple M4 Pro with 48 GiB
of RAM running macOS (Darwin 25.5.0). The broadband profile simulated 20/5 Mbit/s
download/upload and 40 ms latency; the constrained profile used 4/1 Mbit/s
and 150 ms. Startup ended when the expected DOM was present and two animation
frames had passed. It did not measure Largest Contentful Paint or input latency.
Operating-system and server caches were uncontrolled. These desktop results
illustrate the effects of delivery settings; they do not predict performance
on every device or connection.

Also compare ordinary compilation when download size and first-visit startup
are priorities. Separate compilation saves build work, but its additional
modules and interfaces do not guarantee the smallest or fastest deployment
for every application.

@subsection[#:tag "profiling-browser-startup"]{Profiling Initialization}

To inspect startup in a browser build, load its page with the query parameter
@tt{webracket-profile-startup=1}, for example
@tt{https://example.com/main.html?webracket-profile-startup=1}. Profiling is
disabled by default. The query enables it on the existing deployment without
changing Wasm files or invalidating build caches. A loader generated before
this feature was available must first be regenerated.

Alternatively, set @tt{globalThis.__WEBRACKET_PROFILE_STARTUP__ = true} in a
script that runs before the generated loader. After startup, inspect the
snapshot in the browser's JavaScript console:

@verbatim{
const profile = globalThis.__webracketStartupProfile.snapshot();
console.table(profile.spans.map(
  ({kind, name, durationMs, selfMs, status}) =>
    ({kind, name, durationMs, selfMs, status})));
}

Each span records its start and end on the browser's performance clock, its
parent span, and its status. The @tt{durationMs} field includes nested spans;
@tt{selfMs} excludes them. Do not add a parent's inclusive time to its children's
times. These are elapsed times, which can include garbage collection and native
Wasm compilation during execution; they are not CPU samples.

The loader records callback and console-bridge setup, runtime initialization,
each separately compiled module's initializer, and the application entry call.
The @tt{program-instantiated} mark identifies completion of the final program
instantiation. Core and FFI initialization can precede this mark. Module names
identify logical modules rather than generated function names.

Snapshots are independent copies. A successful profile stops collecting when
the entry call and result output finish; later interactions do not extend it.
A failing initializer retains an error span and propagates the original error.
If startup ends before the loader reaches its completion handler,
@tt{finished} can remain @tt{null}; inspect the recorded spans and browser error.

The browser's performance tools also receive
@hyperlink["https://developer.mozilla.org/en-US/docs/Web/API/Performance/measure"]{User Timing measurements}
with names beginning @tt{webracket:}. Use a separate browser performance recording
to investigate layout, paint, garbage collection, or delayed compilation. A
pair of animation frames provides a paint opportunity; it does not establish
an exact paint time or input latency.

The Web Easy benchmark fixtures add nested spans for view construction, DOM
tree construction, and mounting. The loader cannot infer those boundaries in
arbitrary applications. The fixtures also report their readiness observer's
cost, including any layout it forces. Compare enabled and disabled profiling
on the same artifacts, and keep detailed browser traces separate from the
timing samples used to assess startup speed.
