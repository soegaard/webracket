# Separate compilation: development and deployment recommendations

The user-facing version is the manual's
[Development and Deployment chapter](../pkgs/webracket-doc/scribblings/development-and-deployment.scrbl).
This note retains repository verification commands and measurement details.

Use separate compilation with persistent caches for iterative development. For
deployment, start with the default of four concurrent browser loads, enable
Brotli compression, and cache content-addressed Wasm files for repeat visits.
Compiler workers and browser concurrency are independent settings: `--jobs`
affects building the application; `--browser-load-concurrency` affects loading
the finished application.

These recommendations reflect the loader committed as `aaa05ca84343` and the
Web Easy measurements from 1 December 2026. They concern applications built
with WebRacket, including Web Easy, independently of the WebRacket website
redesign.

For development, keep the same output and artifact-cache directories between
edits. From the repository root, an example build is:

```sh
python3 tools/verify-separate.py build app/main.rkt \
  --project-root app --prefix app --browser \
  --cache local/app-build --jobs 8 \
  --browser-load-concurrency 4 \
  --racket /path/to/installed/racket
```

Replace the example source, project root, and Racket path with your installation.
The runner invokes the normal separate-compilation CLI, retains output under
`local/app-build/output`, stores shared artifacts under
`local/app-build/artifacts`, and reuses a host-bytecode cache under
`local/verify-separate/host-cache/`. It sets `WEBRACKET_COMPILE_SERVER=0` and
the host cache environment. The direct CLI equivalents are a persistent
`--dest` directory and `--artifact-cache` store; legacy provider/runtime cache
flags do not apply to separate compilation.

Eight jobs is a starting point for larger module graphs on a machine with ample
cores and memory. Compare fewer jobs for smaller applications or memory pressure;
worker startup can outweigh the parallel work. Keep the default process backend
unless evaluating the experimental thread backend. Changing `--jobs` changes
scheduling without invalidating artifacts. Changing browser concurrency only
regenerates the loader/link output and preserves the Wasm binaries.

Inspect the build receipt after edits. An unchanged build should do no expansion,
compilation, assembly, or linking, although validation still takes time. An
implementation-only change that preserves dependency interfaces should rebuild
the affected module and relink; macro, import, and interface changes can require
more work. Use separate output directories for concurrent builds. Use `--fresh`
only for deliberate cold-cache checks, omitting `--cache` in that invocation.

Preserve published dependency packages when their sources are unavailable:
their artifact indexes and referenced interface, expansion, bytecode, and Wasm
files are required inputs. Do not treat those packages as disposable scratch
caches. See the [CLI and cache documentation](../pkgs/webracket-doc/scribblings/command-line-tool.scrbl)
and [compiler worker notes](parallel-wasm-compilation.md) for details.

For deployment, publish the public HTML identified by `host` in `build.json`,
its referenced Wasm files, and the application's CSS, fonts, images, and other
assets, preserving relative paths. `linkedHost` points to a private generation.
The browser does not need the producer checkout, `.build-cache`, host bytecode,
or expansion artifacts. Repository builds belong in `local/`; `publish.sh`
performs the copy to `public/`.

Serve Wasm over HTTP/HTTPS as `Content-Type: application/wasm`, its
[registered media type](https://www.iana.org/assignments/media-types/application/wasm).
Precompress static Wasm and HTML with Brotli, retaining an appropriate fallback.
For a negotiated Brotli response, send `Content-Encoding: br` only when the
body is actually Brotli encoded, and use `Vary: Accept-Encoding` so caches
distinguish the representations. Creating `.br` files alone does not configure
the server to serve them correctly. See
[Content-Encoding](https://developer.mozilla.org/en-US/docs/Web/HTTP/Reference/Headers/Content-Encoding)
and [Vary](https://developer.mozilla.org/en-US/docs/Web/HTTP/Reference/Headers/Vary).

For public, hash-named Wasm files whose bytes never change at the same URL, use
`Cache-Control: public, max-age=31536000, immutable`. For stable HTML URLs, use
`Cache-Control: no-cache` with an `ETag` or `Last-Modified` validator. Here,
`no-cache` permits storage but requires validation before reuse. Fingerprint
other assets or give them a policy that permits updates; reserve `immutable`
for immutable URLs. These policies follow the
[HTTP caching guidance](https://developer.mozilla.org/en-US/docs/Web/HTTP/Reference/Headers/Cache-Control).
Publish new binaries before switching the HTML, and retain older hash-named
assets for existing loaders and rollback.

Keep browser concurrency at **4** unless measurements on the target application
justify another value. The loader overlaps downloading and native Wasm
compilation while preserving instantiation and initialization order. A limit
of 1 is useful as a serial diagnostic control; 8 gave modest additional gains
on the larger fixture and was slower on the tiny local cold-load case.

The following are median cold startup times in seconds for the Web Easy
workspace fixture, using identical Wasm binaries across loader configurations:

| Delivery condition | Previous serial loader | New loader: 1 | New loader: 4 | New loader: 8 |
| --- | ---: | ---: | ---: | ---: |
| Local, uncompressed | 0.547 | 0.522 | 0.492 | 0.479 |
| Broadband, uncompressed | 9.353 | 9.100 | 7.260 | 7.057 |
| Broadband, Brotli | 3.214 | 3.354 | 1.630 | 1.540 |
| Constrained network, Brotli | 11.511 | 11.545 | 6.076 | 5.924 |

The workspace contained 37 Wasm files: 15,669,110 bytes uncompressed and
2,508,225 bytes with the measured Brotli encoding. At four concurrent loads,
broadband cold startup fell from 7.260 seconds without compression to 1.630
seconds with it. Warm Brotli startup was 0.191 seconds on broadband and 0.309
seconds on the constrained network, with zero Wasm response-body bytes
transferred. Concurrency did not change the Wasm payload.

These were five measured cold and five measured warm samples per configuration,
with two excluded warmups, in Chromium 149 on an M4 Pro with 48 GiB RAM.
Broadband simulated 20/5 Mbit/s and 40 ms latency; the constrained profile used
4/1 Mbit/s and 150 ms. Startup meant navigation to the expected DOM plus two
animation frames, not LCP or input latency. OS/server caches were uncontrolled.
All 492 functional navigations across the benchmark batches passed; focused
loader regressions also passed in Chromium, Firefox, and native Safari.
These timings are desktop measurements, not mobile-device qualification.
The retained local receipt is
`local/concurrent-browser-loader-20261201/summary.json`.

Before publishing, check actual interactions in the supported browsers, fresh
loads and repeat visits, response headers, and transferred bytes. Run timing
batches sequentially with compiler work stopped. The
[Web Easy benchmark instructions](../lib/web-easy/smoke/SMOKE.md) explain
`web-easy-startup --link-from` for comparing loader settings with the same Wasm.
Also compare ordinary compilation when download size and first-visit startup
are priorities: separate compilation improves the build workflow, but is not
automatically the fastest deployment format for every application.
