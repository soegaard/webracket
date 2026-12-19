# Staged Racket Sources

This directory contains staged copies of upstream Racket source files that
WebRacket is adapting incrementally. These files are not handwritten WebRacket
stdlib files.

## Upstream Source

The current staged `io` files, the copied `regexp/` tree, and the first
`expander/read` slice were copied from:

```text
repository: ../racket
remote:     git@github.com:soegaard/racket.git
commit:    39bb8e670cfc32eee930b9eaab7d7bf27aedfd80
branch:    codex/fix-url-port-ephemeral-reuse
```

The upstream checkout was clean when these files were recorded.

## Files Currently Staged

### Minimal `io/format` Slice

```text
racket-src/io/common/check.rkt
racket-src/io/error/value-string.rkt
racket-src/io/format/main.rkt
racket-src/io/format/printf.rkt
racket-src/io/port/output-port.rkt
racket-src/io/port/parameter.rkt
racket-src/io/port/string-output.rkt
racket-src/io/port/string-port.rkt
racket-src/io/print/main.rkt
racket-src/io/print/main-web.rkt
racket-src/io/print/mode.rkt
racket-src/io/print/parameter.rkt
racket-src/io/print/regexp.rkt
racket-src/io/string/convert.rkt
```

These files are intentionally copied as a minimal `io/format` staging slice:
the format sources, the print regexp hook, and the direct dependencies needed
for the first provider probe. Do not copy all of `../racket/racket/src/io/` at
once; add files only when a focused probe or provider composition needs them.

The print seed files are also the planned owner for high-level `write`,
`display`, `print`, and newline variants. The helper slice additionally stages
`bytes.rkt`, `char.rkt`, `config.rkt`, `custom-write.rkt`, `graph.rkt`,
`hash.rkt`, `list.rkt`, `mlist.rkt`, `more-pending.rkt`, `named.rkt`,
`recur-handler.rkt`, `string.rkt`, `symbol.rkt`, `vector.rkt`, and
`write-with-max.rkt`. The minimal port seed stages `max-output-port.rkt` and
`nowhere.rkt`. `print/main-web.rkt` is WebRacket-local adapter glue for
cell-only provider tests, not upstream source. The current provider plan and
blocker list live in `webify/IO-PRINT.md` and `webify/io-print-provider.rkt`.

### Whole `regexp/` Slice

```text
racket-src/common/check.rkt
racket-src/regexp/
```

The regexp implementation is staged as the complete upstream source tree. That
is intentional: Racket CS already demodularizes `src/regexp/main.rkt` into one
closed linklet, and WebRacket should reuse that shape instead of maintaining a
handwritten regexp stdlib. The cache-aware provider helper in
`pkgs/webracket-lib/compiler/webify/regexp-provider.rkt` runs the installed
Racket's `compiler/demodularizer/main` against `racket-src/regexp/main.rkt` and
writes one reusable `regexp.rktl` artifact. The small `regexp-demod.rkt`
adapter recovers public export names from compiled-module metadata and maps
the remaining host `format` import to WebRacket's bootstrap primitive.
The installed `compiler-lib` package supplies the tooling; no sibling Racket
checkout or copy of its expander bootstrap tools is needed for this provider.
The shared `racket-src/common/check.rkt` helper is included because
`regexp/main.rkt` requires it through the same relative path that the upstream
`src/regexp/` tree uses.

Local adaptation: `regexp/common/error.rkt` and `regexp/match/regexp.rkt`
use a private raised value and a matching exception handler for parser and
validator failures. WebRacket does not yet support the upstream continuation
prompt used for this escape. The adapter catches only that private value and
runs the public regexp error callback outside the catch, preserving callback
results, multiple values, nested construction, and callback exceptions. Without
a callback, the existing constructor code raises the usual contract exception
with the constructor name, diagnostic, and pattern. The module regression
`test/repro-module-regexp-errors.rkt` covers these paths and repeated empty
separators in `string-trim`.

### `expander/read` Slice

Local changes in `number.rkt`, `delimiter.rkt`, `config.rkt`, `main.rkt`,
`sequence.rkt` and `symbol-or-number.rkt` optimize token parsing,
configuration construction and local reader procedures.
See [Updating WebRacket’s Racket reader](READER.md) for the local changes,
their motivation and how to carry them forward.

```text
racket-src/expander/common/
racket-src/expander/host/string-to-number.rkt
racket-src/expander/read/
racket-src/expander/read-provider-root.rkt
racket-src/expander/read-syntax-provider-root.rkt
```

The reader supplies the datum and syntax providers. The copied `read/`
tree needs a small set of `expander/common/` helpers and the host
`string-to-number` helper for number parsing. The local adapter
`read-provider-root.rkt` re-exports entry points under `webify-expander-*` names so
the demodularized linklet has Webify-owned exports and does not collide with
existing public names such as `read` and `string->number`.

## Sync Guard

`webify/test-io-format-plan.rkt` currently checks that the staged `io` files
are byte-for-byte identical to the upstream files at `../racket/racket/src/io/`.
The regexp and expander/read provider tests check the copied trees exist and
that the demod commands use staged source. When WebRacket starts adapting a
staged file, update the corresponding test and document the local divergence
here.
