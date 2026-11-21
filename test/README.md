Testing
-------

This folder contains the test suite.

The most important test file is `test-basics.rkt`.
These basic tests need to work without the standard library,
so compile this file with `--no-stdlib`.

If the current directory is `test/` then this command will
make the `webracket` command, run the tests, and format them.

raco make ../webracket.rkt && racket -l errortrace -t ../webracket.rkt -- --no-stdlib -r test-basics.rkt | racket ../tools/pretty.rkt

The tool `pretty.rkt` simply pretty prints an s-expression read from standard input.

Library modules and bootstrap inclusion
---------------------------------------

Library fixtures use `#lang webracket/base` and normal module imports. Their
browser runs print explicit result trees; the headless runner requires every
expected result to be `#t`. Module imports select their FFI bundles.

- `test-library-modules-run.rkt` checks Array value conversion, string predicates,
  sort provider calls, pretty printing, and `define/key` in both runtime modes.
- `test-sxml-lib-run.rkt` checks the SXML module from repository and outside paths.
- `test-include-lib-run.rkt` retains small module-free `require-lib define` and
  include-chain regressions, with all optional providers disabled.

The bootstrap fixtures and `test-basics.rkt` remain independent of modules.

DOM wrapper tests
-----------------

The DOM split now has a small raw smoke test and a few family-focused wrapper tests:

- `test-dom.rkt` for the raw `ffi/dom.ffi` aggregate
- `test-dom-window-document.rkt` for `window`, `document`, and `element`
- `test-dom-window-document.rkt` also covers `performance`
- `test-dom-canvas-media-image.rkt` for `canvas`, `domrect`, and `media`
- `test-dom-image.rkt` for `image`
- `test-dom-event.rkt` for `event`

Array wrapper tests
-------------------

- `test-array.rkt` for the `js/array` module

Query wrapper tests
-------------------

- `test-rquery.rkt` for the browser-side `rquery` wrapper

The query wrapper exposes:

- `$` for string selectors
- `$chain` for method chaining over selections
- `.text`, `.first`, `.last`, `.empty?`, `.vector`, and `.list`
- selection helpers such as `$first`, `$last`, `$empty?`, `$vector`, and `$list`

To run one of the DOM wrapper tests from `test/`, use the same harness as the
other browser-facing tests. For example:

`racket -l errortrace -t ../webracket.rkt -- --ffi ../ffi/standard.ffi --ffi ../ffi/dom.ffi -r test-dom-window-document.rkt`

`racket -l errortrace -t ../webracket.rkt -- --ffi ../ffi/standard.ffi --ffi ../ffi/dom.ffi -r test-dom-image.rkt`

`racket -l errortrace -t ../webracket.rkt -- --browser test-rquery.rkt`

To run the whole DOM browser suite from `test/`, use:

`./run-dom-headless.sh`

Iterator wrapper tests
----------------------

- `test-iterator.rkt` for the `Iterator` wrapper

To run the iterator wrapper smoke test from `test/`, use:

`racket -l errortrace -t ../webracket.rkt -- -r test-iterator.rkt`
