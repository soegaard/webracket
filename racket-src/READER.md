# Updating WebRacket's Racket reader

The upstream baseline is the `racket/src/expander` directory at Racket commit
`39bb8e670cfc32eee930b9eaab7d7bf27aedfd80`. See [the staging manifest](README.md).
Before these optimizations, all 39 files in `read/`, the seven staged
`common/` helpers and `host/string-to-number.rkt` matched that revision
byte for byte. The pre-optimization WebRacket commit is `47b56f3f6`.

WebRacket optimizes number conversion, token scanning and the cost of
preparing each read. The local parsing and table helpers live in
[webracket-fast.rkt](expander/read/webracket-fast.rkt). The sections below
describe the changes to staged files and the assumptions to check on refresh.

## What to preserve

The two WebRacket-owned entry points are
[read-provider-root.rkt](expander/read-provider-root.rkt) and
[read-syntax-provider-root.rkt](expander/read-syntax-provider-root.rkt).
They expose the staged reader through prefixed bindings for demodularization.
Keep both roots and the separate syntax dependencies when refreshing the
reader. Do not copy upstream files over these adapters. The compiler's
`webify/read-provider.rkt` and `webify/read-syntax-provider.rkt` fingerprint
the reader tree, so changing a reader helper invalidates both provider caches.

### 1. Structure predicates in generated reader code

The compiler emits many type tests when the reader accesses configuration
records. The ordinary and sealed core structure predicates return one boolean
on every normal return. The sealed implementation delegates to the ordinary
one. Mark both `unsafe-struct?` and `unsafe-sealed-struct?` as `single-result`
in [primitive-behavior-facts.rkt](../pkgs/webracket-lib/compiler/private/primitive-behavior-facts.rkt)
and record the metadata refinement in
[primitive-single-result.rkt](../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt).
The starred field reader and writer already have this proof.

This removes a redundant result-count check after the predicate. The subtype
test, argument evaluation, error behavior and binding checks stay intact.
No change to an upstream reader file is needed for this step. Keep the
[metadata regression](../test/primitive-single-result-migration-test.rkt)
when updating the compiler. Revisit the proof if either runtime primitive
gains a path that can return multiple values.

### 2. Short decimal conversions

Keep [webracket-fast.rkt](expander/read/webracket-fast.rkt), a WebRacket
module. In [number.rkt](expander/read/number.rkt) import `short-decimal`
and try it at the start of `unchecked-string->number`, after argument
validation. Restrict it to radix 10, `decimal-as-inexact` and `double`.
If the guard fails or the helper returns `#f`, run the original parser on
the complete string. Both the reader and `string->number` use this entry.

The full parser handles prefixes, exponent notation, fractions, complex
numbers, exactness and errors. Its state and exponentiation are avoidable
for common short decimal strings such as `513.871`. Following Gambit's
short decimal approach, accumulate a nonnegative significand and a power
of ten in fixnums. Accept at least one ASCII digit on each side of a
single point and at most eight characters after an optional sign.
Seven digits on success, or eight before rejecting an integer, fit a
WebRacket fixnum. Both operands convert to binary64 exactly. One division
does the rounding. Negative zero must be returned explicitly.

Keep tests for rounding, signed zero, the length boundary and fallback
syntax in [reader-fast-paths.rkt](../test/reader-fast-paths.rkt) and the
compiled [split reader test](../test/reader-script-split-regression.rkt).

### 3. Reject impossible decimal candidates early

Import `ascii-letter-start?` from the same helper into
[unchecked-string->number](expander/read/number.rkt). For radix 10 and
conversion mode `'read`, immediately return `#f` for an initial ASCII letter.
The general parser's initial dispatch accepts a decimal digit, sign, dot or
`#` prefix. A leading letter otherwise reaches `bad-digit`, which returns
`#f` in this mode. This avoids launching either number parser for ordinary
identifiers. Recheck that dispatch and the failure convention on every sync.

Keep the check inside the number entry. This preserves the order of the
reader's parameter-cache accesses. The existing
[symbol-or-number.rkt](expander/read/symbol-or-number.rkt) still handles
custom readtables, quoting, escaped characters, keywords, case conversion
and constructing prefixed strings. For example, `#xface` starts with
`#` when it reaches the number parser and `"face"` in radix 16 remains
numeric. Signs still introduce infinities, NaNs and imaginary numbers.

### 4. Classify fixed ASCII delimiters once

Import `fixed-delimiter?` in [delimiter.rkt](expander/read/delimiter.rkt).
In `readtable-char-delimiter?` keep the existing readtable lookup, the
`'no-delimit` case and the non-character case (including EOF). For the
resolved character, consult `check-parameter` for a dot and use
`fixed-delimiter?` otherwise. A readtable can map a letter to a delimiter
or override a punctuation character. Looking at the raw input first would
miss those mappings.

The reader checks token boundaries for almost every input character.
Repeated whitespace tests and a chain of character comparisons are costly
on ordinary letters and digits. The local helper generates a 128-byte
literal at expansion time from ASCII whitespace and the upstream punctuation
list. Non-ASCII characters still use `char-whitespace?` and the explicit
U+FEFF rule. Keep the table independent of reader parameters and check for
changes to the upstream punctuation, whitespace and dot rules on each sync.

### 5. Prepare a datum in one configuration copy

In [main.rkt](expander/read/main.rkt), replace only the nested call
`(reading-at (discard-comment config) line col pos)` with
`(reading-at/discard config line col pos)`. Define and export this helper in
[config.rkt](expander/read/config.rkt). Use one `struct*-copy` to set the
three location fields and clear `keep-comment?`. A sequence often asks
for comments before the next datum. Previously this produced a temporary
configuration and field array just to clear one flag. Keep the enclosing
configuration intact. Verify that upstream still leaves every other field
unchanged in both operations.

Move the six fallback lambdas from `make-read-config` to private functions
in the same module. Preserve their arities, diagnostics and the two
identity coercions. Previously each read created six fresh procedures,
even when the input needed no extension. These defaults capture no state.
The datum and syntax provider roots expose neither the configuration nor
these procedure identities. Recheck that boundary on refresh. Keep each
`or` with its user-supplied callback first, and keep the parameter cache
and graph and buffer state separate for each top-level read.

The compiler also recognizes directly entered tail-recursive bindings
with wide environments. This reduces scanner closures without a source
rewrite in the whitespace scanner.

### 6. Pass context explicitly to two private reader helpers

In [symbol-or-number.rkt](expander/read/symbol-or-number.rkt), move
`unexpected-quoted` to module scope. Pass `in`, the current `config` and
`mode` before the two original arguments at both the pipe and backslash
sites. This avoids creating a closure for every ordinary token to handle
a rare diagnostic. Preserve the offending character and distinguish
symbols, keywords and number prefixes in the error message.

In [sequence.rkt](expander/read/sequence.rkt), lift `read-one/not-eof`
to module scope. Pass the port, enclosing sequence configuration,
opening end position, closer and opening character before the original
arguments. This saves a closure and its capture array on each sequence.
Keep `first-read-one` at each call site. The dotted tail uses `config`
and a regular element uses `config/keep-comment`. Report EOF against
the opener, using the element configuration for indentation and the
closer name. Verify nested sequences, quoted tokens and malformed input
after refreshing either file.

### 7. Preserve dynamic reader parameters

Keep the upstream parameter definitions and guards. Webify used to lower
`make-parameter` to a closure with a private mutable cell. A direct setter
changed the cell, but `parameterize` installed a different binding, so a
request for exact decimals could silently read an inexact value. The
[Webify lowering](../pkgs/webracket-lib/compiler/webify/lower.rkt) now
creates a parameter procedure that shares the [runtime binding chain](../pkgs/webracket-lib/compiler/runtime-wasm/core/parameters.rkt).
A write updates the nearest binding or the default. Dynamic bindings and
writes run the guard, and unwinding restores the enclosing binding.

After a refresh, verify that reader exports and the parser still refer
to the same parameter objects. Run the split reader regression for nested
overrides, guard rejection, setters and exception restoration. Rebuild
lowered provider caches when changing the parameter representation.

### 8. Read short decimals before constructing the general configuration

Keep the probe at the ordinary datum entry in
[read-provider-root.rkt](expander/read-provider-root.rkt). For repeated
top-level numbers this avoids a configuration, parameter cache, scratch
string and substring per datum. Moving it into token scanning would still
pay for setup and would probe nested elements in ordinary source files.
Leave recursive reads and syntax reads on their existing paths.

The host definition of `webify-try-short-decimal` always declines.
[Webify](../pkgs/webracket-lib/compiler/webify/read-provider.rkt) removes
only that top-level definition from the flattened reader linklet so that
the compiler resolves its calls to the private
[Wasm port helper](../pkgs/webracket-lib/compiler/runtime-wasm/core/ports.rkt).
After refreshing, verify the host binding still exists and the split
provider contains a call to the scanner. The split regression checks both
the optimization and reader behavior.

The entry checks the current readtable, `read-cdot`, decimal exactness
and single precision on each call. The Wasm probe requires an open
string-backed input port with no pending UTF-8 bytes or read handler.
Skip at most 31 ASCII whitespace characters. Follow the grammar and
rounding in step 2, requiring ASCII whitespace or EOF after the number.
Only commit a complete match, using ordinary character reads to preserve
locations, CRLF handling and port progress. Leave the delimiter unread.
On failure return false without consuming anything so the original reader
sees the complete input, including whitespace. Keep the limits in sync
with `short-decimal` and recheck negative zero, longer tokens, comments,
symbol suffixes, custom readtables and exactness overrides.

## Refresh checklist

1. From the WebRacket repository root, save the local reader patch before
   replacing any files. The following commands show the exact edits to the
   upstream files and the changes in the corresponding Racket sources.
   Set `next` to the new upstream revision.

   ```sh
   mkdir -p local
   old=39bb8e670cfc32eee930b9eaab7d7bf27aedfd80
   git diff 47b56f3f6 HEAD -- racket-src/expander/read/number.rkt \
     racket-src/expander/read/delimiter.rkt \
     racket-src/expander/read/config.rkt racket-src/expander/read/main.rkt \
     racket-src/expander/read/symbol-or-number.rkt \
     racket-src/expander/read/sequence.rkt > local/reader.patch
   git -C ../racket diff "$old" "$next" -- racket/src/expander/read \
     racket/src/expander/common racket/src/expander/host/string-to-number.rkt
   ```

2. Copy the new upstream reader and its required dependencies into the staged
   tree. Check for renamed, removed and newly required files. Keep the two
   local provider roots and `read/webracket-fast.rkt`. Review the changes
   before reapplying any shortcut. Drop a shortcut if upstream now provides
   it or its assumptions no longer hold.
3. Check `git apply --check local/reader.patch` against the fresh sources.
   If it applies and the assumptions still hold, use `git apply local/reader.patch`.
   Otherwise port the local changes by hand as described
   above. Leave the upstream parser and its error branches intact. The
   compiler proof in step 1 survives a reader refresh independently.
4. Compare the patched tree with a clean copy of the new revision. For
   `unchecked-string->number` compare returned values, signed zero, rejection
   and errors across radices, conversion modes, precision and exactness.
   For delimiters compare all Unicode scalar values with both settings of
   `read-cdot`. Exercise custom readtables, recursive reads, source locations, callback
   overrides, comment handling and EOF separately.
5. Set `R` to the installed Racket executable. Check cold builds of both
   providers and the split reader's cache reuse and invalidation.

   ```sh
   python3 tools/verify-separate.py tests --racket "$R" --fresh \
     test/reader-fast-paths.rkt test/reader-script-split-regression.rkt \
     test/test-expander-read-provider.rkt webify/test-read-syntax-provider.rkt \
     test/primitive-single-result-migration-test.rkt
   ```

6. Run the full closure suite and `test-basics`. Look at `sum1` for short
   decimals and `read1` for symbols and delimiters. Report the shared
   provider size once and distinguish its first build from warm client
   builds. Update this guide and the staging manifest with the new
   revision, local differences and the new clean baseline for step 1.
