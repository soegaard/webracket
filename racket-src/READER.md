# Updating WebRacket's Racket reader

The upstream baseline is the `racket/src/expander` directory at Racket commit
`39bb8e670cfc32eee930b9eaab7d7bf27aedfd80`. See [the staging manifest](README.md).
Before these optimizations, all 39 files in `read/`, the seven staged
`common/` helpers and `host/string-to-number.rkt` matched that revision
byte for byte. The pre-optimization WebRacket commit is `47b56f3f6`.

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
