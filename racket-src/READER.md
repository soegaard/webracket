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
