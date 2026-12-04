# Primitive semantics metadata

`pkgs/webracket-lib/compiler/private/primitive-semantics.rkt` is an experimental,
descriptive table. **No compiler pass imports it.** Adding or changing an entry
does not enable folding, remove checks, change arity handling, or alter lowering.
The current compiler tables remain authoritative during this validation stage.

The pilot contains `not`, `fixnum?`, `vector-ref`, `make-vector`, `box`, `values`,
`call-with-values`, and `current-output-port`. Its tests compare their arities
with the current compiler and check representative behavior in both runtimes,
with simplification enabled and disabled. This is evidence for the declarations,
not a proof of every claimed property.

## Declaration syntax

```racket
(define-primitive-semantics name
  [binding binding-spec]
  [signatures
    [formals -> results case-clause ...]
    ...]
  [effects effect ...]
  [allocation allocation-spec]
  [raises raise-spec]
  [termination termination-spec]
  [predicate type]
  [fold fold-spec]
  [rewrites rule-id ...]
  [lowering lowering-id]
  [notes string ...])
```

Only `binding` and nonempty `signatures` are required. Clause order is immaterial;
duplicate and unknown clauses are errors. The macro defines `name:semantics`, an
immutable record, without binding `name` or registering an optimizer. Declarations
are checked when their module is instantiated. An explicit
`build-primitive-semantics-table` call constructs an immutable ownership-keyed
table and rejects duplicate entry names or owners.

Bindings are `(core primitive-id)` or `(provider module-path export-id)`.
Lookup accepts those explicit keys and never promotes a bare name to a core
binding. This lookup is not a binding resolver: any eventual compiler consumer
must obtain the key from verified binding ownership, not identifier spelling.

Arguments use `[name type]`. Optional positional arguments have separate
signatures. A repeated sequence uses `#:rest [name type]`, optionally followed by
`#:last [name type]` for a final argument after that sequence. For example:

```racket
[signatures
  [([proc procedure] #:rest [args any] #:last [tail list]) -> unknown]]
```

Positional arity is derived. Overlapping call shapes are rejected, even when
their argument types differ; declaration order never selects a clause.
Registered target types, nonempty `(or type ...)` unions, and scalar
`(literal datum)` singleton types are supported. These are data descriptions,
not contracts that the parser invokes. `fixnum` describes the target range.

Each signature can contain:

- `[requires (rule-id argument-name ...) ...]`: named dependent conditions.
- `[keywords [#:key name type required-or-optional] ...]`: keyword call shape.
- Overrides of `effects`, `allocation`, `raises`, `termination`, and `fold`.

Keyword types apply when supplied. No default keyword value is inferred. All
argument names, including rest, last, and keyword arguments, must be distinct.
Requirements and callback effects must refer to arguments in the same signature.
An overridden common clause is still checked for malformed or unbound references.

## Results and behavior

Results describe **normal returns**, not proof that the call succeeds:

| Description | Meaning |
| --- | --- |
| `(values type ...)` | Exactly those result types; an empty list means zero results |
| `(values type ... #:rest type)` | A fixed prefix followed by zero or more results |
| `(same-values rest-name)` | Return the rest arguments with their count, order, and identity |
| `(result-rule id)` | A registered result-analysis interface; initially reports unknown |
| `unknown` | No useful result information |
| `never` | No normal return, which is not the same as zero results |

`primitive-signature-result-arity` reports conditional result counts for a given
positional argument count. It does not validate argument expressions, keyword
presence, types, bounds, effects, or initialization. Unknown rules and `never`
return `#f` from this query; neither is treated as zero or one result.

| Property | Values and defaults |
| --- | --- |
| `effects` | `unknown` (default), `none`, or explicit effects |
| `allocation` | `unknown` (default), `none`, `may`, `(fresh mutable)`, `(fresh immutable)` |
| `raises` | `unknown` (default), `checks-only`, `may` |
| `termination` | `unknown` (default), `guaranteed`, `may-diverge` |
| `predicate` | `unknown` (default) or a target type |
| `fold` | `never` (default) or an evaluator description |
| `rewrites` | No rules by default |
| `lowering` | `unknown` by default |

Effects include `(read region)`, `(write region)`, `(io region)`,
`(invoke argument)`, and `(control continuations)`. Regions currently include
`heap`, `parameters`, `ports`, `external`, and `runtime-state`. An explicit effect
list claims to be complete, but allocation and exceptions are separate fields.
Invoked callbacks have transitive effects that remain unknown unless separately
established. Optional keyword callbacks may be absent; their effect is a possible
invocation, not a promise that invocation occurs.

`checks-only` asserts that arity, argument types, and declared requirements account
for all validation failures; after those checks succeed, the operation does not
raise. `may` allows failures after validation. Termination describes completion
of a valid call, normally or exceptionally. Allocation exhaustion and target
resource behavior require separate review before using these claims in an
optimization; no such permission is derived by this module.

Fresh allocation requires a fixed single result. It must not be used to replace
repeated mutable constructors with a shared constant. Predicate information
requires unary, keyword-free signatures returning one boolean.

Allocation includes temporary storage within a primitive's implementation, not
just fresh objects visible to user code. In particular, the `values` helper packs
results into Wasm arrays, so its pilot declaration records `may` even though the
individual returned values retain their original identities. Call-site argument
evaluation and ABI packaging must be considered separately by any future consumer.

## Symbolic interfaces, not executing handlers

Folding descriptions are `(portable evaluator-id)` or `(target evaluator-id)`,
optionally followed inside that form by `#:when guard-id`. The registry checks
evaluator names and modes. Thus `fixnum?` names `wr-signed-fixnum?` as a target
evaluator; it cannot accidentally name that evaluator as portable.

The registry contains interface declarations only. The parser does not load or
execute proof rules, result rules, evaluators, guards, rewrite rules, or lowering
code. The initial result-rule, fold-guard, and rewrite registries are empty.
Validation clients can supply a `primitive-semantics-registry` to
`parse-primitive-semantics` with `#:registry`; macro declarations use the default
pilot registry.

Lowering interfaces specify positional arity plus required and accepted keyword
sets. Declarations must agree with those interfaces. The pilot's interface arities
are cross-checked against the current compiler. Emitted Wasm and argument padding
remain in their existing implementation.

Before enabling any consumer, executable folding handlers need a reviewed protocol
for input eligibility, target agreement, cost limits, exceptions, result counts,
constant representation, and identity. An evaluator must be able to decline a fold.
Named rewrites likewise need their own checks for evaluation order and failures.

## Validation and adoption

Run the focused checks through the repository runner, selecting the installed
Racket executable explicitly:

```sh
python3 tools/verify-separate.py tests \
  --racket '/Applications/Racket v9.3.0.2/bin/racket' \
  test/primitive-semantics-test.rkt \
  test/primitive-semantics-regression.rkt
```

The host suite checks malformed declarations, scoped references, call-shape
overlaps, conservative defaults, result counts, ownership keys, lowering
interfaces, and that loading the compiler does not load this module. The runtime
suite checks actual values, exception categories, mutations, identity, callbacks,
and parameterization; it checks the exact transcript, including the module-free
bootstrap printer's existing final `#<void>` line. Its native control uses an
explicit signed 30-bit fixnum predicate rather than the host's fixnum range.
Generated Wasm and JavaScript are removed; sources and receipts remain under
`local/`.

Next steps require a separate decision: resolve observed discrepancies, review
the semantics of a particular consumer, and migrate that consumer with focused
regressions. Importing the table into optimization or code generation is outside
this initial implementation.
