# Primitive semantics metadata

`pkgs/webracket-lib/compiler/private/primitive-semantics.rkt` supplies positional
arities for every registered core primitive. Three core port operations also
declare how to pass omitted arguments to Wasm. The compiler consumes
941 single-result proofs, 235 boolean-result proofs,
12 character, string and symbol result proofs, 12 arithmetic result proofs,
69 constant-fold policies, 21 arithmetic partial folds, four typed comparison
partial folds, 17 quoted accessor folds, nine quoted predicate folds, 40 unused-call
permissions, 40 fixed result counts and the call-specific count for `values`, its unary
identity simplification, 53 comparison-repeatability decisions, and
the mutable normal result of `make-vector`, three vector predicates of that
result, and the existing `box?`, `mutable-box?`, `immutable-box?` and `immutable?`
facts around core `box` and `box-immutable`, and four predicate facts around core
`vector`, plus 22 existing folds around string, byte string and immutable vector
constructors and conversions. All uses go through
restricted adapters. The pair and list constructors supply twelve call-specific
predicate proofs. Box, pair, list and vector constructors also supply 36
accessor proofs. Thirteen direct list-call folds cover empty construction,
unary forwarding, and empty-list search or removal. Other metadata is descriptive.

The positional catalog originally supplied only argument counts for 648
primitives. Their declarations in `private/primitive-behavior-facts.rkt` now
record the runtime facts established by source review. The review describes
each supported call shape and records uncertainty where the implementation
leaves a field open. The reviewed declarations carry explicit permissions for
single-result and boolean-result proofs, repeatability, folding, and unused-call
elimination.
The validation checks observed behavior, audits runtime helpers, and compares
the existing compiler tables.
Module and module-free programs run in both runtimes, with simplification
enabled and disabled. See the [validation review](primitive-semantics-validation.md)
for the source evidence, dispatch limits, and negative controls.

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
  [approvals approval-id ...]
  [lowering lowering-id]
  [wasm-call pad-missing]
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
`integer` includes exact integers and finite integral flonums, following
Racket's `integer?`. `exact-integer` describes exact integers.
`rational` includes exact rationals and finite flonums, following Racket's
`rational?`.
`box` includes both mutable and immutable boxes; `mutable-box` describes a
box whose contents can be changed, regardless of the contained value's type or
mutability. Allocation annotations are separate from this result-type fact.
`nonempty-list` describes a pair whose cdr is a proper list. The empty list can
be described by the singleton type `(literal ())`.
`association-list` describes a proper list of pairs. `hash` includes both
`mutable-hash` and `immutable-hash`.

Each signature can contain:

- `[requires (rule-id operand ...) ...]` declares named dependent conditions.
- `[keywords [#:key name type required-or-optional] ...]`: keyword call shape.
- Overrides of `effects`, `allocation`, `raises`, `termination`, and `fold`.

Keyword types apply when supplied. No default keyword value is inferred. All
argument names, including rest, last, and keyword arguments, must be distinct.
Requirement operands and named callback effects refer to arguments in the same
signature. The index in `list-index-in-range` and the count in
`pair-prefix-length` also accept `(literal n)` for a fixed nonnegative integer.
An overridden common clause is still checked for malformed or unbound references.

## Results and behavior

Results describe **normal returns**, not proof that the call succeeds:

| Description | Meaning |
| --- | --- |
| `(values type ...)` | Exactly those result types; an empty list means zero results |
| `(values type ... #:rest type)` | A fixed prefix followed by zero or more results |
| `(same-values rest-name)` | Return the rest arguments with their count, order, and identity |
| `(result-rule id)` | A registered result-analysis interface; initially reports unknown |
| `unknown` | No established normal-result description |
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
| `approvals` | No optimizer permissions by default |
| `lowering` | `unknown` by default |
| `wasm-call` | `unknown` by default. `pad-missing` passes a missing-value marker in each omitted trailing slot. Add `#:arity-error runtime` when a wrong direct arity evaluates its operands and raises in the running program. |

Effects include `(read region)`, `(write region)`, `(io region)`,
`(invoke argument)`, `(invoke-host)`, `(invoke-stored-procedure)`, and
`(control continuations)`. Regions currently include
`heap`, `parameters`, `ports`, `external`, and `runtime-state`. An explicit effect
list claims to be complete, but allocation and exceptions are separate fields.
All three invocation forms permit transitive effects from the invoked code.
`(invoke-host)` covers dynamically selected JavaScript methods, and
`(invoke-stored-procedure)` covers callbacks obtained from runtime data such as a
structure's equality property. Invocation is possible only on paths that reach
the callback.

These claims describe valid calls after the stated input checks, with optional
debug instrumentation disabled. They concern observable state, rather than every
machine load or store: reading immutable numeric representation is not a mutable
heap read, and filling a newly allocated object is covered by allocation. Error
formatting and exception handlers can allocate or invoke user code on invalid
inputs. A future consumer must account for those paths before discarding checks.

`checks-only` asserts that arity, argument types, and declared requirements account
for all validation failures; after those checks succeed, the operation does not
raise. `may` allows failures after validation. Termination describes completion
of a valid call, normally or exceptionally. Allocation exhaustion and target
resource behavior require separate review before using these claims in an
optimization; no such permission is derived by this module. The pilot leaves
`raises` unknown for `values` and the `current-output-port` setter, whose helpers
can allocate. The setter records both a parameter read (to choose the active
binding) and a parameter write.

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
code. The result-rule and fold-guard registries are empty. The rewrite registry
contains `comparison-repeatability` for the reviewed typed comparison operands
and `exact-integer-preserving` for the two reviewed unary arithmetic operations.
The `list-result-follows-tail` rule relates the properness of the `cons` or
`list*` result to its last operand.
The operand relations describe the stored box content, pair fields, and list or
vector elements. For `list*`, the last operand supplies the tail and the
preceding operands supply its guaranteed elements.
Validation clients can supply a `primitive-semantics-registry` to
`parse-primitive-semantics` with `#:registry`; macro declarations use the default
pilot registry.

Symbolic lowering interfaces specify positional arity plus required and accepted
keyword sets. For a core primitive with `[wasm-call pad-missing]`, its signatures
provide the lowering arity directly. The runtime validates these entries against
the Wasm function definitions when it constructs the helper index.

Before enabling another folding consumer, executable handlers need a reviewed protocol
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
  test/primitive-semantics-regression.rkt \
  test/primitive-semantics-evidence-test.rkt \
  test/primitive-semantics-validation-regression.rkt \
  test/primitive-arity-migration-test.rkt \
  test/primitive-optional-call-test.rkt \
  test/primitive-single-result-migration-test.rkt \
  test/primitive-arithmetic-migration-test.rkt \
  test/primitive-arithmetic-fold-migration-test.rkt \
  test/primitive-pair-list-migration-test.rkt \
  test/primitive-accessor-migration-test.rkt \
  test/primitive-list-call-migration-test.rkt \
  test/primitive-accessor-ffi-regression.rkt \
  test/inexact-regrouping-regression.rkt \
  test/simplifier-scaling-test.rkt \
  test/constructor-call-migration-test.rkt \
  test/vector-ref-single-result-test.rkt \
  test/primitive-boolean-result-test.rkt \
  test/primitive-numeric-predicate-migration-test.rkt \
  test/primitive-numeric-operation-migration-test.rkt \
  test/primitive-comparison-call-migration-test.rkt \
  test/primitive-collection-migration-test.rkt \
  test/primitive-hash-migration-test.rkt \
  test/primitive-unicode-migration-test.rkt \
  test/primitive-mutability-predicate-migration-test.rkt \
  test/primitive-pair-selector-migration-test.rkt \
  test/primitive-comparison-contract-regression.rkt \
  test/primitive-comparison-migration-test.rkt \
  test/quote-syntax-fold-regression.rkt \
  test/primitive-fold-migration-test.rkt \
  test/primitive-discard-migration-test.rkt \
  test/primitive-result-count-migration-test.rkt \
  test/primitive-values-identity-migration-test.rkt \
  test/primitive-repeatability-migration-test.rkt \
  test/fixnum-repeatability-test.rkt \
  test/primitive-result-mutability-test.rkt \
  test/box-mutability-migration-test.rkt \
  test/box-kind-predicate-migration-test.rkt \
  test/box-immutable-migration-test.rkt \
  test/vector-predicate-migration-test.rkt \
  test/constructor-predicate-migration-test.rkt \
  test/make-vector-predicate-test.rkt \
  test/box-predicate-migration-test.rkt \
  test/primitive-arity-cache-regression.rkt \
  test/primitive-fixnum-migration-test.rkt \
  test/primitive-flonum-migration-test.rkt \
  test/primitive-text-migration-test.rkt \
  test/primitive-port-migration-test.rkt \
  test/constructor-result-test.rkt \
  test/constructor-result-regression.rkt \
  test/scc-pruning-regression.rkt \
  test/trivial-let-values-test.rkt \
  test/trivial-let-values-regression.rkt
```

The host suite checks malformed declarations, scoped references, call-shape
overlaps, conservative defaults, result counts, ownership keys, lowering
interfaces, and the compiler's restricted adapter boundaries. The original
runtime suite retains its 18 named regression groups. The additional validation
suite generates calls for the individually selected primitives and representative
entries from the positional catalog. It captures observations independently of
metadata, then interprets the declarations against those observations. It
checks result counts/types, input requirements, exceptions, mutations, identity,
callbacks, parameterization and the declared fold evaluators. Structurally valid
false declarations must produce counterexamples. The catalog checks cover all
648 positional entries against the registry, runtime functions, and existing
direct or first-class dispatch. Representative calls also run in the full matrix.

Each Wasm transcript must agree with the native control, including its exception
categories and ordered callback events. The native control models the signed
30-bit target fixnum predicate and bound queries. Numeric and character
values are compared by their recorded payloads; their `eq?` results are not used
as a portable object-identity oracle. Other objects exercise identity separately.
Actual lexical bindings, renamed core imports and same-named foreign exports are
checked in addition to the ownership-key API.

The evidence suite writes the live compiler comparison and transitive helper
inventories to `evidence.json`. The runtime suite saves complete stdout/stderr,
timings and observation counts in `results.json`. Both use unique directories
under `local/`. Generated Wasm and JavaScript are removed even on test failures;
sources and receipts remain. These Node checks do not claim browser qualification.

## Primitive name inventory

`private/primitive-inventory.rkt` holds the compiler registrations and the
compatibility names used during module resolution. A bare name registers a
compiler primitive. A `[name position]` entry also places the name in the
synthetic kernel export and core runtime symbol lists. The positions preserve
the established symbol order independently of the compiler's registration
order. Use the next unused position when adding a name to both lists.

An optional third field controls first-class core procedure objects.
`direct-only` marks the 17 helpers that have only a direct calling convention.
`keep-core-object` marks the 54 registrations whose core objects are emitted
even when an FFI declaration uses the same name. A compiler-only row with a
policy uses `#f` for its position. The registry produces 1,426 core objects
with no active foreign declarations. The arity evidence suite checks that
the 28 repaired first-class entries use the Wasm types their invokers expect.

The ten entries in `kernel-compatibility-symbols` retain their existing module
and symbol roles. They include the `prop:procedure` value and the façade or
expander names for collection lookup and syntax. Compiler-only registrations
include assignment helpers such as `boxed` and bootstrap procedures such as
`format`. Module programs continue to select the formatting provider through
the existing import rules.

FFI wrapper naming reserves the union of compiler registrations and synthetic
kernel names. For example, an FFI declaration named `error` gets the Wasm name
`$ffi:primitive:error`, leaving `$error` available for the core implementation.
At the start of each parse, the compiler restores the core registry and
installs the current compilation's foreign names. A foreign name that shares
a core spelling uses the same registry entry. `--list-primitives` starts from
the core registry and adds only the foreign names requested for that listing.
The inventory regression builds two programs in a single Racket process and
checks that the second can call core `error` after the first uses the foreign
declaration. It also checks the registry against the core semantics records and
links a procedure-property module from published artifacts after its source is
removed.

## Argument arity and Wasm call shapes

`private/primitive-arity.rkt` projects argument counts by walking the core
registrations and requiring a semantics declaration for each. Source identifiers require
verified binding identity, including renamed imports; bare spelling does not
establish ownership. Existing compiler-owned primitive IDs use explicit `(core
name)` keys. FFI declarations and compiler-internal debug helpers supply their
own arities. Provider ownership still governs whether a source call can use the
core arity. The 648 original positional entries come from their reviewed
behavior declarations. The original positional and Wasm dispatch audit is in
`test/support/primitive-arity-catalog.rkt`.

The Wasm generator uses the same arity projection for each procedure object.
Core objects carry `#f` in the guest-visible result-arity field. The inlining
table derives argument ranges from the declarations. Explicit direct-call ranges
remain for `bytes-convert`, `peek-bytes`, and `peek-string`.

259 core procedures declare padded Wasm calls. For example, the port commit
declaration has the following form.

```racket
(define-port-semantics port-commit-peeked
  [signatures
    [([count exact-nonnegative-integer] [progress any] [event any]) -> (values boolean)]
    [([count exact-nonnegative-integer] [progress any] [event any] [p input-port]) -> (values boolean)]]
  [wasm-call pad-missing])
```

The declaration must name its own core lowering. Its positional signatures
cover consecutive counts and extend the same named, typed prefix one slot at a
time. Both the direct inliner and the first-class invoker use these counts.
The direct inliner appends `$missing` once, including for a tail call. The
three-argument commit thus reaches the four-slot `$Prim34` entry. The runtime
reads the current input port when it sees the marker. The
three-argument `instance-set-variable-value!` takes an empty rest list in its
fourth slot and uses its bounded rest-list invoker.

A plain `[wasm-call pad-missing]` reports a wrong direct arity at compile
time. The 28 procedures that historically used generic direct calls declare
`[wasm-call pad-missing #:arity-error runtime]`. For example, a direct call
to `hash-iterate-value` with too many arguments evaluates those arguments
before raising a catchable arity exception. Both forms use the same padding
for legal calls. First-class calls check arity in the selected runtime invoker.

The runtime checks the entry's named function type, its parameter and result
types, and the typed call in the selected invoker. The regression also checks
the program's split import and executes direct and first-class calls at each
supported arity. The byte and port observations exercise the meaning of the
slots even where two Wasm types have identical parameters.
[Primitive inventory and exceptions](primitive-semantics-validation.md#optional-argument-calling-conventions)

Racket 9.3.0.2 reports an unknown result count for `port-commit-peeked`,
`write-bytes-avail-evt`, and `write-bytes-avail/enable-break`. Each Wasm
entry returns one value on success. The single-result comparison accepts
that refinement and continues to return the host's conservative answer in
comparison mode.

The bounded rest-list invokers check the full arity range before packing the
optional arguments. The custom port constructors, the two wraparound subtraction
primitives, and the two linklet instance variable operations use this convention.
The unsafe fixnum comparisons and flonum division use binary helpers for
two-operand direct calls and accept one or more operands through their procedure
objects. The unsafe bitwise operations also accept an empty operand list.

The namespace setters and removers use the public Racket argument order and
default to the current namespace. A constant binding rejects reassignment and
can be removed. WebRacket stores top-level variables without a separate
identifier map. The inspector, linklet recompilation, and hash chaperone
entry points use their existing compatibility models.

The adapter's internal `current-primitive-arity-mode` parameter supports `legacy`,
`compare`, and `metadata` (the default). Comparison returns the legacy answer and
raises on disagreement with a declaration. For 17 direct-only helpers, comparison
accepts the audited target shape when the legacy lookup returns `#f`. Metadata
mode uses the declared arity. The regression harness supplies an independent
reflection reference in `test/support/primitive-reflection-reference.rkt` for
legacy and comparison modes. Arity memoization distinguishes modes
and ownership exclusions, and the existing per-parse FFI reset clears the cache.
Comparison checks apply when queries execute; verification must not bypass those
queries by reusing already compiled output. The migration was exercised in
comparison mode before enabling the metadata default.

The migration suite checks ownership, fallback, FFI resets, optional-argument
padding, and an intentionally incorrect arity. The runtime matrix also queries
first-class arity at five argument counts per available primitive. Removing all non-arity
facts leaves the adapter's answers unchanged. The evidence report still reads
the independent `primitive-arity/legacy` path, avoiding a circular comparison.

The cache regression edits an isolated copy of the metadata and all adopted adapters, then
checks ordinary output-cache misses/hits and separate-module rebuild/no-op work.
For optional-call changes, set
`WEBRACKET_TEST_CACHE_EDITS=metadata,behavior-catalog,optional-call-adapter`
when running `test/primitive-arity-cache-regression.rkt`. This exercises
signature, catalog, and adapter invalidation along with warm and source-free
builds. Include `result-adapter` when reviewing result-count changes.
The compiler-source fingerprints include the inventory, metadata, and adapters.
Editing only the independent reflection reference yields an ordinary cache hit
and a separate-compilation no-op.
Separate expansion records the primitive façade's source when available. It
then detects an edit before the host bytecode loader runs. A comment-only edit
can refresh expansion while reusing the existing Wasm.
It also publishes a dependency, removes its source, and verifies that a new
consumer compiles and runs using the published artifacts, followed by a no-op.
That dependency exercises single-result proofs, including vector reads across
mutation and a caught bounds error. It also checks the repeated
`not` comparison, `fixnum?` results, effects and a same-named nonboolean function,
plus direct constant folds including a false result and the target fixnum boundary.
Unused `not` and `fixnum?` calls exercise ordinary and recursive bindings, observable operand
effects, an argument value-count error and a shadowed function's result-count error.
The `values` checks cover zero/one/multiple results, mismatched binders, operand
value-count errors, evaluation order and a shadowed variadic function whose
result count differs from its argument count.
The cached frontend syntax is produced before arity-dependent lowering; this
migration does not add metadata to that earlier cache key. The test removes its
copied installation, outputs and private caches, while retaining receipts.

## Second compiler consumer: single-result proofs

`private/primitive-single-result.rkt` adopts `not`, `fixnum?`, `make-vector`,
`box`, `current-output-port`, `vector-ref`, the fourteen constructors and
conversions below, the seventeen unary predicates listed under unused-call
elimination, the nine character and string operations, the ten arithmetic
operations, the fourteen pair and list operations, the ten list calls,
the twenty-seven comparison calls, the twenty collection calls, the
twenty-one additional pair selectors, the sixteen mutability and hash
predicates, twenty-two core hash operations, eighteen Unicode queries,
nineteen numeric predicates, and twenty-two operations for division, roots,
rounding, rational queries, and bits.
The `single-result` approval requires exactly one fixed result for every
declared signature. Both the getter and setter signatures of
`current-output-port` must satisfy this check. Result types do not cross the
adapter boundary. Unknown, conditional, and varying results give a conservative
answer. The 22 decisions formerly supplied by reflection now have explicit
approvals. `single-result-or-nonreturn` lets the one-result check also accept an
audited signature marked `never`, such as `raise` or the two-argument
`continuation-prompt-available?` path. The call still runs and can raise.

The adapter records a refusal for the 19 reviewed primitives that can return
multiple values or have an unknown result count. Examples include
`quotient/remainder`, `values`, and `call-with-values`. These declarations
replace the former `multi` flag. `hash-values` and `hash-filter-values` already
have reviewed single-result proofs.

The compiler's `single-valued-primitive?` query uses this projection for verified
core bindings. Source identifiers and IR variables require actual binding
identity, including renamed imports. Provider aliases and FFI declarations are
excluded before consulting the cache. Primitives without a proof receive the
conservative answer, including `values` and `call-with-values`. The 487
registrations outside the approval projection agree on that answer with the
independent reference. Neither the SCC result-count adapter nor the unary `values`
identity adapter changes this query. Using call-specific result counts in the
simplifier's single-value proof would require another reviewed change.

Wasm generation also uses this query when a local `let-values` or top-level
`define-values` binds exactly one name. A direct `primapp` already identifies
the primitive. If the query proves one ordinary result, the compiler stores
it directly and omits the call to `$expect-one-value`. Operand evaluation and
primitive error checks still run. Calls without a single-result proof
still need the check, which also unpacks a one-element `$Values` bundle.
Zero and multiple binders keep their own count checks.

The internal `boxed` and `unboxed` helpers used by assignment conversion
each return one value on normal completion. The constructor returns a fresh
`$Boxed` cell. Initializers and assignments supply single operands, and
multiple bindings check and unpack their values before storing them.
Reading a cell returns its current value. The proof preserves the read,
the operand checks, and the separate guards for early `letrec` access.

The internal `current-primitive-single-result-mode` parameter provides `legacy`,
`compare`, and `metadata` (the default). Comparison returns the old answer and
raises on disagreement. It allows `#f` (unknown) to `#t` (one result) for
reviewed refinements, including `vector-ref`, `string->symbol`, `reverse`,
`string-find`, and the eight list calls below.
It rejects the reverse disagreement
and discrepancies for other bindings. The original five entries agree with the
legacy proof; comparison was exercised before selecting the metadata default.
Memoization distinguishes modes and is cleared by the per-parse FFI reset.
The evidence report uses the legacy query so comparison stays independent.

### Optimizer approvals

The typed declarations attach approvals in their entry roster. The reviewed
positional catalog records them beside each approved binding. An
`[approvals ...]` clause can also specify permissions in an individual
declaration. Each adapter projects its own permissions and validates the
signature and behavior required by its optimization.

| Approval | Consumer |
| --- | --- |
| `single-result`, `single-result-or-nonreturn`, `refuse-single-result` | Primitive-wide result-count proofs |
| `boolean-result` | Boolean-valued expression simplification |
| `repeatable-predicate`, `repeatable-typed` | Comparison simplification with repeatable operands |
| `fold` | The declared constant evaluator and its operand guards |
| `arithmetic-rewrites`, `typed-comparison-rewrite`, `literal-accessor-rewrite`, `literal-predicate-rewrite` | The named rewrite family and its shape checks |
| `discard` | Unused-call elimination after operand and result checks |

The first five entries change where an existing proof comes from. Adopting
`vector-ref` adds precision: Racket CS can reflect an unconstrained result count,
while WebRacket's reviewed helper returns exactly one element on normal return.
The saved repro shows the resulting simplification:

```racket
;; Legacy proof retains the binding's result-count check.
(lambda (v i) (let ([x (vector-ref v i)]) x))
;; Metadata proves that a normal return has one result.
(lambda (v i) (vector-ref v i))
```

This does not prove that the call succeeds, is discardable, has a particular
result type, or can be shared across mutable reads. The read and its vector,
index and bounds checks remain. Operand value-count checks and evaluation order
also remain. The consumer review covers trivial lets, identity wrappers,
conditionals, pair access and empty-list folds, typed-expression proofs, and
discard/repetition checks; see the [validation review](primitive-semantics-validation.md).

The runtime matrix includes 26 initial single-result contexts and 52
vector-read cases covering errors, mutation, identity and consumers of the
stronger proof. Module configurations also check renamed core imports and
same-spelled foreign `box` and `vector-ref` bindings returning multiple values.
Host regressions compare simplified expressions across all three modes, assert
the intended `vector-ref` IR change, and reject unrelated comparison mismatches.
No compile-time or startup speed benefit has been measured for this refinement.

### Positional single-result proofs

The adapter uses metadata for 139 positional primitives whose one-result
declarations agree with the independent Racket 9.3.0.2 reflection check.
Examples include `mcar`, `placeholder-get`, and `flvector-ref`.

The checked core implementations of `reverse` and `string-find` also
produce exactly one value on each normal return. A trivial let can forward
these calls directly. The resulting program still runs the calls, evaluates
each operand once in order, and enforces the argument contracts.

```racket
(lambda (xs) (let ([x (reverse xs)]) x))                  ; Original
(lambda (xs) (reverse xs))                               ; Simplified
(lambda (s needle) (let ([x (string-find s needle)]) x))  ; Original
(lambda (s needle) (string-find s needle))                ; Simplified
```

The simplifier resolves the actual core binding before applying the proof.
The [validation review](primitive-semantics-validation.md#positional-single-result-adoption)
describes the comparison and regression coverage.

### Arity and one normal result for constructors and conversions

The two adapters explicitly admit the fourteen previously validated entries
below for their positional arities and single normal results.

| Accepted positional arguments | Core primitives |
| --- | --- |
| One | `box-immutable`, `vector->immutable-vector`, `string-copy`, `string->immutable-string`, `symbol->immutable-string`, `keyword->immutable-string`, `bytes->immutable-bytes` |
| One or two | `make-string`, `make-bytes` |
| Zero or more | `vector`, `vector-immutable`, `string`, `string-append-immutable`, `bytes` |

These are migrations of existing decisions. The compiler still pads a direct
one-argument `make-string` or `make-bytes` call with `$missing` so the runtime
supplies the default fill. The report of one normal result leaves operand
evaluation, argument checks and failure paths in place. Calls through different
bindings, including provider and FFI names, continue to use their own arity and
result behavior.

Comparison requires exact agreement for every new arity and result query.
`constructor-call-migration-test.rkt` compares 134 simplified expressions
after one and two passes, and compares emitted Wasm for direct and first-class
references with simplification off and on. The comparison normalizes named
function order and temporary local names. The runtime matrix adds 58 common
call cases and 15 module cases. The cache regression repeats the common cases
after isolated compiler edits and after removing the compiled library's source.

### Arity and one normal result for character and string operations

The arity adapter admits `char-upcase`, `char-downcase`, `char-foldcase`,
`char-titlecase`, `integer->char`, `char->integer`, `string-ref`, `string-append`
and `string->symbol`. The existing arity and single-result queries agree for
the first eight, and the `string->symbol` arity also agrees.

Host reflection leaves `string->symbol`'s result count unknown. The Wasm
helper returns exactly one symbol both when it finds an interned name and when
it inserts a new one. The new proof lets the simplifier remove the forwarding
binding in `(lambda (s) (let ([x (string->symbol s)]) x))`. The rewritten body
still evaluates `(string->symbol s)` once, with its operand evaluation, type
checks, allocation and interning. The proof applies to verified core bindings.

The runtime matrix adds 18 contexts for these operations and nine renamed
module calls. The arity checks exercise fixed and variadic calling shapes as
first-class procedures. The source-free and cache checks reuse the common cases.

## Third compiler consumer: boolean-result proofs

`private/primitive-boolean-result.rkt` adopts `not`, `fixnum?`, the seventeen
unary predicates listed under unused-call elimination, the twenty-seven comparison
calls, the sixteen mutability and hash predicates below, `hash-empty?`,
`hash-has-key?`, twelve Unicode character predicates, nineteen numeric
predicates, `bitwise-bit-set?`, and `vector-empty?`.
It checks every signature for exactly
`(values boolean)` as its result descriptor.
The `[predicate fixnum]` annotation does not participate: a boolean result from
`fixnum?` is not a claim that its argument or its result is a fixnum. Unknown,
multiple, conditional and mixed-signature results supply no proof. A present
entry with no proof does not fall back to a stronger answer.

The compiler's `boolean-valued-primitive?` query verifies binding ownership,
including renamed imports, and excludes providers and FFI overrides before
consulting its cache. Only the primitive-application case of
`obviously-boolean-valued-expression?` consumes the new fact. It also requires
accepted argument arity and single-valued operands. Result-count proofs,
discardability, repeatability and other result-type analyses keep their own
conditions.

The internal `current-primitive-boolean-result-mode` parameter provides `legacy`,
`compare` and `metadata` (the default). The old boolean analysis had no primitive
application case, so its answer is unknown. Comparison returns that old answer
while permitting unknown-to-boolean refinements for the explicitly approved
entries. Other disagreements, including a reverse refinement, are errors.
Comparison was run before enabling the metadata default. Memoization
distinguishes modes, and the per-parse FFI reset clears the cache.

The minimal repro now removes the redundant boolean comparison:

```racket
(lambda (x) (boolean=? (not x) (not x)))
;; The simplified form preserves both operand evaluations:
(lambda (x)
  (let* ([ignored-a (not x)]
         [ignored-b (not x)])
    #t))
```

The separate repeatability proof now admits both `not` and `fixnum?` through
the restricted adapter described below, while excluding mutable vector reads.
Knowing a boolean result alone does not grant repeatability. Effects, errors and
reads before initialization remain governed by their existing checks. No execution-time or
startup speedup is claimed from the smaller expression alone.

The host regression covers the repro, comparison policy, projection boundaries,
binding identity, FFI/provider exclusions, argument checks and compound boolean
proofs. The runtime matrix covers the original boolean-result contexts and 43
additional cases, with 19 additional import and re-export cases in module mode.
These cover true and false results, target fixnum boundaries, operands that
return zero or multiple values, effects,
mutations, exceptions and shadowed names. Module fixtures explicitly import
`boolean=?` from `racket/bool`; module-free fixtures use the bootstrap primitive.

### Staged comparison simplification

The same comparison used for `not` applies to the seventeen reviewed predicates.
The boolean-result proofs first enable the fold for `boolean?`, `char?`,
`string?`, and `symbol?`, which already had repeatability proofs. Adding the
remaining thirteen repeatability proofs enables the fold for the rest. The
checker requires two ordered predicate evaluations in the first rewritten
expression. For example, `(boolean=? (pair? x) (pair? x))` becomes two bindings
of `(pair? x)` followed by `#t`. A later pass may remove unused calls after
checking operand evaluation and initialization.

The two adapters retain independent comparison parameters. The regression
selects each path separately, checks the expected refinements and verifies
which comparisons remain. Cases with invalid arity, zero or multiple operand
values, mutable reads, foreign procedures and distinct bindings still exercise
their normal runtime checks and evaluation.

## Fourth compiler consumer: constant folding

`private/primitive-fold.rkt` uses 69 reviewed constant-fold policies, including
predicate, arithmetic, comparison, identity, and stencil calls.
The compiler supplies explicit host and target evaluators, including
`wr-signed-fixnum?`. The metadata parser records symbolic evaluator names.
The fold adapter selects the reviewed descriptor for each adopted binding.

For example, the adapter accepts `(portable host-not)` for `not` and
`(target wr-signed-fixnum?)` for `fixnum?`. A unary predicate signature must
describe one operand of its reviewed type and one boolean result, with no rest
or last arguments, keywords, or dependent requirements. Disabled or unrecognized
descriptions decline folding. Effects, allocation, termination, predicate
annotations and lowering facts do not grant permission through this adapter.

The evaluation protocol distinguishes `(primitive-fold-success #f)` from
`(primitive-fold-declined)`. Wrong argument counts, missing handlers, evaluator
exceptions and results that fail the reviewed count or type check decline the fold. A declined
fold retains the original application for normal compilation and runtime checks.
Successful results pass through the existing constant normalizer. Predicate
and comparison evaluators return one immediate boolean. Arithmetic evaluators
return one number. The `identity` evaluator returns the operand itself, and
the stencil mask-width evaluator returns the target's exact width, `26`.

The simplifier requires a verified core reference and operands it can extract as
quoted datums. The extractor declines syntax quotes and keeps literal `#f` as a
valid argument. As a result, `(boolean? (quote-syntax marker))` and
`(not (quote-syntax marker))` reach ordinary evaluation and return `#f`.
Source queries verify binding identity, including renamed imports, and exclude
provider aliases and FFI overrides. Nonconstant operands, operand effects,
zero/multiple operand values and lexical shadows retain their existing handling.
The reviewed evaluator inventory supplies legacy permission for all 69 adopted
folds. The independent legacy evaluator uses `webracket/primitives` for host
evaluation, with target operand checks where needed.
Discardability and repeatability have their own adapters.

The internal `current-primitive-fold-mode` parameter provides `legacy`, `compare`
and `metadata` (the default). Comparison requires identical permissions and
evaluation outcomes, including refusals, and returns the legacy answer. It does
not allow a precision increase. Comparison errors escape the fold-refusal handler
so a mismatch cannot silently disappear. The regression also compares simplified
IR. The comparison path uses the reviewed inventory for permission and
`evaluate-primitive-fold/legacy` for the evaluator outcome. Both checks are
independent of the projected descriptor. The original compiler was compared
before integration, and the integrated comparison mode ran before enabling the
metadata default.

Host checks cover 26 constants per predicate, both wrong arities, negative
descriptor/evaluator controls, binding ownership, FFI/provider exclusions and
non-pilot fallback for the original `not` and `fixnum?` migrations. The runtime
matrix includes their 20 focused fold contexts,
in addition to the earlier primitive, single-result and boolean-result probes.
The source-free/cache fixture checks folded constants after publishing a
dependency and removing its source; isolated edits to the folding adapter must
invalidate both ordinary and separate-module output caches. This migration
consolidates existing behavior; no new optimization or speedup is claimed.

The literal-type policies cover `regexp?`, `pregexp?`, `byte-regexp?`,
`byte-pregexp?`, and `flvector?`. The portable evaluators give the same
answers as the core on quoted datums, including character and byte pregexps.
When the regexp provider owns a predicate alias, its calls reach the provider.

The fourteen type and resource predicates fold quoted datums to booleans.
Constructing live resource values and applying the predicates to them remain
runtime operations. The `treelist?` evaluator uses the WebRacket façade to
preserve support for the host treelist compatibility implementation.

The stencil folds use target evaluators for ordinary and system stencil
vectors. The `identity` fold checks that its evaluator returns the same
object, including `#f`. It applies to core references while imports of
`webracket/function` use the provider binding.

The `eq?` and `eqv?` evaluators use the target's tagged and interned literal
representations. `eqv?` also admits exact integers outside the fixnum range.
`equal?` additionally admits strings and bytes by contents, and pairs, vectors,
and boxes whose contents pass a bounded walk. Hashes, including hashes nested
in containers, reach the runtime's key comparisons.

Parsing validates runtime quotation data before the optional simplifier.
The quotation lowerer uses the same literal classification and child
traversal. The `fxvector?`, `chaperone?`, `continuation?`, and `subprocess?`
policies fold supported quoted operands to the target result `#f`. These
adoptions complete the removal of the `foldable` property from the primitive
database.
[Quotation validation regressions](primitive-semantics-validation.md#quotation-validation-and-constant-false-folds)

### Constant folding and repeatability for the reviewed unary predicates

The thirteen additional folds cover `boolean?`, `char?`, `null?`, `pair?`,
`string?`, `bytes?`, `symbol?`, `vector?`, `box?`, `number?`, `real?`,
`rational?` and `integer?`. Each uses its reviewed host evaluator on admitted
quoted inputs. The comparison covers permissions, successful booleans, refusals,
and simplified IR. The runtime suite pairs direct literal calls with first-class
Wasm calls on the same inputs. Its numeric cases include signed zero, nonfinite
flonums, exact rationals, and exact and inexact complex literals.

The same batch migrates the existing repeatability decisions for `boolean?`,
`char?`, `string?`, and `symbol?`. The comparison suite exercises those facts
in character comparisons whose operands branch on the predicates. It checks
renamed bindings, foreign bindings, and calls with observable operand evaluation.

## Initializer ordering and simplifier profiling

`private/primitive-initializer.rkt` gives both consumers a narrow query for the
verified core binding and actual positional argument count. Renamed core imports
retain their binding identity.
Lexical shadows, provider-owned aliases, and FFI names lack a core decision.

The simplifier's `unsimplified-pure-apps` counter uses `effects none` and
`allocation none` to classify argument calls. `unsimplified-foldable-looking-apps`
also uses the existing single-value check. These diagnostics describe behavior
on valid calls. Both counters analyze arguments only when profiling is enabled.

For `letrec`, Waddell and SCC lowering use the signature alongside a proof about
operand evaluation. A movable call needs nonallocating, effect-free behavior,
`checks-only` exceptions, guaranteed termination, and a direct call with no
argument packaging. The current proof accepts
unrestricted `any` operands, with no pending dependent requirements, and verifies
that each operand produces one value and that the initializer produces the
binding's expected count. Reads must come from initialized, unassigned locals.
Table entries for allocation, effects, and result counts describe the Wasm
operation after its inputs pass the declared checks.

Fresh constructors such as `box` enter the ordered allocation class. Heap
number constructions also stay in order. Other initializers use the sequential
path when their checks or behavior remain unproven. For example, `vector-ref`
can read mutable data and check bounds, and `make-vector` can fail its size check.
SCC pruning still requires its separate discard and result-count proofs.
[Initializer regression](../test/primitive-initializer-regression.rkt)

## Fifth compiler consumer: unused-call elimination

`private/primitive-discard.rkt` adopts deletion permissions for 40 core
predicates, including the 21 positional predicates below. The projection requires exactly
one `any` argument, no rest/last or keyword
arguments, no dependent requirements, and one known normal result. It also
requires all four behavior facts: `effects none`, `allocation none`,
`raises checks-only` and `termination guaranteed`. With that call shape, supplying
one value discharges the primitive's checks. Missing or weaker facts deny deletion;
they do not fall back to a stronger legacy answer. Result types beyond the count,
folding, predicate annotations, rewrite names and lowering descriptions grant no
permission through this adapter.

This is a proof about the primitive operation, not about evaluating its operand.
The two consumers retain their independent obligations:

| Consumer | Checks that remain |
| --- | --- |
| Simplifier's `discardable-expression?` | Verified core ownership and call arity; every operand must be safe to discard and produce one value. Effects, exceptions and recursive reads remain observable. Unused bindings separately require the initializer's result count. |
| SCC lowering's `discardable-result-count` | Verified primitive ownership after alpha-renaming; operand effects, initialization readiness and single-value checks; the complete initializer's result count must match the binding count before pruning. |

The compiler query accepts verified source identifiers, including renamed predicates,
and existing compiler-owned primitive IDs. Providers and FFI overrides are
excluded before consulting metadata. Primitives outside the projection use
the independent whitelist decision.

The internal `current-primitive-discard-mode` parameter provides `legacy`,
`compare` and `metadata` (the default). Comparison returns the independent old
whitelist decision. It permits a change from denied to permitted for a verified
unary call to `fixnum?` or one of the 21 positional predicates. It requires
exact agreement for all other queries.
The simplifier and all three recursive-lowering strategies run in comparison mode
before enabling metadata by default. The metadata lookup for a resolved
primitive ID is constant-time.

The existing `not` optimization now also applies to `fixnum?`:

```racket
(lambda (x) (let ([unused (fixnum? x)]) 42))
;; Simplifies to:
(lambda (x) 42)
```

Before adoption, this nonconstant call remained in the simplified IR. A second
repro, `(letrec ([unused (fixnum? 17)]) 42)`, remained in SCC output with
simplification disabled. It now becomes `42` without invoking constant folding.
The old path remains independently executable and retains both calls.

An implicit multi-expression lambda body is retained at this simplifier stage.
Recursive pruning also retains a lambda-parameter operand when the existing
readiness proof cannot establish it; this applies to `not` too. This migration
does not extend those analyses. Host regressions check the exact removal cases
and unchanged retention cases under both debug settings, plus all three recursive
lowering strategies with simplification off/on. Zero or multiple binders still
cannot accept either predicate's one result.

The runtime matrix checks 71 unused-call contexts per configuration, plus eight
module-only checks for renamed core imports and same-named foreign functions
with effects and multiple results. It checks actual values, output characters,
effect order, exceptions, zero/multiple-valued operands and recursive reads.
The `fixnum?` cases also include both target fixnum boundaries and inexact values;
an unused predicate result can be deleted regardless of its classification.
The source-free/cache fixture checks these behaviors after publishing a dependency
and removing its source; edits to the deletion adapter invalidate ordinary and
separate-compilation caches. The `fixnum?` extension removes additional safe calls;
no runtime or startup speedup has been measured.

### Arity, one normal result and unused-call permission for seventeen predicates

The three adapters each explicitly admit the same seventeen reviewed core bindings.

| Runtime check | Predicates |
| --- | --- |
| Immediate tag or value | `boolean?`, `char?`, `null?`, `void?`, `eof-object?` |
| Heap type | `pair?`, `string?`, `bytes?`, `symbol?`, `keyword?`, `vector?`, `box?` |
| Number type or immutable numeric data | `number?`, `real?`, `rational?`, `integer?`, `exact-integer?` |

Each takes one unrestricted value and returns one boolean. The Wasm helpers
have no calls, allocation, writes, loops, or validation beyond the unary call
shape. For `rational?` and `integer?`, reading a flonum payload inspects an
immutable field. The allocation-free proof applies to these reviewed
implementations. Procedure testing on a struct follows a separate helper
that allocates a sentinel pair.

The migration requires all 51 decisions to match the independent legacy paths.
Deletion still requires the simplifier or SCC pruning to establish one value,
safe operand evaluation, and readiness of recursive references. For example,
`(let ([unused (pair? (values 1 2))]) 42)` raises an arity exception.
`(letrec ([unused (pair? #f)]) 42)` is eligible for pruning before constant folding.

The comparison covers 153 simplifier contexts under both debug settings and
24 recursive-initializer cases in basic, Waddell and SCC lowering, with
simplification off and on. The runtime matrix and source-free/cache checks reuse
the same independently specified results for ordinary and recursive contexts.

## Sixth compiler consumer: call-specific result counts

`private/primitive-result-count.rkt` adopts the normal result counts of core
`values` and the 40 unary predicates in the unused-call adapter. The
`values` signature has no fixed, keyword or last arguments, one
unrestricted rest argument, and `(same-values rest-name)` as its result relation.
The adapter passes that projected signature and the positional argument count to
`primitive-signature-result-arity`. Thus zero arguments give zero results, one
argument gives one result, and so on. It does not interpret `(same-values ...)`
as permission to substitute arguments or exploit their identity. Each reviewed
predicate signature gives one result for a unary call.

Only SCC pruning's existing count calculation uses this adapter. Before asking
for the count, the caller still verifies core ownership, deletion permission,
operand effects, readiness and exactly one value from every operand. The final
count must match the number of binders. For example:

```racket
(letrec-values ([() (values)]) 42)           ; matching zero results: may prune
(letrec-values ([(x y) (values 1 2)]) 42)   ; matching two results: may prune
(letrec-values ([(x) (values 1 2)]) 42)     ; result-count error: retain
(letrec-values ([(x) (values (values))]) 42) ; operand value-count error: retain
(letrec-values ([(x) (pair? #f)]) 42)      ; matching one result: may prune
(letrec-values ([() (pair? #f)]) 42)       ; result-count error: retain
```

`pruning-primitive-result-count/legacy` retains the former
`(if (eq? sym 'values) argc 1)` formula. Its default answer of one for
other primitives is valid after SCC's safety checks. The new positional
predicates become eligible for pruning through the separate deletion permission.

Unknown, `never`, variadic, mismatched or unsupported result descriptions produce
`#f`, never zero. A present unsupported entry cannot fall back to a stronger
legacy count. Missing approved entries are errors. Behavior, allocation, folding,
lowering and predicate fields do not affect this count projection or grant any
new deletion permission. In particular, `values`' temporary allocation and
unknown resource-failure behavior remain separate from normal result counts.

`current-primitive-result-count-mode` supplies `legacy`, `compare` and `metadata`
(the default). Comparison requires exact agreement, including zero versus
unknown, and returns the old count. Before integration, counts 0, 1, 2, 3, 4, 8
and 1000 were checked against the old formula and native `values`. Integrated
host checks compare actual lowered code for 18 contexts across basic, Waddell
and SCC lowering, simplification off/on and both debug settings. The adapter
adds no recursive analysis or decision cache.

The full runtime matrix includes 34 `values` cases and 57 fixed-count cases
per configuration, plus six `values` and four predicate cases in module mode.
The tests inspect
values, identity/order, output, effects and exception categories. Source-free
execution and cache invalidation cover the new adapter as well. This is a
behavior-preserving migration. The fixed-count IR checks cover all three
lowering strategies, both debug settings and simplification off/on.

## Seventh compiler consumer: unary values identity

`private/primitive-values-identity.rkt` migrates two existing simplifier rules.
It adopts only core `values` with exactly one positional argument. The result
relation `(same-values xs)` proves that the argument is returned with its
identity preserved; an ordinary one-result description would not prove this.

The two consumers preserve their different single-value checks:

```racket
(values x)                              ; may become x when x is single-valued
(values (produce))                      ; retain when the producer count is unknown
(let ([x (values (produce))]) (list x x))
;; may become (let ([x (produce)]) (list x x)): the binding checks one value
```

The standalone rule still requires `obviously-single-valued-expression?` for the
operand. The binding rule still retains its one-variable binding, and any later
removal of that binding requires the existing independent proof. Operand
evaluation is neither duplicated nor dropped. Zero and multiple operand values,
effects, exceptions and uninitialized reads remain observable, including after
a second simplifier pass.

The projection recognizes the single unrestricted rest signature, its matching
`same-values` result relation, the `values` lowering identifier, and the reviewed
effect/termination/allocation/raising summaries. Missing or unsupported facts
decline the rewrite; a disabled adopted entry cannot fall back to a stronger
legacy answer. Unrelated predicates, fold policies, rewrite suggestions and
notes cannot authorize forwarding.

The generic `allocation may` and `raises unknown` summaries are retained. They
are not deletion proofs. This consumer is explicitly restricted to the audited
direct unary lowering, which emits the operand without a result array or helper
call. It does not adopt zero/multiple-result packaging or first-class calls.
Nor does it make `values` universally single-valued, change SCC pruning, or
change the separate `append` and `list*` identity rules.

`unary-values-identity?/legacy` retains the two original symbol/argument-count
patterns. `current-primitive-values-identity-mode` supports `legacy`, `compare`
and `metadata` (the default). Comparison requires exact agreement and returns
the old answer. Core binding identity, provider ownership and FFI exclusions
are checked before querying metadata. Renamed core bindings are recognized by
the query; this migration preserves existing conservative decisions in the
standalone simplifier's earlier primitive-recognition path.

Host regressions compare actual IR for 25 contexts, with repeated simplification
and both debug settings. The runtime matrix adds 36 contexts per configuration
and ten module cases for renamed and unrelated imports. These check values,
object identity, fresh allocation, output, mutation, exceptions, zero/multiple
operand values and unknown producers against independent expected results.
Source-free execution covers both forwarding paths. Cache checks edit an
isolated copy of the metadata and every adapter, requiring rebuilds followed by
no-ops. This preserves existing optimization behavior; no speedup is claimed.

## Eighth compiler consumer: comparison repeatability

`private/primitive-repeatability.rkt` reads existing repeatability decisions
for five core predicates and supplies reviewed refinements for 35 more.
It also projects the thirteen existing typed comparison decisions below.
A repeatable predicate returns the same boolean on normally returning calls
given the same operand value. The comparison rule separately checks whether the
operand is repeatable and initially preserves both evaluations:

```racket
(lambda (x) (boolean=? (not x) (not x)))
;; The comparison disappears, while the initial rewrite preserves evaluation:
(lambda (x)
  (let* ([first (not x)] [second (not x)]) #t))
```

The projection admits 40 reviewed predicate lowerings with one unrestricted
argument, one boolean result, no additional requirements, no effects or
allocation, checked argument errors, and guaranteed normal termination. The
reviewed implementations inspect tags, types, or immutable value data and
return immediate booleans. Each lowering requires explicit approval for this
projection.

The query remains primitive-wide, matching the old whitelist. Actual call
arity, result type, operand value counts, source expression identity and operand
repeatability are separate checks in the comparison rules. Existing evaluation
scaffolding retains effects, exceptions and recursive reads. Later deletion
requires its own independent proof. The expression proof keeps its existing
per-pass memoization; the adapter adds no recursive analysis or decision cache.

The predicate projection covers `not`, `fixnum?`, the seventeen unary
predicates listed under unused-call elimination, and the 21 positional
predicates below. Unsupported or incomplete
declarations yield `#f` without a stronger legacy fallback, and a missing adopted
declaration is an error. Source queries require binding identity and exclude
provider-owned aliases and FFI names. Unadopted comparisons retain the independent
legacy decision.

`current-primitive-repeatability-mode` provides `legacy`, `compare` and
`metadata` (the default). Comparison returns the old decision and requires exact
agreement for existing permissions. It accepts false to true for the explicit
list of reviewed refinements. Reverse changes and differences for
other adopted bindings are rejected.

Before enabling that refinement, the default simplifier retained this comparison:

```racket
(lambda (x) (boolean=? (fixnum? x) (fixnum? x)))
```

The metadata path removes it, initially binding both predicate results before
returning true. This exposes the same separate deletion opportunities as `not`.
Host regressions compare actual IR for 24 existing contexts, six newly removable
`fixnum?` contexts and twelve unchanged retention contexts, with repeated
simplification and both debug settings. A renamed import is recognized by the
binding query; the isolated host simplifier still retains its import spelling.
Compiled module checks verify renamed imports and unrelated provider bindings.

The full runtime matrix includes 32 `not` repeatability contexts and 28 `fixnum?`
contexts per configuration, with six additional module cases for each predicate.
The fixnum cases include target boundaries, adjacent bignums, inexact numbers,
NaN and nonnumeric values. Assertions check ordinary results, changing
state, output, exactly-once operand effects, errors and their order, unknown
producers, recursive initialization and unrelated imported predicates.
Source-free execution and cache invalidation cover the new adapter and the
existing comparison behavior. The `fixnum?` extension removes an additional
redundant comparison; no runtime or startup speedup has been measured.

### Character, string and symbol comparisons

`private/primitive-comparison-result.rkt` supplies twelve normal-result proofs
to the existing `char=?`, `string=?`, and `symbol=?` rules. The character group
covers `string-ref`, `integer->char`, and the four character case operations.
The string group covers `string`, `string-copy`, `string-append`,
`string-append-immutable`, and `string->immutable-string`. The symbol group
covers `string->symbol`. Mutable and immutable string results both establish
the string kind. The adapter checks approved core bindings, their lowerings and
the declared kind of their single normal result.

The repeatability projection covers those twelve bindings and `char->integer`.
Each lowering needs its explicit `[rewrites comparison-repeatability]` approval
and a compatible signature and effect description. The review covers the
runtime's Unicode mapping calls, reads of string contents, string allocation,
and the symbol table update performed by `string->symbol`. Comparison rules
require structurally identical, repeatable operand expressions. They preserve
both operand calls in order, including their contracts and allocations. For
example, `(char=? (string-ref s i) (string-ref s i))` still performs both bounds
checks when the reads succeed. String comparison uses content equality, so two
fresh copies can compare equal.

Both proof adapters have independent `legacy`, `compare`, and `metadata` modes.
All twenty-five decisions require agreement in this migration. The proofs
describe normally returning calls even when the operand expression can raise.
Wrong-arity calls continue through the existing call validation in the
preserved operand evaluations.

### Positional predicate adoption

The compiler adopts four decisions for each of 21 reviewed core predicates,
including `mpair?`, `flvector?`, `placeholder?`, and `regexp?`. Their
records describe a single Boolean result for one unrestricted operand.
Each approved lowering uses the unary Wasm calling convention and checks a
tag, immutable field, or stable compatibility value.

The Boolean and repeatability proofs reduce
`(boolean=? (mpair? x) (mpair? x))` to a true result after the original
predicate evaluations. Unused-call elimination can also remove a safe
`(mpair? x)` from a `begin` expression, an unused `let` binding, or a
nonfinal expression in a procedure, `let`, or `letrec` body. `lambda`
and each `case-lambda` clause use the same body simplifier with their
own formal bindings. Clause order determines which matching `case-lambda`
clause runs.

The `let` simplifier filters the body before collecting its references.
When a removed expression held the last reference to a binding, the
initializer's discard and result-count proofs determine whether the
binding can be dropped. Recursive readiness checks protect reads before
initialization, and the final body expression supplies the result values.

All three rewrites still require verified core ownership and the appropriate
operand and binding checks. The [validation review](primitive-semantics-validation.md#positional-predicate-adoption)
describes the direct and first-class checks and the regression cases.

## Ninth compiler consumer: constructor result mutability

`private/primitive-result-mutability.rkt` supplies the existing facts that a
normally returning core `make-vector` produces a mutable vector and core `box`
produces a mutable box. For `make-vector`, the consumer is
the `immutable?` constructor fold. It retains the complete constructor:

```racket
(lambda (n fill) (immutable? (make-vector n fill)))
;; Existing behavior, now justified by the result metadata:
(lambda (n fill)
  (let ([result (make-vector n fill)]) #f))
```

The make-vector projection accepts only `(core make-vector)`, its reviewed lowering, and
the two positional signatures for an exact nonnegative length and optional
unrestricted fill. Both must return exactly `(values mutable-vector)`. The
projected fact is `'mutable`; `#f` means unknown, not an immutable result. An
unsupported declaration declines the fold without a stronger legacy fallback.
A missing adopted entry is an error. Other declarations cannot opt themselves in.

Argument requirements, effects, allocation, raising and termination do not
justify removing this call. They remain the retained constructor's
responsibility. In particular, fresh mutable allocation alone is not a proof of
the result type. The runtime validates the length, supplies the default fill of
zero, and constructs a vector with its immutable field set to zero, including
for an empty vector. The migration changes none of those steps.

The query is primitive-wide, matching the original branch. It does not certify
call arity: a wrongly aritied constructor remains in the IR and keeps its
existing compile-time or runtime error. Operand evaluation, single-value
contexts, errors, allocation and debug instrumentation remain intact. Later
passes retain their independent deletion checks. Other constructor folds are
unchanged. Source queries require binding identity and exclude provider-owned
aliases and FFI names before consulting the projection.

`current-primitive-result-mutability-mode` supports `legacy`, `compare` and
`metadata` (the default), without a CLI flag. Comparison uses the independent
old rule, requires exact agreement, and returns the old decision. The adapter
adds a constant-time lookup and no recursive analysis or decision cache.

Host regressions compare actual IR for 21 contexts with one/two simplifier
passes and both debug settings. The native control and eight Wasm configurations
check 31 contexts, plus four module cases for renamed and unrelated imports.
They cover empty/nonempty vectors, omitted/explicit fills, size/contract/arity
errors, operand value counts, ordered effects, recursive reads, mutable content,
fresh identity and lexical shadows. Source-free execution preserves the fold,
errors and effects. Cache checks edit an isolated copy of the metadata and each
adapter, require rebuilds followed by no-ops, and inspect exact output.
This is a behavior-preserving migration; no speedup is claimed.

### Existing immutable?/box fold

Core `box` now declares `(values mutable-box)` instead of the less precise
`(values box)`. The mutability adapter accepts only the reviewed core binding
and lowering, one positional `any` argument and exactly that mutable-box
result. Generic `box`, unknown results, rest/keyword signatures and unrelated
bindings cannot establish this fact. Unsupported adopted declarations decline
without falling back to the old hard-coded answer.

```racket
(lambda (x) (immutable? (box x)))
;; Existing behavior, preserved by the migration:
(lambda (x) (let ([ignored x]) #f))
```

The operand runs once in a single-value context. Zero/multiple results, operand
errors and recursive uninitialized reads retain their failures. As in the
existing `box?`/`box` fold, the consumer elides the temporary box allocation;
this policy is unchanged and is not inferred from the metadata. It grants no
new resource-failure or instrumentation guarantees. The make-vector rule keeps
its complete call. The later batch below adopts `box-immutable`. The two box-specific
mutability predicates use the result-predicate adapter described below.

Comparison requires exact agreement with the independent old rule. Host checks
compare 23 contexts after one/two passes and with both debug settings. The
native control and full Wasm matrix check 33 common cases plus nine module
cases, including effects, errors, value counts, renames, shadows and unrelated
providers. Independent classification accepts mutable boxes and rejects
immutable boxes and non-box values. Source-free execution and isolated cache
edits cover both shared adapters. This adds precision to the declaration and
migrates an existing decision; it enables no new rewrite or measured speedup.

## Tenth compiler consumer: predicates of constructor results

`private/primitive-result-predicate.rkt` uses the declared `(values mutable-vector)`
result of core `make-vector` for three reviewed predicates:

| Predicate | Normal result |
| --- | --- |
| `vector?` | `#t` |
| `mutable-vector?` | `#t` |
| `immutable-vector?` | `#f` |

Before adoption, all three predicates remained around a nonconstant `make-vector`
call after one or two simplifier passes. The new folds remove only the predicate:

```racket
(lambda (n fill) (vector? (make-vector n fill)))
;; Becomes:
(lambda (n fill)
  (let ([result (make-vector n fill)]) #t))
```

The constructor still runs exactly once. Its operand evaluation, single-value
requirements, size checks, allocation, instrumentation and failures remain. A
wrongly aritied constructor keeps its existing failure. The enclosing predicate
must pass its existing arity check before the rule is considered.

The adapter admits only core `make-vector`, its reviewed lowering, the two
positional argument layouts and the exact mutable-vector result from both
signatures. The three predicate meanings are explicitly reviewed against their
runtime implementations; this is not a general type inference engine. A mutable
allocation or a mutability fact alone cannot establish that the result is a
vector. Constructor effects and resource annotations provide no deletion
permission. Other constructors and predicates retain their existing handling.

Answers are tagged as `(constant #t)` or `(constant #f)`. Bare `#f` means no
proof, so an unsupported result type cannot accidentally produce a false fold.
Missing adopted declarations are errors; present unsupported declarations
decline without a stronger legacy fallback. Both the constructor and predicate
require verified core binding identity, including renamed imports. Lexical,
unrelated provider, provider-owned and FFI bindings remain excluded.

`current-primitive-result-predicate-mode` supports `legacy`, `compare` and
`metadata` (the default). The independent legacy query reports no make-vector
predicate rule. Comparison returns that old answer and accepts only the three
reviewed changes from unknown to the specified tagged constant. Wrong constants,
reverse changes and refinements for unrelated pairs are rejected. The projection
is built once; each query does a bounded lookup with no recursive analysis.

Host regressions retain the three original repros, check 48 constructor contexts
with one/two passes and both debug settings, and compare unchanged cases for
other constructors, wrong predicate arities and shadows. The full runtime matrix
adds 99 cases per configuration and 18 module cases, checked against independent
expected results and native Racket. The source-free and cache fixture checks all
three predicates, both constructor arities, effects, errors and shadows, and
includes isolated edits to this adapter. This enables three focused predicate
folds; no runtime or startup speedup has been measured.

### Existing box predicate fold

The same result-predicate adapter also supplies the existing fact that core
`box` returns a box. It accepts exactly one positional `any` argument, one
`(values box)` or `(values mutable-box)` result, and the reviewed core binding
and lowering. This explicit recognition of the refined type preserves the
earlier fold; it is not a general subtype engine. The adapter also uses the
stronger mutable-box result for the two predicates below. The separate
mutability adapter above supplies the `immutable?` decision. The later batch
below adopts `box-immutable` through the same two adapters.

The simplifier already performs this rewrite:

```racket
(lambda (x) (box? (box x)))
;; Existing behavior, preserved by the migration:
(lambda (x) (let ([ignored x]) #t))
```

The metadata now supplies `(constant #t)` instead of a hard-coded answer.
The existing consumer still checks both primitive identities and arities, and
evaluates the operand once in a single-value context. Unlike the make-vector
rules above, this pre-existing rule elides the temporary box allocation. That
policy remains in the consumer; result-type metadata does not authorize deletion
of other constructor calls or promise resource-failure or instrumentation
equivalence. The make-vector rules still retain their complete constructors.

The independent legacy box answer and metadata answer must agree exactly in
comparison mode. The unknown-to-constant exceptions for the three make-vector
folds do not apply to box. Unsupported box declarations produce no proof and do
not fall back to the stronger legacy answer. Fresh mutable allocation alone
cannot supply the box result proof.

Host regressions compare 23 contexts after one/two simplifier passes and with
both debug settings, requiring identical IR. The runtime matrix adds 31 cases
per configuration plus nine module cases, covering effects, errors, value
counts, recursive reads, mutable identity, renames and unrelated imports.
The source-free fixture exercises the migrated fold after removing its
dependency's source. Existing isolated edits to the shared adapter continue to
check ordinary and separate-module cache invalidation and no-op reuse. This is
a behavior-preserving metadata migration; no speedup is claimed.

### Existing mutable-box? and immutable-box? folds

Two further reviewed pairs use the same unary core `box` declaration:

| Predicate around `(box x)` | Answer from `(values mutable-box)` |
| --- | --- |
| `mutable-box?` | `(constant #t)` |
| `immutable-box?` | `(constant #f)` |

These are migrations of existing rules. Both keep the old operand-only rewrite:

```racket
(mutable-box? (box x))
;; Becomes:
(let ([ignored x]) #t)

(immutable-box? (box x))
;; Becomes:
(let ([ignored x]) #f)
```

The two pairs require the exact mutable-box result and the reviewed core
binding, lowering and unary `any` signature. A generic `(values box)` still
supports `box?`, but supplies no answer for either mutability predicate.
Unknown, immutable-box or non-box results also decline. Bare `#f` denotes a
missing proof and remains distinct from the known false answer `(constant #f)`.
Fresh mutable allocation alone cannot supply either proof, and unsupported
adopted declarations cannot fall back to the old constants.

The constructor and predicate both require verified binding ownership. The
existing arity guards, single-value operand binding, evaluation order, errors
and initialization checks remain. These rules already elide the temporary
box allocation; the metadata supplies no new deletion permission or resource
guarantee. Quoted-value handling is unchanged; the later batch below adopts
the corresponding `box-immutable` rules.

Comparison requires exact equality for both pairs, without the make-vector
refinement exceptions. Host checks compare 52 contexts after one/two passes
with both debug settings. The native control and full runtime matrix check
66 common cases and 18 module cases, including mutable/immutable contents,
unknown producers, output, value counts, failures, recursive reads, mutable
identity, renames and unrelated imports. The source-free and cache fixture
executes both folds, their effects and errors after removing dependency source,
and checks invalidation plus no-op reuse after isolated metadata/adapter edits.
This changes the source of the decisions, with no claimed speedup.

### Existing predicates of box-immutable results

The ninth entry describes core `box-immutable` as a unary operation taking `any`
and normally returning one `immutable-box`. The declaration records no effects
on existing state and a fresh immutable allocation. Resource failure and
termination remain unknown, and constant folding remains `never`. The record
also supplies facts for the result predicate and mutability adapters.
Its arity and single-result facts were adopted in the later constructor batch.

Four existing folds now obtain their answers from the two result adapters:

| Expression | Predicate result on a normal return | Adapter |
| --- | --- | --- |
| `(box? (box-immutable x))` | `#t` | Result predicate |
| `(immutable? (box-immutable x))` | `#t` | Result mutability |
| `(mutable-box? (box-immutable x))` | `#f` | Result predicate |
| `(immutable-box? (box-immutable x))` | `#t` | Result predicate |

Both adapters require the reviewed core binding, lowering, and exact unary
`any` signature. A generic `(values box)` establishes only `box?`; the other
three facts require `(values immutable-box)`. Missing or unsupported facts do
not fall back to stronger old answers. The tagged false predicate answer is
distinct from an absent proof. Allocation annotations cannot establish any of
these result facts or grant permission to remove calls.

Each consumer keeps the original operand-only policy: evaluate the operand once
in a single-value binding, then return the predicate result. Effects, exceptions,
wrong arities, zero/multiple values, and initialization checks are preserved.
The existing temporary allocation elision is unchanged. The `unbox` rules and
quoted-value handling are outside this migration.

This batch shares one runtime baseline and one final full verification run.
`box-immutable-migration-test.rkt` compares legacy, comparison and metadata paths
in 100 contexts, with both debug settings and one/two simplifier passes. All
four decisions require exact agreement; no new refinement exception is added.
The runtime matrix includes 124 common cases plus 32 module cases with renamed
and unrelated imports. The source-free/cache fixture reuses all 124 common
cases after dependency-source removal and isolated metadata/adapter edits.
This is a migration of existing behavior, with no claimed execution speedup.

### Existing predicates of vector results

The tenth entry describes the variadic core constructor:

```racket
(define-primitive-semantics vector
  [binding (core vector)]
  [signatures [(#:rest [elements any]) -> (values mutable-vector)]]
  [effects none]
  [allocation (fresh mutable)]
  [lowering vector])
```

It accepts zero or more values and normally returns one mutable vector, including
for zero arguments. The runtime constructs a fresh vector. The declaration
leaves raising and termination unknown and keeps constant folding at `never`.
The record also supplies facts for the result predicate and mutability adapters.
Its arity and single-result facts were adopted in the later constructor batch.

| Expression | Predicate result on a normal return | Adapter |
| --- | --- | --- |
| `(vector? (vector ...))` | `#t` | Result predicate |
| `(immutable? (vector ...))` | `#f` | Result mutability |
| `(mutable-vector? (vector ...))` | `#t` | Result predicate |
| `(immutable-vector? (vector ...))` | `#f` | Result predicate |

Both adapters require the reviewed core binding and lowering, exactly one
signature with no fixed arguments, an `any` rest argument, and no trailing or
keyword arguments. Generic `(values vector)` proves only `vector?`; the other
three facts require `(values mutable-vector)`. Unsupported declarations yield
no proof without falling back to stronger old answers. Tagged false answers
remain distinct from absent proofs. Allocation metadata provides neither a
result-type proof nor permission to remove calls.

The consumers retain the existing operand-only policy. They evaluate each
operand once, left to right, in a single-value context before returning the
predicate answer. An operand error or wrong result count stops evaluation before
later operands. The temporary vector allocation remains elided as before.
`vector-immutable`, `vector-ref`, `vector-length` and quoted-vector rules are
outside this batch.

One runtime baseline validates the entry before adoption. The host regression
then compares legacy, comparison and metadata paths in 152 contexts, with both
debug settings and one/two simplifier passes. All four decisions require exact
agreement. The shared final matrix covers 156 common cases and 40 module cases,
including renamed core imports and unrelated providers. The source-free/cache
fixture repeats all 156 common cases after dependency-source removal and isolated
metadata/adapter edits. Constructor-result and trivial-let regressions remain
part of the verification. This changes where the compiler obtains existing
facts; no execution speedup is claimed.

### Remaining predicates of string, bytes and immutable vector results

The two result adapters share the reviewed calling shapes in
`private/primitive-constructor-result.rkt`. That inventory requires the core
binding and lowering, the exact positional signatures including their rest types,
and agreement on the admitted single normal result. Each adapter chooses its
own set of queries. The predicate projection keeps an explicit list of pairs
and represents false as `(constant #f)` so it remains distinct from an absent
proof.

| Constructor or conversion | Normal result type | Folds migrated |
| --- | --- | --- |
| `string`, `make-string`, `string-copy` | `mutable-string` | `immutable?`, `mutable-string?`, `immutable-string?` for each |
| `string->immutable-string` | `immutable-string` | The same three predicates |
| `string-append-immutable`, `symbol->immutable-string`, `keyword->immutable-string` | `immutable-string` | `immutable?` for each |
| `bytes` | `mutable-bytes` | `immutable?`, `mutable-bytes?`, `immutable-bytes?` |
| `make-bytes` | `mutable-bytes` | `immutable?` |
| `bytes->immutable-bytes` | `immutable-bytes` | `immutable?` |
| `vector-immutable`, `vector->immutable-vector` | `immutable-vector` | `immutable?` for each |

For example, `make-string` returns a mutable string after checking its length
and optional fill. Its two signatures also record the Wasm length requirement.

```racket
(define-primitive-semantics make-string
  [binding (core make-string)]
  [signatures
    [([n exact-nonnegative-integer]) -> (values mutable-string)
     [requires (target-string-length-valid n)]]
    [([n exact-nonnegative-integer] [fill char]) -> (values mutable-string)
     [requires (target-string-length-valid n)]]]
  [effects none]
  [allocation may]
  [raises may]
  [lowering make-string])
```

The fold for `(immutable? (make-string n ch))` evaluates `(make-string n ch)`
once before returning `#f`. Twenty-one of the folds retain the full call,
including type, size and arity checks. The existing `vector-immutable` rule
evaluates each operand once, in order, and requires one value per operand
before returning `#t`. The simplifier supplies these evaluation policies
independently of the normal-result facts.

A single baseline and final matrix cover all twelve declarations and 22 folds.
The host regression compares the simplified code in 307 contexts after one and
two passes and with both debug settings. The runtime matrix covers 277 common
cases and 57 additional module cases. The source-free and cache regression
exercises every common case and checks invalidation of the shared inventory along
with the metadata and the adapters.

Adopting more result types, call-specific result counts, effects, additional
folds, deletion permissions, or a new lowering rule requires a separate review
and regressions.

## Arithmetic result proofs

The arithmetic batch adopts 32 decisions for ten core primitives. Their arguments
and normal returns use the existing arity and single-result adapters. Every normal
return contains exactly one value.

| Primitives | Argument count | Result facts used by arithmetic rewrites |
| --- | --- | --- |
| `+`, `*` | Zero or more | Number |
| `-`, `/` | One or more | Number |
| `abs` | One | Real, usable as a number |
| `add1`, `sub1` | One | Number, and an exact integer when the operand is an exact integer |
| `bitwise-and`, `bitwise-ior`, `bitwise-xor` | Zero or more | Exact integer |

`private/primitive-arithmetic-result.rkt` projects seven numeric proofs, three
fixed exact-integer proofs, and two conditional exact-integer proofs. Only the
reviewed primitive and proof-kind combinations enter the adapter. The
`exact-integer-preserving` rule requires the unary number signature and a proof
that the operand is an exact integer. The simplifier retains its separate proofs
about operands, including evaluation and error preservation.

With an exact operand, `(bitwise-ior (add1 (if b 1 2)))` simplifies to
`(add1 (if b 1 2))`. With inexact operands `1.0` and `2.0`, the outer
`bitwise-ior` still checks the result and raises a contract error. The division
`(/ 1 3)` returns a rational, so an enclosing bitwise operation also requires
its own exact-integer check.

`current-primitive-arithmetic-result-mode` selects `legacy`, `compare`, or
`metadata`. Comparison checks the independent legacy answer and returns it.
The simplifier resolves core ownership before looking up a proof. Lexical,
provider-owned, and FFI replacements retain their own behavior. Normal-result
proofs preserve the existing eligibility for identity, regrouping and other
arithmetic rewrites. The compiler still evaluates operand expressions using
the rewrite's original evaluation policy.

Direct zero-argument bitwise calls now produce `-1`, `0`, and `0`. First-class
calls dispatch to rest-only target entries, matching the existing zero-or-more
procedure arities. Nonempty calls validate each exact-integer operand. Both
paths have regression coverage alongside the two simplifier repros.

## Arithmetic folds

The four numeric constant-fold policies use the reviewed `host-add`,
`host-subtract`, `host-multiply`, and `host-divide` evaluators. They call the
same Racket operations on the original operand sequence. The adapter verifies
the binding, lowering, and variadic signature. Failed evaluations, including
`(/ 1 0)`, keep the runtime call.

The 21 partial folds use symbolic `rewrites` on those four entries and on
`bitwise-and`, `bitwise-ior`, and `bitwise-xor`.

| Rules | Decisions |
| --- | ---: |
| Unary forwarding, removal of an exact neutral operand, and zero annihilation | 14 |
| Exact-integer regrouping for addition, multiplication, and bitwise operations, plus ordered constant runs for subtraction and division | 7 |

The adapter admits only the reviewed operator and rule pairs in their existing
precedence. Full constant folding runs first. The simplifier keeps its operand
proofs and evaluation order. Numeric regrouping requires a proof that every
operand produces an exact integer. A bitwise fold can combine literal constants
around unknown operands when the remaining call still checks them.

For example, `(+ 3 (if b 1 2) 4)` becomes `(+ 7 (if b 1 2))`.
`(lambda (x) (* 3 x 3))` retains its multiplication order because `x` may be
inexact. The partial division fold also leaves a failing constant run at its
original runtime site.

`current-primitive-fold-mode` covers both the partial rule selection and the
full evaluator. Comparison checks the independent legacy rule order, evaluator
permissions, and successful or declined evaluations.

## Pair and list constructor results

The pair and list batch adopts 40 decisions. The fourteen arity and fourteen
single-result lookups cover `cons`, `list`, `list*`, `car`, `cdr`, `caar`,
`cdar`, `cadr`, `caddr`, `cddr`, `cadddr`, `cdddr`, `list-ref`, and
`list-tail`. Selectors have one normal result. Their argument, structure, and
index checks still run.

`private/primitive-list-result.rkt` projects twelve call-specific proofs for
`pair?`, `null?`, `empty?`, and `list?` over the three constructors.

| Constructor | Normal result and proper-list proof |
| --- | --- |
| `cons` | A pair. Its properness follows the cdr operand. |
| `list` | The empty list at arity zero and a nonempty proper list at positive arities. |
| `list*` | At arity one the call forwards its operand. At two or more it constructs a pair. Properness follows the last operand in both cases. |

The adapter distinguishes a proved false result from an unknown result. An
unknown tail leaves the `list?` check in the program. The simplifier uses its
original single-value bindings to evaluate the operands left to right before
returning a proved constant. The same constructor proof supplies known-proper
tails to the existing `rest` rewrite, which still checks that there is a first
pair to remove.

`current-primitive-list-result-mode` selects `legacy`, `compare`, or
`metadata`. Comparison checks the independent legacy answer and returns it.
The adoption tests cover empty and dotted lists, one and several arguments to
`list*`, effect order, operand value-count errors, and lexical and provider
bindings. Both compilation forms exercise the difference between
`(cdr (cons x 7))`, which returns `7`, and `(rest (cons x 7))`, which raises a
contract error.

## Accessors of known constructor results

`private/primitive-accessor-result.rkt` admits 36 existing simplifier rules.
The declarations relate the constructor's operands to its contents. A
restricted table pairs each reviewed constructor and accessor with the
selection it can make.

| Constructor | Accessor proofs |
| --- | --- |
| `box` and `box-immutable` | `unbox` selects the operand. |
| `vector` | `vector-ref` selects an in-range literal index. `vector-length` and `vector-empty?` use the operand count. |
| `cons`, `list` and `list*` | `car` and `cdr` select an element or tail. `rest` also requires the existing proper-list proof. |
| `list` and `list*` | `cadr`, `caddr`, `cadddr`, `cddr`, `cdddr` and `list-ref` use the known elements and tail. |
| `list` | `first` through `tenth` select an element within the provided operands. |

The adapter selects an operand, a reconstructed tail, or a constant. The
simplifier evaluates the operands once, left to right, using the existing
single-value bindings. An unknown index, insufficient pair prefix or unproven
proper tail leaves the accessor call in place. These rules apply to immediate
constructor calls with verified core bindings.

`current-primitive-accessor-result-mode` selects `legacy`, `compare` or
`metadata`. Comparison checks both the selected result and refusal to rewrite.
The runtime checks cover both compilation forms and runtimes with
simplification enabled and disabled.

FFI bindings named `car` or `cons` previously let the simplifier remove the
foreign call. Partial folds now require the core implementation of both
operators. Colliding foreign wrappers and their procedure globals have
distinct Wasm names. Quotation still constructs core pairs, and indirect
calls use the selected foreign procedure.

## List call arities, results and folds

Ten new declarations describe `append`, the six membership and association
primitives, and `remove`, `remq`, and `remv`. The arity adapter adopts all
ten signatures. `append` takes any number of arguments. Only the arguments
before the final tail must be lists. `member`, `assoc`, and `remove` accept
a third argument for a comparator. Their fixed-comparator variants take two.

`private/primitive-list-result.rkt` recognizes these exact call shapes.

| Shape | Result |
| --- | --- |
| Zero arguments to `list` or `append` | The declared empty-list literal |
| One argument to `append` or `list*` | The original argument, through `unary-identity` |
| Two arguments with a quoted empty list in second position | `#f` for `empty-list-search-result`, or the empty list for `empty-list-removal-result` |

These thirteen existing folds require a verified core call and the reviewed
signature. The simplifier retains its independent single-value proof and
evaluates operands in order. A third argument still takes the runtime path,
which validates the comparator even when the list is empty.

The existing single-result proofs for `memq` and `memv` agree with the
metadata. The eight other entries have reviewed Wasm paths that return one
value on success. For `append` and `member`, this lets the compiler remove a
trivial binding while retaining the entire call.

```racket
(lambda (xs) (let ([result (append xs '(end))]) result))
;; Simplifies to (lambda (xs) (append xs '(end))).

(lambda (needle xs) (let ([result (member needle xs)]) result))
;; Simplifies to (lambda (needle xs) (member needle xs)).
```

Comparison mode for arity and folds requires exact agreement. For the eight
result-count refinements it accepts a proof where the legacy lookup reported
unknown and continues to return the legacy answer in comparison mode.

## Comparison call arities, results and folds

The first comparison batch adopts 49 decisions. All twelve entries supply arity,
one normal result, and a boolean result. Nine also supply existing constant
folds, and four supply an existing same-expression fold.

| Primitives | Required arguments | Constant folds | Same-expression folds |
| --- | --- | --- | --- |
| `boolean=?`, `symbol=?` | Exactly two booleans or two symbols, respectively | Yes | Yes |
| `char=?` | One or more characters | | Yes |
| `string=?` | One or more strings | Yes | Yes |
| `bytes=?`, `string-ci=?` | One or more byte strings or strings, respectively | | |
| `=` | One or more numbers | Yes | |
| `<`, `<=`, `>`, `>=` | One or more reals | Yes | |
| `zero?` | Exactly one number | Yes | |

Arity comparison requires exact agreement. The single-result adapter accepts
the four previously unknown proofs for `boolean=?`, `string=?`, `symbol=?`
and `string-ci=?`. Each boolean-result proof refines a previously unknown
answer. For example, the single-result proof replaces
`(let ([result (string=? x y)]) result)` with `(string=? x y)`, keeping the
call and its argument checks.

The constant-fold adapter verifies core ownership, lowering and signature,
then asks the existing host evaluator for a result. Failing evaluations
leave the call in the program. The four `same-typed-operands` rules require
binding-aware expression equality, repeatability, and a proof of the required
operand type. The simplifier retains ordered, single-value evaluation of the
operands. Numeric comparisons have no such same-expression rule. For example,
`(= +nan.0 +nan.0)` returns `#f`. Comparison mode requires exact agreement
for evaluator permission, fold outcomes and the four existing partial rules.

The migrated variadic comparisons keep a false result and continue checking
the types of later arguments. Both `(string=? "a" "b" 42)` and
`(< 2 1 'bad)` now raise a contract exception in direct and first-class calls.
Direct unary calls to `bytes=?`, `bytes<?`, and `bytes>?` use the same
runtime check as first-class calls. A single byte string yields `#t` after
the operand is evaluated and checked.

## Collection arities, results and quoted accessors

The collection batch adopts 48 decisions. Twenty entries describe arity and one
normal result for box, vector, string and byte-string operations.
`vector-empty?` also supplies a boolean-result proof. It joins `unbox` as one
of two names for which the legacy lookup reported an unknown result count.

| Family | Entries |
| --- | --- |
| Boxes | `unbox`, `set-box!` |
| Vectors | `vector-length`, `vector-empty?`, `vector-set!`, `vector-fill!`, `vector-copy`, `vector-copy!` |
| Strings | `string-length`, `string-set!`, `string-fill!`, `substring`, `string-copy!` |
| Byte strings | `bytes-length`, `bytes-ref`, `bytes-set!`, `bytes-fill!`, `bytes-copy`, `bytes-copy!`, `subbytes` |

Arity comparison requires exact agreement, including the optional forms of
six operations. Direct calls keep their existing `$missing` padding. First-class
calls use the runtime's optional-arity dispatch. `subbytes` now declares
`$Prim23`, while `vector-copy!` and `bytes-copy!` declare `$Prim35`, matching
the signatures that dispatch checks. First-class `string-set!` and `bytes-set!`
use `$Prim3`. The runtime still validates the source and destination ranges,
handles overlap, and checks destination mutability.

The `literal-accessor` rewrite permission selects seven existing rules.
`vector-length`, `vector-empty?`, `string-length`, and `bytes-length` inspect
a quoted collection. `vector-ref`, `string-ref`, and `bytes-ref` also require
an in-range quoted exact nonnegative index. Comparison mode checks both the
reviewed permission and the legacy answer for each rule and requires them to
agree. The regression compares the resulting intermediate code across all three
modes.
For example, `(vector-ref '#(#f) 0)` folds to `#f`, and `(bytes-ref #"a" 1)`
still reaches the runtime bounds check. Constructor-based accessor rules use
their existing adapter and operand-evaluation policy.

## Composed pair selectors and quoted pair and list accessors

The pair-selector batch adopts 21 arities, 21 single-result proofs, and 10
existing literal-fold permissions.

| Decisions | Core primitives |
| --- | --- |
| Unary arity and one normal result for the remaining three-step selectors | `caaar`, `caadr`, `cadar`, `cdaar`, `cdadr`, `cddar` |
| Unary arity and one normal result for the remaining four-step selectors | `caaaar`, `caaadr`, `caadar`, `caaddr`, `cadaar`, `cadadr`, `caddar`, `cdaaar`, `cdaadr`, `cdadar`, `cdaddr`, `cddaar`, `cddadr`, `cdddar`, `cddddr` |
| Literal fold permission | `car`, `cdr`, `caar`, `cdar`, `cadr`, `caddr`, `cadddr`, `cddr`, `cdddr`, `list-ref` |

Both arity and single-result lookups agree with the independent legacy lookup
for all 21 selectors. Each declaration describes the first pair and the single
value returned on success. The runtime still checks each link of the access path.
Direct and first-class calls keep their existing calling conventions.

The literal permission selects the existing evaluator. It checks each required
pair, and the indexed element rules also check for a proper quoted list and a
valid index. For example, `(cddr '(a b . z))` folds to `'z` and
`(list-ref '(a #f c) 1)` folds to `#f`. The latter evaluator leaves
`(list-ref '(a b . z) 1)` for the runtime, which returns `'b`. An invalid
`(caar '(a))` still raises at runtime. Constructor rewrites keep their
existing checks and operand evaluation. `list-tail` and the 21 additional
selectors retain their existing handling of literal operands.

## Ordered character, string and byte-string comparisons

The ordered-comparison batch adopts 49 decisions. All fifteen entries supply
arity, one normal result, and a boolean result. The four string ordering
entries also supply existing constant-fold permissions.

| Operands | Core primitives |
| --- | --- |
| Characters | `char<?`, `char<=?`, `char>?`, `char>=?`, `char-ci=?`, `char-ci<?`, `char-ci<=?`, `char-ci>?`, `char-ci>=?` |
| Strings | `string<?`, `string<=?`, `string>?`, `string>=?` |
| Byte strings | `bytes<?`, `bytes>?` |

Each takes one or more operands. The fifteen arities and eleven single-result
proofs agree with the independent legacy lookups. The four string ordering
proofs replace unknown result counts, and all fifteen boolean-result proofs
refine previously unknown answers. For example, the simplifier forwards
`(let ([result (string<? x y)]) result)` to `(string<? x y)`, keeping the call
and its argument checks.

The character helpers compare adjacent operands across the chain. The
case-insensitive character helpers and case-sensitive string ordering helpers
keep a false result and continue checking the types of remaining operands. A valid unary
comparison still returns true. The four folded string comparisons use the
existing portable evaluators. A folded false value is a successful fold, and
a declined fold retains the original call and its contract checks.

## Mutability and hash predicates

The batch adopts 57 decisions. Each of the sixteen predicates supplies an
arity, a single-result proof, and a boolean-result proof. Nine also supply
an existing quoted-literal fold permission.

| Argument | Core predicates |
| --- | --- |
| Any value | `immutable?`, `mutable-box?`, `immutable-box?`, `mutable-vector?`, `immutable-vector?`, `mutable-string?`, `immutable-string?`, `mutable-bytes?`, `immutable-bytes?`, `mutable-hash?`, `immutable-hash?`, `hash?` |
| A hash table | `hash-eq?`, `hash-eqv?`, `hash-equal?`, `hash-equal-always?` |

All sixteen take one argument and return one boolean on normal return. The
four hash-kind predicates still check their argument and raise a contract
error on a non-hash. The result proofs preserve operand evaluation, including
the argument check in `(begin (hash-eq? #f) 'done)`.

The `literal-predicate` permission selects the existing literal rules for
`immutable?` and the box, vector, string, and byte-string mutability
predicates. The evaluator distinguishes a false result from a refused fold.
For example, `(mutable-box? '#&1)` folds to `#f`, and
`(immutable? (quote-syntax "x"))` stays a call. Constructor rewrites follow
their existing permission and evaluation rules. In particular,
`(immutable? (make-string -1))` retains the call that checks the length
and raises.

## Hash construction, mutation, and lookup

The batch adopts 48 decisions through the existing adapters.

| Core operations | Adopted facts |
| --- | --- |
| `hash`, `hasheq`, `hasheqv`, `hashalw` | Four variadic arities and four single results |
| The eight mutable and immutable association-list constructors | Eight optional arities and eight single results |
| `hash-count`, `hash-copy`, `hash-empty?`, `hash-has-key?`, and the functional and mutating forms of `hash-set`, `hash-remove`, and `hash-clear` | Ten fixed arities, ten single results, and two boolean results |
| `hash-ref`, `hash-ref-key` | Two optional arities |

The variadic constructors have arity `(arity-at-least 0)`. The signature's
`even-key-value-count` condition describes the runtime check on the alternating
keys and values. An odd call evaluates its operands in order, then raises a
contract error. An association-list constructor accepts zero or one argument
and checks that a supplied list is proper and contains only pairs.

`hash-empty?` and `hash-has-key?` return a boolean on normal return. A
mutating operation such as `hash-set!` returns one void value. The proofs
describe result counts and types. Each call still performs its table and key
checks, allocation, mutation, and any key comparison hooks it needs.

Both lookups accept two or three arguments. The three-argument signature
records an unknown result count because a missing-key thunk can return any
number of values. A `call-with-values` consumer receives those values and a
single-value binding raises when the thunk returns zero or two values.

## Unicode classification, graphemes, and UTF-8 lengths

The batch adopts 49 decisions through the existing adapters.

| Core operations | Adopted facts |
| --- | --- |
| Twelve unary character classification predicates | Twelve arities, twelve single results, and twelve boolean results |
| `char-general-category`, `char-grapheme-break-property`, `char-utf-8-length` | Three arities and three single results |
| `string-grapheme-span`, `string-utf-8-length`, `bytes-utf-8-length` | Three optional arities and three single results |
| `char-grapheme-step` | One arity |

Character queries retain their character argument check. The length and span
operations retain their slice bounds checks. `bytes-utf-8-length` can return a
character count or one `#f` when the selected bytes are invalid UTF-8. Its
optional replacement character defaults to `#f`.

`char-grapheme-step` normally produces a boolean and a fixnum state. The
declaration records both results, and the compiler uses its arity of two.
The state starts at zero and is fed back to the same runtime. A single-value
binding around the call still raises. The target runtime computes Unicode
properties and grapheme boundaries for these calls.

## Numeric predicate arities and results

The batch adopts 57 decisions for 19 predicates through the arity, single-result,
and boolean-result adapters. Each returns one boolean on normal return.

| Core operations | Argument shape |
| --- | --- |
| `complex?`, `flonum?`, `double-flonum?`, `single-flonum?`, `fixnum-for-every-system?`, `fxzero?`, `byte?` | One value of any type |
| `exact-nonnegative-integer?`, `exact-positive-integer?`, `positive-integer?`, `negative-integer?`, `nonpositive-integer?`, `nonnegative-integer?`, `natural?` | One value of any type |
| `positive?`, `negative?` | One real number |
| `even?`, `odd?` | One integer, including a finite integral flonum |
| `single-flonum-available?` | No arguments |

The compiler still checks the arity, operands, and binding ownership before
using an expression proof. Explicit constant-fold policies cover `complex?`
and `flonum?` for any value, `exact?` and `inexact?` for numbers, and
`positive?` and `negative?` for reals. The call `(positive? +nan.0)` folds
to `#f`. The call `(positive? 1+2i)` retains its runtime contract error.

The Wasm runtime checks flonum parity by halving a finite integral input and
testing whether the half is integral. Halving is exact for these inputs and
works across the binary64 integer range. The existing fixnum and bignum paths
use their low bits, and the parity procedures still raise on noninteger inputs.

## Division, roots, rounding, and bit operations

The batch adopts 47 decisions for 24 operations through the arity, single-result,
and boolean-result adapters.

| Core operations | Adopted facts |
| --- | --- |
| `quotient`, `remainder`, `modulo`, `gcd`, `lcm` | Five arities and five single-result proofs |
| `integer-sqrt` | One arity and one single-result proof |
| `quotient/remainder`, `integer-sqrt/remainder` | Two arities |
| `round`, `floor`, `ceiling`, `truncate`, their four `exact-` variants, `numerator`, `denominator` | Ten arities and ten single-result proofs |
| `bitwise-not`, `bitwise-bit-set?`, `bitwise-first-bit-set`, `bitwise-bit-field`, `arithmetic-shift`, `integer-length` | Six arities, six single-result proofs, and one boolean-result proof for `bitwise-bit-set?` |

Both paired operations declare two normal results. The simplifier keeps their
single-value binding checks. Single-result proofs concern normal returns,
and the calls keep their argument checks and exceptional behavior.

The exact quotient of the smallest target fixnum and `-1` is a bignum. Both
division entry points now produce that bignum. The root of a negative integer
uses the root of its magnitude as the imaginary component. For a negative
exact integer, the remainder is the negated remainder of the magnitude. For
a negative integral flonum, the remainder retains its negative imaginary
zero as in Racket.

## Exactness, conversion, complex numbers, and elementary math

The batch adopts 57 decisions for 26 operations through the same three adapters.

| Core operations | Adopted facts |
| --- | --- |
| `exact?`, `inexact?`, `inexact-real?`, `nan?`, `infinite?` | Five arities, five single-result proofs, and five boolean-result proofs |
| `exact->inexact`, `inexact->exact`, `real->double-flonum`, `rationalize` | Four arities and four single-result proofs |
| `make-rectangular`, `make-polar`, `real-part`, `imag-part`, `magnitude`, `angle`, `conjugate` | Seven arities and seven single-result proofs |
| `sqrt`, `expt`, `exp`, `log`, `sin`, `cos`, `tan`, `asin`, `acos`, `atan` | Ten arities and ten single-result proofs |

Both `log` and `atan` have two signatures. Unary `atan` accepts a number.
The quadrant form takes two reals. An exact zero y coordinate on the positive
axis gives exact zero, and two exact zeros raise a divide-by-zero exception.
The inexact calculation retains the signs of zero coordinates.

`exact?` and `inexact?` require a number, `nan?` and `infinite?` require
a real, and `inexact-real?` accepts any value and recognizes NaNs and
infinities as inexact reals. The five boolean facts describe normal returns.
The normal-return proofs retain argument evaluation and contract checks.

## Checked fixnum operations and bounds

The batch adopts 53 decisions for 24 operations through the same three adapters.

| Core operations | Adopted facts |
| --- | --- |
| `fx+`, `fx-`, `fx*`, `fxabs`, `fxquotient`, `fxremainder`, `fxmodulo` | Seven arities and seven single-result proofs |
| `fx=`, `fx<`, `fx<=`, `fx>`, `fx>=`, `fxmin`, `fxmax` | Seven arities, seven single-result proofs, and five boolean-result proofs for the comparisons |
| `fxand`, `fxior`, `fxxor`, `fxnot`, `fxlshift`, `fxrshift` | Six arities and six single-result proofs |
| `fx->fl`, `fl->fx`, `most-positive-fixnum`, `most-negative-fixnum` | Four arities and four single-result proofs |

Two-argument calls use checked binary helpers. Variadic calls evaluate their
operands from left to right before the runtime combines them. Subtraction
combines from the first operand left to right and negates a sole operand.
Comparisons validate later operands after an earlier pair compares false.

The WebRacket target uses signed 30-bit fixnums. The bound queries return
`-536870912` and `536870911`. Checked shift counts range from 0 through 29.
Left shift, absolute value, and quotient raise a non-fixnum-result exception
when the result falls outside the target range. The fixes apply to ordinary and
first-class calls. The normal-result proofs allow forwarding both bound
queries through a single-value binding. Each call retains its operand,
contract, and overflow checks.

## Checked scalar flonum operations

The batch adopts 65 decisions for 30 scalar operations.

| Core operations | Adopted facts |
| --- | --- |
| `fl+`, `fl-`, `fl*`, `fl/`, `flabs` | Five arities and five single-result proofs |
| `fl=`, `fl<`, `fl<=`, `fl>`, `fl>=`, `flmin`, `flmax` | Seven arities, seven single-result proofs, and five boolean-result proofs for the comparisons |
| Rounding, `flsingle`, and elementary math through `flexpt` | Fifteen arities and fifteen single-result proofs |
| `->fl`, `fl->exact-integer`, `flbit-field` | Three arities and three single-result proofs |

Two-argument arithmetic and comparison calls use checked binary helpers.
Variadic arithmetic combines evaluated operands from left to right with one
binary64 rounding per operation. Unary negation changes the sign bit, including
on zero. Comparisons check later operands after an earlier pair compares false.
`flmin` and `flmax` propagate NaN and select the later operand when two
values compare equal, including the two signs of zero.

`->fl` accepts exact integers. `fl->exact-integer` accepts finite integral
flonums and may produce a bignum. `flbit-field` produces an unsigned exact
integer for a range within the 64-bit representation. The result proofs apply
after a successful call, including calls whose exact result exceeds the
target fixnum range.

## Text conversion and identifier operations

The batch adopts 44 decisions for 20 core operations.

| Core operations | Adopted facts |
| --- | --- |
| `string->list`, `list->string`, `bytes->list`, `list->bytes`, `bytes-append`, `bytes-append*`, `string-append*` | Seven arities and seven single-result proofs |
| `string->bytes/utf-8`, `string->bytes/locale`, `bytes->string/utf-8`, `bytes->string/latin-1` | Four optional arities and four single-result proofs |
| `symbol->string`, `string->uninterned-symbol`, `symbol-interned?`, `symbol-unreadable?`, `symbol<?`, `gensym`, `keyword->string`, `string->keyword`, `keyword<?` | Nine arities, nine single-result proofs, and four boolean-result proofs |

Encoding and decoding accept one through four arguments. The replacement
defaults to `#f`. Start defaults to zero and the exclusive end defaults to
the input length. Direct and first-class UTF-8 encoders use the same omitted
argument marker and validate supplied indices and replacement bytes.
Public conversions return mutable results. The runtime's internal UTF-8
decoder still builds immutable strings for uses such as reading FASL
literals. Locale encoding in WebRacket uses UTF-8.

The starred concatenators accept zero or more leading strings or byte
strings and a required final list of elements of the same kind. The
`racket/string` provider splices that list into the call. WebRacket reuses
immutable empty sequences on the empty concatenation paths.

`symbol<?` and `keyword<?` validate every operand, including after a pair
compares false. Keyword interning and uninterned symbol creation retain an
immutable copy of a mutable name. `gensym` retains its distinct identity
on each call. The adopted facts describe arity and normal returns. Each call
continues to perform its runtime checks and effects.

## Core port operations

The port batch adopts 59 decisions for 26 primitives.

| Operations | Adopted facts |
| --- | --- |
| `port?`, `input-port?`, `output-port?`, `string-port?`, `port-closed?`, `port-counts-lines?`, `byte-ready?`, `char-ready?` | Eight arities, eight single-result proofs, eight boolean-result proofs |
| In-memory port constructors, `get-output-bytes`, `get-output-string`, `close-input-port`, `close-output-port` | Eight arities and eight single-result proofs |
| `current-input-port`, `current-error-port`, `port-count-lines!`, `port-next-location` | Four arities and three single-result proofs |
| `read-byte`, `read-char`, `peek-byte`, `peek-char`, `write-byte`, `write-char` | Six arities and six single-result proofs |

`port-next-location` returns the line, column and position as three values.
The arity adapter consumes its argument count. On a line-counted input string
port, reading one multibyte character advances the reported position by one.

Readiness is true at EOF on open in-memory ports. An omitted port uses the active
`current-input-port`. Invalid arguments and closed native input ports raise.
`get-output-bytes` returns a mutable snapshot. Its optional slice and reset
arguments operate on the written prefix of the port.

These declarations supply normal-return facts. Argument checks, parameter
lookup, mutation, and custom port callbacks remain part of the call.

## Bulk port I/O and capabilities

The batch adopts 54 decisions for 24 operations.

| Operations | Adopted facts |
| --- | --- |
| `read-bytes`, `read-string`, their `!` variants, `read-bytes-avail!`, `read-bytes-avail!*` | Six arities and six single results |
| `peek-bytes`, `peek-string`, their `!` variants, `peek-bytes-avail!`, `peek-bytes-avail!*` | Six arities and six single results |
| `read-line`, `read-bytes-line` | Two arities and two single results |
| `write-bytes`, `write-string`, `newline`, `flush-output` | Four arities and four single results |
| `progress-evt?`, `port-provides-progress-evts?`, `port-writes-atomic?`, `port-writes-special?`, `file-stream-port?`, `terminal-port?` | Six arities, six single results, and six boolean results |

The avail peek procedures accept two through six arguments. Their Wasm
entry points receive the required buffer and a list of the remaining
arguments. A progress argument is supported when it is `#f`.

`read-bytes-line` returns the input bytes up to the selected line separator.
The host languages export Racket's raw-byte primitive, and the staged byte-line
sequence delegates to it. `peek-string` and `peek-string!` measure their skip
in bytes and their result lengths in characters. Malformed input at the peek
position produces a replacement character for one byte. A nonempty bulk
peek checks for a closed port before reading bytes or updating the destination.

The signature of `write-bytes` records one successful result. Its in-memory
path returns a byte count and a custom writer supplies one checked value.
The capability predicates supply boolean results while retaining their
current port and event behavior.

## Lexical path operations

The path batch adopts 65 decisions across 29 core bindings.

| Group | Adopted facts |
| --- | --- |
| Path predicates, including `path-has-extension?` | Eight arities, eight single results, eight boolean results |
| Path and path-element conversions, including `path-convention-type` | Nine arities and nine single results |
| Path composition and decomposition, including `path-only` | Seven arities and six single results |
| Extension and suffix accessors and constructors | Five arities and five single results |

`split-path` takes one argument and returns three values. Its arity is used by
the compiler, and a single-value binding still raises an arity exception.
`path->bytes` supplies a fresh mutable copy, which keeps the path independent
of mutations to that copy. The string conversions also return mutable strings,
using the path or element replacement character on invalid UTF-8.
First-class `bytes->path-element` uses the same
one-through-three argument range and defaults as a direct call.

The runtime uses lexical roots to distinguish absolute and complete paths under
the Windows convention. Splitting and exploding a path retain its drive or UNC
root. Extension queries inspect the last component when the path ends in a
separator. `cleanse-path` reuses a path when cleansing leaves its bytes intact.
The declarations supply result facts for these calls while retaining runtime
validation and allocation.

## Immutable treelist operations

The treelist batch adopts 72 decisions across 35 core bindings.

| Group | Adopted facts |
| --- | --- |
| Constructors, structural operations, predicates, and conversions | 28 arities, 27 single-result proofs, two boolean-result proofs |
| Sorting, mapping, traversal, filtering, and searches | Seven arities, seven single-result proofs, one boolean-result proof |

`treelist-split-at` returns two treelists. The compiler uses its argument
arity and retains the result-count check at a single-value binding. The
boolean proofs cover `treelist?`, `treelist-empty?`, and `treelist-member?`.
The host WebRacket façade and both Wasm runtimes accept one- and two-argument
`make-treelist` calls, with `#f` as the default fill.

Callback operations validate positional arity even on empty input. Mapping,
filtering, searching, and sorting check that each callback invocation returns
one value. `treelist-for-each` ignores callback results and returns one void
value. The metadata keeps effects, allocation, exceptions, and termination
conservative. WebRacket's `treelist-sort` signature covers its positional form.

## Ordinary vector operations

The vector batch adopts 49 decisions across 26 core bindings.

| Group | Adopted facts |
| --- | --- |
| Indexed operations, conversions, slices, copies, and fixed-comparator searches | 17 arities and 14 single-result proofs |
| Construction, mapping, counting, filtering, scoring, and custom-comparator search | Nine arities and nine single-result proofs |

`vector-split-at` and `vector-split-at-right` return two vectors.
`vector-split-at-right` returns the prefix first and the requested suffix
second. The native vector provider uses the runtime copy helper for slices.
`vector->values` returns as many values as the selected slice contains.
These three entries supply argument arities. Single-value bindings still
check the number of values they receive.

Mapping and counting require the callback to accept one argument per
input vector, including when the vectors are empty. Value-consuming
callbacks must return one value per invocation. `vector-map` reads the
original vectors and writes a new vector. `vector-map!` returns the
destination vector after mutation. `vector-member` stops at the first
non-`#f` comparator result and returns the matching index. These result
facts keep callback effects and exceptional behavior conservative.

## Equality and hash traversal

This batch adopts 56 decisions across 26 core bindings.

| Group | Adopted facts |
| --- | --- |
| Equality predicates, hash codes, iterators, and collection queries | 18 arities, 17 single-result proofs, five boolean-result proofs |
| Hash lookup with insertion, updates, traversal, and filtering | Eight arities and eight single-result proofs |

The compiler uses the arity of `hash-iterate-key+value` and keeps the
result-count check at single-value bindings. The iterator returns two
values for a valid position and two copies of the fallback for an
invalid position with a fallback. `hash->list` accepts its optional
second argument through both direct and first-class calls.

`hash-map`, the three hash filters, hash updates, and insertion on a
`hash-ref!` miss check callback results before using them or storing them
in a table. `hash-for-each` ignores callback results. The boolean proof
for `hash-keys-subset?` retains validation of both table arguments and
requires the same key comparison. The compiler uses these declarations
for argument counts and normal result proofs. Effects, constant folding,
elimination, and repeatability keep their existing rules.

## Base, contract, and reader exceptions

The exception batch adopts 85 decisions across 37 core bindings.

| Group | Adopted facts |
| --- | --- |
| Base and contract exception constructors, `make-exn` aliases, predicates, and accessors | 27 arities, 27 single-result proofs, eight boolean-result proofs |
| Reader exception constructors, aliases, predicates, and source-location access | Ten arities, ten single-result proofs, three boolean-result proofs |

These public constructors require a continuation mark set and store an
immutable snapshot of the message. Reader-error helpers pass a captured
mark set, and reader constructors still check their source-location lists.
Constructors return an exception, predicate results are booleans, and
accessors each return one value with conservative field types. The
declarations keep argument checks, allocation, and exceptional behavior
conservative.

## Filesystem, network, syntax, and other failure exceptions

The remaining `exn:fail` batch adopts 101 decisions across 44 core
bindings. It covers the public constructors and their `make-` aliases,
subtype predicates, and five field accessors.

| Group | Arity | Single result | Boolean result |
| --- | ---: | ---: | ---: |
| Out-of-memory, unsupported, and user | 9 | 9 | 3 |
| Filesystem and network | 24 | 24 | 7 |
| Syntax | 11 | 11 | 3 |

The constructors validate continuation marks and retain immutable
messages. The errno constructors keep checking the integer and domain
of their pairs. The syntax constructors keep checking their lists of
syntax objects. Both missing-module families accept arbitrary values
in the path field, as in Racket 9.3.0.2. The compiler registers the
filesystem missing-module alias, predicate, and accessor as core bindings.

The adapters use these declarations for argument counts and normal
result proofs. The declarations keep effects, allocation, and exceptional
behavior conservative.

## Source locations and runtime syntax objects

The batch adopts 52 decisions across 24 core bindings.

| Group | Arity | Single result | Boolean result |
| --- | ---: | ---: | ---: |
| Source-location constructors, predicates, accessors, and formatting | 9 | 9 | 1 |
| Runtime syntax construction, inspection, and conversion | 6 | 6 | 2 |
| Syntax and exception source-location queries | 9 | 9 | 1 |

`srcloc->string` returns `#f` when the source is missing. It formats a
complete line and column when present and falls back to the position.
`datum->syntax` takes lexical scopes from its context. Its optional
source location and properties default independently, and mutable string
and byte-string leaves are copied into immutable values. The result
preserves proper list spines, dotted tails, and existing syntax values.

The compiler uses the new declarations for arity and normal result
proofs. For example, `syntax->list` and `srcloc->string` can return `#f`
as their single result. Boolean-result proofs apply only to the four
predicates. The descriptors keep effects, allocation, and exceptional
behavior conservative.

## Structure types, properties, and prefab operations

The batch adopts 45 decisions across 18 core bindings.

| Group | Arity | Single result | Boolean result |
| --- | ---: | ---: | ---: |
| Prefab construction and key queries | 4 | 4 | 1 |
| Structure-type and field factories, descriptor and procedure predicates | 10 | 9 | 7 |
| Structure-type property factory and predicates | 4 | 3 | 3 |

The declarations describe every accepted positional width. A normal call to
`make-struct-type` returns a descriptor and four procedures. A normal call to
`make-struct-type-property` returns a descriptor, a predicate, and an accessor.
The single-result adapter uses only the 16 one-valued calls. A property's
accessor can invoke its optional fallback, which can return multiple values.

First-class factory calls use Wasm entry points that check the public arity
and fill omitted slots. `make-struct-type` defaults its property list to the
empty list. `make-struct-type-property` defaults its super-property list to the
empty list and its realm to `'racket`. These arguments reject an explicit `#f`.
The one-argument property procedure predicate uses its optional descriptor's
`#f` behavior. Generated constructors, predicates, and specialized field
accessors carry their procedure types so the corresponding predicates recognize
them.

The metadata gives the simplifier result-count and boolean proofs for verified
core bindings. Allocation, property guards, and exceptional behavior use
conservative descriptions.

## Procedures and positional arity

The batch adopts 45 decisions across 20 core bindings.

| Group | Arity | Single result | Boolean result |
| --- | ---: | ---: | ---: |
| Arity objects and procedure-kind predicates | 8 | 8 | 5 |
| Arity queries and reduction | 5 | 5 | 1 |
| Application and wrappers | 7 | 6 | 0 |

Core `apply` requires a procedure and a trailing list, with optional
positional arguments between them. The callee determines how many values
the application returns. Core `compose` and `compose1` each return one
procedure. Calls to the returned procedure follow the composed procedures'
arity and result-count rules. Core and provider bindings retain their
individual identities.

`procedure-arity-mask` uses exact integers, including negative masks for
arities with an at-least suffix. Arity reduction compares the accepted
counts and suffix bounds directly. Renaming and reducing a procedure use a
wrapper that forwards calls and checks its exposed positional arity.
Applicable structures derive that arity from their target procedure. A
method's implicit receiver is excluded from the caller's arity.

These declarations supply positional arity, normal-result counts, and
boolean results. They leave allocating behavior conservative and record
that `apply` invokes its procedure argument.

## Dates and clocks

The batch adopts 53 decisions across 25 core bindings.

| Group | Arity | Single result | Boolean result |
| --- | ---: | ---: | ---: |
| Date constructors, predicates, and fields | 18 | 18 | 3 |
| Clocks | 5 | 5 | 0 |
| `seconds->date` and `current-date` | 2 | 2 | 0 |

`date` and `make-date` accept exactly ten arguments. Their `date*`
counterparts accept exactly twelve. The Wasm entries receive an argument
array in both direct and first-class calls. The date field accessors accept
both date record types. The two extended accessors require a `date*`.

`current-seconds` returns a full exact Unix timestamp, including when it
exceeds the target fixnum range. `seconds->date` divides its input into
whole seconds and a fractional nanosecond field before consulting the host
calendar. The local year-day counts calendar days across daylight-saving
transitions. The host still supplies the local timezone offset and DST flag.

The clock and conversion declarations retain an external read effect.
WebRacket's process clock continues to approximate elapsed time using the
wall clock, and the GC clock returns zero. The normal-result proofs permit
removing a redundant single-value check while preserving the original call
and its argument checks.

## Reader, printer, diagnostic, and loader parameters

The batch adopts 64 decisions across 32 core boolean settings.

| Group | Arity | Single result |
| --- | ---: | ---: |
| Printer flags | 11 | 11 |
| Reader flags | 18 | 18 |
| Diagnostic and loader flags | 3 | 3 |

Each getter takes zero arguments and reads a boolean from the active
parameterization or its global cell. Each setter takes one value, stores its
Racket truth value, and returns void. Only `#f` is false. Scoped bindings use
the same coercion as direct setters.

The runtime recognizes these parameter procedures by identity using the shared
policy parameter definitions. The compiled reader can supply its own bindings
for some of the same public names. Those bindings use the reader provider's
state. The compiler adopts positional arity and normal-result count for verified
core calls. Getter and setter signatures describe their distinct result types
and parameter effects.

## Typed parameters and parameterizations

| Group | Arity | Single result | Boolean result |
| --- | ---: | ---: | ---: |
| Reader, printer, and diagnostic settings | 9 | 9 | 0 |
| Compiler and environment settings | 8 | 8 | 0 |
| Runtime context settings | 4 | 4 | 0 |
| Capturing, recognizing, and installing parameterizations | 4 | 3 | 2 |

A getter reads the visible binding. A setter validates and, for paths,
normalizes its value, updates the nearest binding or the global default,
and returns void. A scoped binding applies the same guard before
installing the parameterization. These guards cover callback arities,
printing width bounds, and the complete path required by
`current-load-relative-directory`.

The core `current-readtable` accepts `#f`. The reader provider has its
own binding and follows its own runtime behavior. The virtual directory
and compiler target settings describe WebRacket state. The target-machine
parameter accepts symbols and `#f`, and the initial target is
`'webracket`.

`current-parameterization` has arity zero and one result.
`parameter?` and `parameterization?` have arity one and return a
boolean. `call-with-parameterization` contributes arity two and its
result count is unknown because the thunk can return any number of
values. The declarations preserve the parameter reads, writes,
validation, and callback invocations.

## Random generators, thread state, custodians, and logging

| Group | Arity | Single result | Boolean result |
| --- | ---: | ---: | ---: |
| Pseudo-random generators and draws | 5 | 5 | 1 |
| Thread groups and cells | 6 | 6 | 2 |
| Custodians, custodian boxes, and security guards | 9 | 9 | 4 |
| Loggers and receivers | 8 | 8 | 3 |

These 66 decisions provide positional arities and normal-result proofs for
28 core bindings. Random draws update the explicit or current generator.
The three-argument `random` uses both integer bounds and the supplied
generator. WebRacket retains its generator algorithm and target fixnum
bounds. The module wrapper for `flrandom` forwards a checked generator
through the same Wasm state update as a direct call. The WebRacket
primitive accepts zero or one argument. The distinct procedure imported
from `racket/flonum` requires one argument.

Thread cells use the optional-argument Wasm entry for both direct and
first-class calls. Reads observe writes to the cell, and a custodian box
returns false after its custodian shuts down. Guard construction validates
the hook arities and stores the hooks. These facts cover the single-threaded
runtime's cell and resource records.

The inert logger validates the supported call shapes and returns void from
`log-message`. Its three- through six-argument calls use a rest list in
Wasm. The first-class dispatcher checks the same finite range, and the
message check accounts for an optional explicit topic, including false.

## Channels, semaphores, events, and will executors

| Group | Arity | Single result | Boolean result |
| --- | ---: | ---: | ---: |
| Channels | 7 | 7 | 2 |
| Semaphores | 7 | 6 | 3 |
| Events and synchronization | 5 | 3 | 2 |
| Will executors | 5 | 3 | 1 |

These 51 decisions describe the single-threaded WebRacket runtime.
A channel holds one pending value. Semaphores use bounded counters, and
peek events observe readiness without consuming the counter. Will
executors retain registrations and poll immediately.

`sync` accepts zero or more events. `sync/timeout` accepts a timeout
argument followed by zero or more events. They validate all candidates
before polling in argument order. A ready event can yield `#f`. A poll
with no ready event returns `#f` or calls the supplied timeout procedure
once. Numeric timeouts make a single immediate poll.

Calls to `sync`, `sync/timeout`, and `call-with-semaphore` can forward
zero, one, or multiple callback results. The will execution declarations
also leave their result counts unknown. The compiler uses these entries
for positional arities and the reviewed normal-result proofs.
