# Review of the primitive semantics entries

This review covers the metadata in
[`primitive-semantics.rkt`](../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt).
The compiler uses 1,443 positional arities, 913 single-result proofs, 235
boolean-result proofs, 12 character, string and symbol result proofs,
12 arithmetic result proofs,
69 constant-fold policies, 21 arithmetic partial folds, four typed comparison
partial folds, 17 quoted accessor folds, nine quoted predicate folds, 40 unused-call permissions,
40 fixed result counts, and the call-specific result count and unary identity rules for `values`,
53 comparison-repeatability decisions, and the mutable normal result
of `make-vector`, including three predicates of that result, and the existing
`box?`, `mutable-box?`, `immutable-box?` and `immutable?` facts around core `box` and `box-immutable`,
plus the existing `vector?`, `mutable-vector?`, `immutable-vector?` and `immutable?`
facts around core `vector`. It also uses normal result facts for 22 existing
predicates of string, bytes and immutable vector constructors and conversions,
plus twelve call-specific predicate proofs for pair and list constructors and
thirteen direct list-call folds.
All uses go through restricted adapters.
The [schema guide](primitive-semantics.md) describes the notation, migrations and
command for reproducing this review's checks.

## Evidence and scope

There are three kinds of evidence, which must not be conflated:

- Runtime observations check values, result counts, exception categories,
  input mutation, callbacks, parameterization, and object identity on finite
  examples. They can disprove a declaration, but cannot prove the absence of all
  effects or establish termination for every input.
- Source review follows successful paths through the actual runtime helpers,
  including support helpers. It accounts for temporary allocation and separates
  validation/error paths from behavior after valid inputs are established.
- Comparison with the old compiler tables detects disagreements and differences
  in precision. The old tables are not an independent semantic oracle.

The review assumes well-formed runtime values and internal argument bundles,
with allocation/procedure debugging disabled. It does not certify FFI-created
malformed values, asynchronous interruption, allocation exhaustion, Wasm engine
traps, or the costs of argument evaluation and call-site ABI packaging.
Fields that need further review remain `unknown`. A `never` fold setting grants
no permission; it does not assert that every conceivable rewrite is impossible.

## Entry-by-entry source review

Runtime paths below are relative to
[`compiler/runtime-wasm/core`](../pkgs/webracket-lib/compiler/runtime-wasm/core).
The test receipt also contains an inventory of reachable direct-call helpers,
unresolved external calls and indirect-call sites. That inventory includes error
handling; it is not an automatic proof of a primitive's effects.

| Entry | Reviewed implementation and support | Evidence for declared facts | Remaining limits |
| --- | --- | --- | --- |
| `not` | `booleans.rkt`: `$not` | One comparison with the false immediate, two boolean result branches, no calls or allocation. Accepts any single value; normal execution terminates. The explicit `host-not` evaluator agrees across the input pool. | Arity/argument evaluation belongs to the calling convention. The reviewed folding protocol below applies only to admitted constants. |
| `fixnum?` | `fixnums.rkt`: `$fixnum?`; `compiler.rkt`: `wr-signed-fixnum?` | Checks the i31 representation and tag, returns a boolean without calls or allocation. Tests independently define the target interval as `[-2^29, 2^29-1]`, including adjacent bignums, inexact values and nonnumbers. | Host `fixnum?` has a different range and cannot replace the target evaluator. |
| `vector-ref` | `vectors.rkt`: `$vector-ref`, `$vector-ref/who`, `$vector-index/i32`; `bignums.rkt`: `$exact-nonnegative-integer->i32/saturating` | Checks vector type, exact nonnegative index and bounds before the array read. Valid paths return one existing element, allocate nothing and have no callbacks or loops. Changing an element between reads establishes the heap dependency. Integer representation reads are immutable. | Invalid inputs reach allocation/printing/exception helpers. Those effects cannot be removed merely from the valid-path allocation claim. |
| `make-vector` | `vectors.rkt`: `$vector-length/i32/who`, `$make-vector`, `$make-vector/checked`; integer converter above | Checks the target maximum `536870911`, supplies default fill `0`, then allocates an array and a mutable vector. Probes check zero/nonzero lengths, explicit fills, types and oversized requests. | `allocation may`, `raises may`, termination unknown. The finite tests do not allocate a near-limit vector or prove that every permitted length is feasible. |
| `box` | `boxes.rkt`: `$box` | `struct.new $Box` creates a fresh mutable object containing the supplied value. Two boxes remain distinct and mutating one leaves the other unchanged. No writes to previously existing state are needed. | Resource-related failure and termination remain unknown. Freshness does not permit sharing mutable constants. |
| `box-immutable` | `boxes.rkt`: `$box-immutable` | A unary `$Prim1` helper constructs `$Box` with its immutable flag set to `1`, retaining the supplied value without callbacks or writes to existing state. Observations check type, mutability, contents, rejected mutation, and arities. | The helper always returns a fresh immutable box on success. The initializer classifier preserves this allocation in source order. Resource failure and termination remain unknown. |
| `vector` | `vectors.rkt`: `$vector`; internal `$Args` and proper-list paths | Both paths determine the argument count, allocate a backing array, copy references in order, and construct `$Vector` with immutable field `0`. Empty vectors are mutable too. No callbacks or writes to existing objects occur on valid internal bundles. | The helper returns a fresh mutable vector on success. The initializer classifier preserves this allocation in source order. Resource failure and termination remain unknown. |
| `vector-immutable` | `vectors.rkt`: `$vector-immutable` | The two variadic argument paths copy references into a `$Vector` with immutable field `1`, including the empty case. | The existing `immutable?` fold keeps the operand evaluation policy. Allocation is `may`. |
| `vector->immutable-vector`, `bytes->immutable-bytes`, `string->immutable-string` | `vectors.rkt`, `bytes.rkt`, `strings.rkt`: corresponding type checks and array-copy helpers | Validate the input type and read its immutable flag. Return the original immutable input, or copy the backing storage into an immutable result. Tests observe identity, copy isolation and mutation rejection. | The complete conversions are evaluated. Allocation is `may` and the identity behavior precludes a freshness claim. |
| `string`, `bytes` | `strings.rkt`: `$string` and `$string-char->integer/i32`. `bytes.rkt`: `$bytes` and `$byte-value/i32/who` | Both support the internal array and rest-list paths, validate each character or byte, and construct a mutable result even when empty. | Variadic element checks and resource behavior belong to the retained constructor. |
| `make-string`, `make-bytes` | `strings.rkt`: `$string-length/i32/who`, `$make-string/checked`. `bytes.rkt`: `$bytes-length/i32/who`, `$byte-value/i32/who` | Exact nonnegative lengths are checked against `536870911`. The optional fill defaults to zero's character or byte representation. An explicit fill is checked even when the length is zero. | Allocation and raising are `may`. Tests use small valid lengths and an oversized integer which the host and target reject. |
| `string-copy` | `strings.rkt`: `$string-copy`, `$i32array-copy` | Reads the source codepoints and returns a mutable copy. Mutation witnesses check independence from the source. | The copy and its string check are retained. |
| `string-append-immutable` | `strings.rkt`: `$string-append-immutable`, `$string-append/who` | Checks each string, builds or reuses backing storage, and wraps it as immutable. The result is immutable at zero, one and several arguments. | The allocation summary allows reuse or copying. The full append is retained. |
| `symbol->immutable-string`, `keyword->immutable-string` | `symbols.rkt`: `$symbol->immutable-string`. `keywords.rkt`: `$keyword->immutable-string/checked` | Validate the input, read its name, and reuse an immutable name or make an immutable copy. Probes check contents and the contract error. | Allocation is `may`. The core binding and lowering must be verified before projecting a result. |
| `values` | `control-flow.rkt`: `$values`; `arrays.rkt`: `$make-array`, `$list->array`, `$array-set!`; `lists.rkt`: `$length/i32` | Returns the supplied values in order. The helper allocates temporary arrays even for some zero/one-result paths; multi-result paths copy references into `$Values`. The list path traverses the finite proper argument bundle. No mutation of caller-owned data or callbacks on valid bundles. | Allocation is `may`; resource failure is unknown. Numeric/character `eq?` results are not portable identity evidence. ABI bundles are not arbitrary caller-supplied cyclic lists. |
| `call-with-values` | `control-flow.rkt`: `$call-with-values`; procedure predicate and indirect invokers | Validates both procedures, invokes the producer with zero arguments, packages its results and invokes the consumer. Probes observe callback order, zero/one/many results and propagated callback/arity errors. | Result count, allocation, raising and termination remain unknown. Callback effects are transitive; no host fold is permitted. |
| `current-output-port` | `ports.rkt`: `$current-output-port`; `parameters.rkt`: `$parameter-value-or-global`, `$parameterization-ref`, `$parameterization-set!`, `$extend-current-parameterization!` | Getter searches the active finite overlay then the root cell. Setter checks the port, reads the overlay to select a binding, and writes that binding or the root; it returns void. Scoped tests verify restoration and actual output routing. | Allocation stays unknown for the entry. Setter resource failure is unknown: inserting a binding allocates a parameterization and pairs. Getter retains `checks-only`; both valid paths traverse finite internal chains. |
| Seventeen unary predicates | Corresponding `$name` helpers in the core runtime. See the [predicate inventory](primitive-semantics.md#arity-one-normal-result-and-unused-call-permission-for-seventeen-predicates). | These helpers return immediate booleans after tag checks or inspection of immutable numeric payloads. The inventory records zero calls and allocation instructions for each helper. The runtime matrix covers true and false results, incorrect arities, and effect and exception preservation for unused calls. | The three adapters adopt arity, one normal result, and the existing unary deletion decision. Deletion also requires safe evaluation of the argument. |
| `+`, `-`, `*`, `/` | `numbers.rkt` and its integer, rational, flonum and complex helpers | The variadic and binary entries return one number. Probes include exact rationals, bignums, complex numbers, wrong types, and unary and rest arities. Division checks also observe a divide-by-zero exception after operand evaluation. | Allocation is `may`. The existing regrouping rules require separate exact-integer proofs. |
| `add1`, `sub1`, `abs` | `numbers.rkt` and its integer and rational helpers | `add1` and `sub1` dispatch both fixnums and bignums to exact integer arithmetic. Rational, flonum and complex branches return one number. `abs` checks for a real operand and returns a real. | The exact-integer proof for `add1` and `sub1` requires a proof about the operand. |
| Three generic bitwise operations | `numbers.rkt` variadic and binary helpers, integer bitwise helpers in `bignums.rkt` | The rest-only entries accept empty bundles, check each nonempty operand, and return a single exact integer. First-class and direct checks cover the zero-argument identities and nonempty calls. | Results can be bignums. Resource behavior and termination still use conservative declarations. |
| `cons`, `list`, `list*` | `lists.rkt` pair constructor and variadic entries | `cons` stores its two operands in a pair. `list` returns the proper rest bundle. Unary `list*` returns its operand, and larger calls construct a pair prefix with the supplied last operand as tail. | Properness depends on the tail of `cons` and `list*`. The simplifier keeps its existing evaluation policy for their operands. |
| Nine pair selectors, `list-ref`, and `list-tail` | `lists.rkt` pair accessor helpers, `$list-index/i32/who`, `$list-ref/checked`, and `$list-tail/checked/who` | Each returns a single selected value or tail on success. Indexed probes check type and bounds. Index zero in `list-tail` can return an atomic value, and sufficient cdr steps can return a dotted tail. | The arity and result-count adapters supply lookup facts. The original structural and range checks still apply. |

Error paths reach formatters, handlers, indirect calls and JS imports such as
`$js-flonum->string` and `$js-lookup-external`. The inventory records these gaps
instead of claiming that traversing the helper graph proves purity. Optional
debug instrumentation is a separate effect boundary for any future consumer.

## Corrections from this validation

The port setter previously recorded only `(write parameters)`. Selecting the
active binding also reads parameter state, so it now records `(read parameters)`
and `(write parameters)`. A separate negative control preserves the getter and
removes only this setter read, and must fail.

`values` and the port setter no longer claim `raises checks-only`: their
allocation-related failures have not been characterized. Their raising behavior
is `unknown`. The getter keeps its separate `checks-only` declaration. These
edits originally changed only experimental behavior metadata, not emitted code
or runtime behavior. The later unary-identity adapter checks the reviewed
`values` summaries but relies on a separate audit of its direct unary lowering;
it does not treat unknown raising behavior as a general deletion permission.

## Comparison with existing compiler tables

`test/primitive-semantics-evidence-test.rkt` reads the live primitive database,
effective arity, reflected result arity, single-value decision, folding flags,
discard whitelist and inline calling shape. Its JSON report retains both sides
instead of flattening them into an equivalence assertion.

| Entry | Classification of differences |
| --- | --- |
| `not` | Arity, one result, constant folding, unused-call permission and comparison repeatability agree. The deletion and repeatability adapters use separately reviewed facts and implementation boundaries instead of a generic `pure` label. |
| `fixnum?` | Arity and folding agree, with an explicit target evaluator. The independent old discard and comparison-repeatability whitelists omit this predicate. Reviewed metadata consumers now permit deletion of its unary core calls and repeated-result comparison folds when their independent operand checks also succeed. |
| `vector-ref` | `pure` and `restricted` describe its legacy motion classification. Metadata describes the heap read and bounds requirement and supplies one normal result where Racket CS reflection can be unconstrained. The literal and constructor rules check the index and bounds, and the constructor rule preserves operand evaluation. |
| `make-vector` | Arity, allocation and the existing mutable-result decision agree. The result-mutability adapter supplies the `immutable?` fold while retaining the complete constructor. A separate result-type adapter enables the previously absent `vector?`, `mutable-vector?` and `immutable-vector?` folds with the same retention requirement. The description records the target size requirement and conservative resource behavior separately. |
| `box` | The result-predicate and result-mutability adapters supply the existing `box?`, `mutable-box?`, `immutable-box?` and `immutable?` answers without changing their operand-only evaluation policies. The normal result is explicitly `mutable-box`; a generic box result proves only `box?`. The old `allocates` classification agrees with allocation; the pilot additionally states fresh identity, without resource guarantees. |
| `box-immutable` | Its unary signature and single normal return agree with the legacy queries. The four predicate folds use its immutable result and retain their operand-only policy. |
| `vector` | Its zero-or-more arity and single normal return agree with the legacy queries. The four predicate folds use its mutable result and retain ordered single-value evaluation of every operand. |
| The twelve string, bytes and immutable vector entries | Normal result facts agree with the 22 existing folds. The declarations record type checks and heap reads independently of optimizer flags. For example, `string->immutable-string` may read and copy a mutable input even though the old table uses `pure`. The compiler retains that call before substituting the predicate answer. |
| `values` | `multi` agrees with varying result count; the pilot gives the exact conditional count. The old `pure` label's stated no-allocation meaning does not match temporary runtime packaging. This is a legacy metadata discrepancy, not evidence that moving a particular call is wrong. The unary identity fold now uses the reviewed relation; its single-value guards remain separate. |
| `call-with-values` | `ordered multi` is consistent with the pilot's unknown result count and callback behavior, but provides less detail. |
| `current-output-port` | `ordered` remains conservative. The pilot distinguishes getter reads from setter reads/writes and leaves setter resource behavior unknown. |
| Seventeen unary predicates | All 51 decisions agree, including discard permission only at one argument. `void?` already appears in the discard whitelist and has an `ordered` classification in the legacy table. The separate queries preserve those respective decisions. |

The earlier review found exact arity agreement for its 39 entries and verified
that their inline shapes covered the declared calls. Runtime probes cover direct
calls and calls through a procedure argument. Invalid outer arities use the
latter, because a known direct arity mismatch can be rejected before runtime.

## Regression coverage and negative controls

The initial expanded matrix covered 896 calls per configuration, with 622 normal
returns and 274 caught exceptions, plus four general state/identity witnesses
and 195 first-class arity queries. The matrix runs a native control and eight
Wasm configurations.

- Module and module-free compilation.
- Split and monolithic runtimes.
- Simplification disabled and enabled.

There are also 78 focused single-result contexts per configuration. The original
26 check successful calls, zero/multiple-valued operands, type/size failures,
effect order, port updates, lexical shadows and deferred multiple-value cases.
The additional 52 vector-read cases check the repro, mutations, element identity,
type/index/bounds errors, operand counts and evaluation order, and preservation
of reads through consumers of the stronger proof. Module configurations add
renamed core imports and foreign `box` and `vector-ref` bindings that return
multiple values, ensuring the enclosing lets still check their result counts.
The original five adopted decisions and simplified IR agree with the legacy
path. `vector-ref` has the reviewed refinement below; `values` and
`call-with-values` retain their existing decisions.

There are also 35 boolean-result contexts per configuration. They include the
repeated-`not` repro, true/false results, target fixnum boundaries, lexical
shadows, failing reads, argument errors, mutations and evaluation order. Module
configurations add boolean comparisons using renamed core and same-named foreign
bindings. Expected outcomes are independent of metadata and must agree in the
native control and all eight Wasm configurations.

Both the metadata validator and the independent native comparison must pass.
Transcripts must have exactly the expected suffix; extra diagnostics are failures.
Actual lexical shadows, renamed core imports and same-spelled foreign exports
exercise binding identity. The evidence suite's lookup is test-local. The
production adapters have their own binding checks; they use
`free-identifier=?` to verify source identifiers before selecting core entries.
The arity migration also checks shadows with different argument counts, FFI
overrides and cache resets, optional-argument padding, and rejection of an
intentionally incorrect arity in comparison mode.

The schema parser accepts each test-local negative control before semantic
validation rejects it. Runtime counterexamples cover wrong single-result claims
for `values`, wrong `not` result types, an incorrect portable evaluator for
`fixnum?`, missing heap/parameter reads, an immutable-result claim for `box`, a
mutable-box result claim for `vector`, an
omitted consumer invocation and a no-post-check-error claim for callbacks.
Reviewed allocation instructions separately refute no-allocation claims for
`box`, `box-immutable`, `vector`, `values` and `make-vector`.

The native range oracle does not call either host `fixnum?` or the production fold
evaluator. Test-only evaluator adapters call the actual `wr-signed-fixnum?` and
host `not`, then compare with observed results. The production folding API has
the separately reviewed restrictions below. Character and numeric payloads remain checked even when their `eq?`
observations are excluded from cross-runtime identity comparisons.

## Review of the vector-ref precision increase

Before adoption, the minimal `(lambda (v i) (let ([x (vector-ref v i)]) x))`
repro retained its `let-values` in both legacy and metadata modes. The legacy
single-result proof was `#f`. With the sixth entry adopted, metadata mode removes
the redundant binding and retains exactly one `vector-ref`. Comparison mode
continues to return the legacy answer, permitting only this binding's
unknown-to-one refinement. Negative controls reject unrelated disagreements and
the reverse vector-result disagreement. Ownership checks cover renamed core
bindings, lexical shadows, unbound names, foreign providers and FFI overrides.

The review followed every consumer of `obviously-single-valued-expression?`:

| Consumer | Required behavior with the stronger proof |
| --- | --- |
| Trivial lets and identity `values`, `append` and `list*` wrappers | Remove the redundant wrapper while retaining the read and its operand evaluation. |
| Identical or constant-outcome conditionals | Preserve the evaluated test in a sequence even when its value is no longer needed. |
| Pair-access and empty-search/removal folds | Preserve the read through the existing ordered sequencing helper. |
| Numeric, integer, boolean, character, string and symbol proofs | Require an independent result-type proof. A one-result vector read is not a type proof. Prefix reads remain observable. |
| Unused expressions and bindings | Still require the separate discardability check, whose primitive whitelist excludes `vector-ref`. |
| Repeated comparison operands | Still require the separate repeatability check, whose whitelist excludes mutable vector reads. |
| Simple-expression profiling | Changes classification counters only; it grants no optimization permission. |

The host regression checks the intended IR changes and retained reads. Runtime
cases exercise failing reads through the rewrite families, zero/multiple-valued
operands, mutation before and after reads, left-to-right argument effects, and
reads returning values of the wrong type for the enclosing operation. The cache
fixture also reads across mutation and catches a bounds error after publishing
its dependency and removing that dependency's source. Existing ordinary and
separate-compilation cache checks cover edits to the metadata and all adopted adapters,
followed by unchanged no-op builds. These checks do not claim a measured speedup.

## Review of the boolean-result consumer

The adapter exposes only the fixed `(values boolean)` result descriptor for
`not` and `fixnum?`. Removing effects, allocation, raising, termination,
predicate annotations and lowering information leaves the projection unchanged.
Unknown, zero/multiple, variadic, conditional and mixed-signature result
declarations cannot prove a fixed boolean result. A negative control retains a
forged predicate annotation with a nonboolean result descriptor and gets no proof.

Before adoption, `(lambda (x) (boolean=? (not x) (not x)))` retained `boolean=?`.
After adoption, the simplified IR binds both `not` evaluations and returns `#t`.
The only consumer of `obviously-boolean-valued-expression?` outside its recursive
analysis is the existing repeated-operand `boolean=?` fold. That fold still
requires identical expressions and an independent repeatability proof, then
preserves operand evaluation through ordered single-value bindings.

The new application proof requires verified core ownership, accepted call arity
and single-valued operands. It does not itself grant repeatability or deletion.
The separately reviewed repeatability adapter now covers `fixnum?`; mutable
vector reads remain excluded. Host regressions assert those boundaries, compare legacy,
comparison and metadata modes, and check errors and recursive reads remain.
The source-free/cache fixture checks the repro, a false `fixnum?` result, two
observable operand effects and a nonboolean lexical shadow. Its cache checks
include isolated edits to the new boolean-result adapter.

## Review of the constant-fold consumer

The migration preserves existing behavior for `not` and `fixnum?`: there is no
new fold and no allowed comparison mismatch. Before integration, the adapter's
permissions and evaluation outcomes agreed with the original compiler's folds
for 26 inputs per predicate and two invalid arities. After integration, the
regression compares the independent legacy implementation, comparison mode and
metadata mode, including their simplified IR. Inputs include false and truthy
values, target boundaries and adjacent integers, much larger positive/negative
integers, inexact numbers, NaN, infinity, rational/complex values and containers.

The approved descriptors and unary `any`-to-boolean signatures cross
the adapter boundary. Wrong call/result shapes and dependent requirements decline
the fold; unrelated behavior facts cannot enable it. Injected handler failures,
missing handlers, zero/multiple results and nonboolean results produce refusal.
Folded `#f` remains a success. Negative comparisons must raise rather than being
swallowed by the normal refusal handling. Host checks compare successful and
declined folds, including representative arithmetic, string and selector calls.

The integrated comparison path ran the full eight-configuration matrix before
the metadata default was enabled. The matrix adds 20 focused folding contexts
per configuration, checking false results, direct target-boundary folds, shadowed
bindings, effects, failures, recursive reads, zero/multiple-valued operands and
first-class invalid arities against independent expected results. Existing module
probes include renamed core and same-named foreign bindings. The source-free
fixture also returns direct folded constants from a published dependency whose
source is removed. Isolated edits to each of the eleven metadata/adapter files
must invalidate ordinary and separate-module output, followed by verified no-ops.

## Review of the unused-call consumer

Before integration, the `not` projection agreed with the independent whitelist
at argument counts 0, 1, 2, 3, 4, 8 and 1000. Only count 1 permits deletion. The
production query retains the old whitelist as `discardable-primitive-call?/legacy`,
and the evidence report continues to read that path. Comparison mode requires
exact agreement for `not`. The later `fixnum?` extension allows only its unary
core call to change from denied to permitted; all other disagreements fail.

The reviewed `$not` implementation compares its argument with false and returns
one boolean. `$fixnum?` tests the i31 representation and tag, guarding its cast
with `ref.test`. Both have no calls, loops, allocation or writes. The adapter requires
the corresponding four behavior facts plus an unrestricted unary call shape and
one normal result. Negative controls independently remove each fact or introduce
heap/parameter effects, callbacks, allocation, possible exceptions, divergence,
typed arguments, dependent checks, keyword/rest/last arguments or uncertain
result counts. Each denies deletion. Mixing an unsupported signature with the
approved signature also denies permission. Folding and other unrelated facts
cannot supply the missing proof.

The simplifier and SCC pruning retain separate checks for operand effects,
single-value contexts and initialization readiness. SCC pruning also compares
the initializer's result count with its binding count. Host comparisons cover
four `not` removal contexts and twelve retention contexts under both debug settings,
plus nine recursive-binding contexts in basic, Waddell and SCC lowering with
simplification off/on. They compare the actual simplified/lowered IR in all
three adapter modes, including the existing implicit-lambda-body retention.

The full runtime matrix checks 71 contexts per configuration and eight additional
module checks. Imported unary functions named `not` and `fixnum?` increment a counter
and return two values: each call must execute in a discarded prefix, and ordinary
and recursive single-variable bindings must still raise an arity error. Other
cases cover core renaming, lexical shadows, output, mutation, exceptions,
zero/multiple operand values, recursive reads and incorrect binder counts.
Expected outputs and exception categories are checked in native Racket and all
eight Wasm configurations. Captured text is represented as character codes so
the `displayln` transcript does not confuse unquoted strings with symbols.

The new `fixnum?` repros retain an unused ordinary binding with a nonconstant
argument in the old simplifier, and an unused recursive binding with a literal
argument in old SCC lowering with simplification disabled. Metadata removes the
ordinary call and prunes the recursive initializer. The literal repro isolates
deletion from constant folding. The lambda-parameter recursive variant remains
conservative under the existing readiness proof, as does the same `not` variant.

Four `fixnum?` simplifier removal contexts and ten retention contexts are checked
under both debug settings. Eight recursive retention contexts run in basic,
Waddell and SCC modes with simplification off/on. Comparison still produces the
old IR; metadata output must show the expected removal or match the retained IR.
Both predicates run through the same independent side-effect/error expectations.
Six additional `fixnum?` cases span the target range boundaries and inexact values.

The source-free fixture exercises both predicates' deleted calls, preserved
effects and argument/result-count errors. The isolated cache check edits the metadata
and all adopted adapters, verifies rebuilds followed by no-ops, removes the library
source and executes a newly compiled artifact-only consumer. No runtime or
startup performance improvement is claimed for this migration.

## Review of the SCC result-count consumer

The new adapter projects only core `values`' unrestricted rest-argument result
relation. Before compiler integration, it agreed with the existing count formula
and native execution at counts 0, 1, 2, 3, 4, 8 and 1000. The unchanged SCC pass
already pruned correctly sized zero/one/multiple-result bindings. The migration
retains that behavior and preserves the old formula for exact comparison.

The adapter strips all behavior fields from its projection. Removing effect,
allocation, raising, termination, folding, predicate, rewrite, lowering and note
fields leaves the counts unchanged. Unsupported signatures, missing rest
arguments, uncertain results, mismatched rest names, keywords, last/fixed/typed
arguments and additional requirements yield unknown. Mixed or repeated
signatures are also outside this first adoption. Unknown remains `#f` even at
argument count zero, and it never falls back to the old numeric answer.

The compiler verifies primitive ownership before using the adapter. Renamed core
imports are accepted; lexical, unrelated, provider-owned and FFI names are
excluded. Only the existing SCC count consumer is changed. Its deletion,
operand-value and initialization-readiness checks remain in place, followed by
the check that result and binder counts match. `values` is still not classified
as universally single-valued, and no allocation or identity optimization is
introduced.

Host regressions compare actual lowered IR across all three adapter modes for
18 contexts, three lowering strategies, simplification off/on and both debug
settings. The full runtime matrix adds 34 semantic contexts per configuration
plus six module checks. These include matching and mismatched zero/one/multiple
counts, zero/multiple-valued operands, effects before errors, initialization
order, output, identity/order, renamed imports and foreign functions whose
result count differs from their argument count. Native Racket supplies the
independent execution control.

The source-free fixture exercises pruned initializers, preserved operand effects,
argument/result-count errors and a shadowed variadic function. The cache suite
edits an isolated copy of the new adapter, verifies ordinary misses/hits and
separate rebuilds/no-ops, and removes its copied installation and private caches.

## Review of the unary values identity consumer

Before integration, the metadata projection agreed with both existing unary
patterns at argument counts 0, 1, 2, 3, 4, 8 and 1000. Only count 1 permits the
rewrite. Actual baseline IR confirmed that direct and nested unary calls over
a known single-valued operand disappear, while an unknown producer keeps either
the outer call or a single-variable binding that performs the same value-count
check. The standalone simplifier conservatively retains a renamed spelling in
its earlier primitive-recognition path; this adoption preserves that behavior.

The `same-values` relation supplies identity, not merely a normal result count.
Negative controls replace it with an ordinary one-result description, unknown,
never, a mismatched rest name or an unsupported rule. Other controls remove or
change the rest argument, add fixed/last/keyword/typed arguments or requirements,
change the reviewed behavior or lowering identifier, and introduce mixed or
duplicate signatures. All decline forwarding without a stronger legacy
fallback. Missing approved entries are errors, and comparison rejects every
decision mismatch. Unrelated entries continue through the old path.

The operation-safety review is restricted to direct unary core `values`.
`generate-code` emits its already evaluated argument directly in the unary
branch. It calls `generated-values-array` only for other argument counts. The
first-class `$values` helper has its own packaging/initialization and is not
adopted. The generic `allocation may` and `raises unknown` summaries remain
unchanged; their exact reviewed values are checked, not interpreted as general
permission to remove operations.

Both simplifier consumers retain argument evaluation and the single-value
requirement. A direct replacement requires the existing expression proof; the
binding replacement relies on its surviving single-variable binding. Subsequent
binding removal still needs its separate proof. No effects, recursive reads or
exception checks are newly discarded. Binding-identity tests cover renamed
core imports, lexical shadows, unbound names, unrelated providers, provider-owned
aliases and FFI declarations. Host IR comparisons cover 25 contexts in all three
migration modes, with one/two simplifier passes and both debug settings.

The full runtime matrix includes 36 new contexts and ten additional module
cases. Native Racket supplies the execution control. Assertions check object
identity, fresh mutable results, exactly-once operand effects, output, exception
categories and their order, unknown producers, zero/multiple operand results,
first-class controls, recursive reads and shadowed/foreign bindings. The
source-free fixture forwards an object through both paths and preserves operand
errors and effects after its library source is removed. An isolated edit to the
new adapter must invalidate ordinary and separate caches; subsequent no-op
builds and artifact-only consumers must still produce the exact expected text.

## Review of the comparison-repeatability consumer

The old comparison whitelist recognizes core `not` but omits `fixnum?`. The
`not` projection agreed before integration. Before the `fixnum?` extension, an
explicit default-path repro retained `(boolean=? (fixnum? x) (fixnum? x))`.
The first repeated-predicate rewrite preserves both
operand evaluations through single-variable bindings and returns true. Invalid
outer or inner arities, zero/multiple-valued operands, mutable reads, unknown
callbacks and lexical shadows retain their existing checks. A comparison with
three operands is outside `boolean=?`'s binary arity and is not folded.

The projection is restricted to `(core not)` and `(core fixnum?)`, their reviewed lowerings, and a
single unrestricted unary signature returning one boolean. It checks effects,
allocation, raising and termination but does not infer repeatability from these
fields alone. The target `$not` implementation contains a reference comparison
with the false immediate and branches returning immediate booleans. It contains
no reads of mutable state, writes, calls, loops or allocations. `$fixnum?` tests
whether its argument has the i31 representation and then tests the fixnum tag;
its result cannot change while the argument remains the same value. It returns
the same immediate boolean without examining mutable contents or calling host
`fixnum?`. Other entries
with identical metadata do not opt in. Fold policies, predicates, rewrite
suggestions and notes are irrelevant to this projection.

Negative controls remove or change each required signature/result/behavior fact,
introduce heap or parameter reads, writes or callbacks, or change the lowering
identifier or binding. Mixed, missing and duplicate signatures decline. A
present unsupported entry never falls back to a stronger old decision. Comparison
permits only the reviewed core `fixnum?` false-to-true refinement and returns the
old decision. Reverse changes and unrelated disagreements are rejected. Missing approved entries
raise an error. Binding checks cover renamed core imports, unrelated providers,
lexical shadows, unbound names, provider-owned aliases and FFI declarations.

The existing expression proof still checks operand repeatability and uses its
per-pass memo table. The comparison rules independently require identical
expressions, valid primitive arities, appropriate result types and single-valued
operands. They retain evaluation scaffolding; recursive-read checks and later
deletion permissions are unchanged. The primitive-wide query, like the old
whitelist, is not permission to call either predicate at arbitrary arities or to
move calls across effects. Other comparison primitives use the old whitelist;
mutable vector reads, parameter reads and unknown callbacks remain excluded.

Host regressions compare actual IR in all three modes for 24 existing contexts,
six newly removable `fixnum?` contexts and twelve unchanged retention contexts,
with one/two simplifier passes and both debug settings. The binding query accepts
renamed core imports, while the isolated host simplifier retains their spelling;
runtime module checks exercise the full compilation path.
The runtime matrix includes 32 `not` and 28 `fixnum?` contexts
per configuration plus six module cases for each, checked against independent expected
results and native Racket. An unrelated imported `not` alternates its boolean
result and increments a counter: the comparison must return false after two
calls. Invalid comparison arity still evaluates all three argument expressions
before raising. Other assertions cover mutation, captured output, callback
errors, error order, argument value counts, recursion and renamed bindings.

The fixnum input pool includes both target boundaries, adjacent bignums, signed
inexact zeros, NaN and nonnumeric values. The test compares repeated predicate
results; it does not substitute the host's wider fixnum classification for the
target predicate. Existing independent target-range checks remain enabled.

The source-free library exercises both repeated-predicate folds, stateful
callbacks, zero/multiple-valued producers and shadowed predicates after its
source is removed. Editing an isolated copy of the adapter must invalidate
ordinary and separate caches; subsequent builds must do no work and preserve
the exact output. No runtime or startup speedup is claimed.

## Review of the make-vector result-mutability consumer

Before integration, the existing `immutable?` fold removed only the predicate
and retained exactly one complete `make-vector` call in all eleven constructor
contexts. These include optional fill, empty vectors, invalid sizes/types,
wrong arities, zero/multiple-valued operands and observable operand effects.
The independent legacy query and the metadata projection agree exactly.

The projection admits only the reviewed core binding and lowering, the two
positional argument layouts, and one mutable-vector result from each signature.
Unknown, immutable, generic-vector, zero/multiple/rest and forwarded results
decline, as do missing/duplicate/additional signatures, unsupported call shapes
and wrong ownership or lowering. A present unsupported entry cannot fall back
to the old stronger answer. The mutable fact is represented by `'mutable`,
keeping it distinct from unknown `#f` and from the predicate's false result.

The operation audit checks `$make-vector` and `$make-vector/checked` in
`runtime-wasm/core/vectors.rkt`. The wrapper validates size and handles the
default fill; the checked helper allocates its backing array and returns a
`$Vector` with immutable field zero. The constructor, including its allocation
instrumentation, remains in the simplified IR. Requirements, effects, raising,
termination and allocation annotations are not used to discard any operation.
Changing those annotations leaves this normal-return fact unchanged, while
fresh mutable allocation without a result-type proof cannot enable it.

Host checks compare 21 contexts in legacy/comparison/metadata modes, with
repeated simplification and both debug settings. They also check renamed core
bindings, lexical shadows, unbound names, unrelated providers, provider-owned
aliases and FFI resets. The standalone host simplifier retains renamed spelling;
the full module checks exercise its canonicalization during compilation.

The runtime matrix checks 31 contexts per configuration and four additional
module cases against independent expected results and native Racket. The
oversized allocation exceeds both host and target limits, so the control never
attempts a large allocation. Size errors, invalid arities, argument value-count
errors, evaluation order, output, initialization reads, fill identity and
mutable content all remain observable. The unchanged and comparison paths are
checked before metadata becomes the default.

The source-free library exercises both constructor arities, negative-size
failure, ordered operand effects and a same-named function returning an immutable
vector. Its source is removed before compiling an artifact-only consumer. The
cache suite separately edits the metadata and all ten adapters in an isolated
installation, checks actual misses/rebuilds and subsequent hits/no-ops, and
requires identical program output. The copied installation and private caches
are removed afterwards. Constructor-result and trivial-let regressions remain
part of the verification. No performance gain is claimed.

## Review of predicates on make-vector results

Three independent baseline repros confirmed that the old simplifier retained
`vector?`, `mutable-vector?` and `immutable-vector?` around `(make-vector n fill)`
after one and two passes. The metadata path replaces them with true, true and
false respectively, binding the complete constructor once before that result.
It uses the exact declared mutable-vector result type, not allocation metadata
or the previous adapter's standalone mutability answer.

The target `$vector?` checks the vector representation; `$mutable-vector?` and
`$immutable-vector?` additionally read the vector's immutable field. The reviewed
constructor always returns a vector with that field zero. These predicates do
not mutate the vector, invoke callbacks or allocate. The rule only reaches them
after the constructor has returned normally and the outer arity check succeeds.
The constructor, including its operand checks and allocation, remains intact.

The projection explicitly lists the three constructor/predicate pairs. Unknown,
generic-vector, box, zero/multiple/rest and forwarded results do not qualify,
even with fresh mutable allocation metadata. Unsupported signatures, lowering
or ownership also decline. Tagged answers distinguish a known false result from
no proof. Comparison permits only each pair's reviewed unknown-to-constant
refinement; opposite constants, reverse changes and unrelated refinements fail.
Both source bindings retain their ownership checks, including provider and FFI
exclusions and reset coverage.

Host checks compare 48 constructor contexts with repeated simplification and
both debug settings. They verify that the complete constructor applications
match the legacy IR while the three predicates disappear. Other constructor
rules, invalid outer arities and shadows keep their existing behavior. The
native control and eight Wasm configurations include 99 semantic cases and 18
additional module cases. These cover empty/default/explicit-fill constructors,
contract/size/arity errors, operand counts, ordered effects, captured output,
unknown producers, recursive reads, and unrelated constructors and predicates.
A shadowed predicate may return multiple values in tail position, but still
raises in a single-variable binding. Native controls use `racket/mutability`;
compiled module fixtures import the target primitives from `webracket/primitives`.

The source-free fixture checks all three results, both constructor arities,
negative-size failures, effects and shadows after the library source is removed.
The cache fixture includes an isolated edit to the new adapter, requiring actual
rebuilds followed by no-op reuse and exact program output. The constructor-result
and trivial-let suites guard preservation of failure and value-count behavior.
These are additional predicate folds, not allocation-elimination permissions;
no speedup is claimed.

## Review of the box predicate migration

The unchanged compiler folds `(box? (box x))` into an operand binding followed
by `#t`. An unknown operand producer remains in a single-value binding. The
baseline native control and all eight Wasm configurations pass 31 common cases
and nine additional module cases before the metadata query is connected.

The shared result-predicate adapter projects the exact unary `any` to
`(values box)` or `(values mutable-box)` signature for the reviewed core `box`
binding and lowering. Recognizing the refined type preserves the existing fold.
`$box` constructs a `$Box`; `$box?` uses `ref.test` on that representation and
returns an immediate boolean. The result fact does not inspect the contents or
require a mutability conclusion. Allocation annotations cannot substitute for
the result-type proof. Other behavior fields do not grant deletion permission;
the existing consumer's allocation-elimination policy is unchanged.

Comparison requires exact equality with the old box answer. Negative controls
reject both an unknown old answer and an opposite constant; the reviewed
make-vector refinements remain limited to their original three pairs. Missing
box declarations fail; unsupported ownership, lowering, signatures or result
types decline without the legacy fallback. Both constructor and predicate
binding checks cover renames, lexical names, foreign providers and FFI names.

Host checks require identical legacy/comparison/metadata IR in 23 contexts,
after one and two passes, with debug allocation and procedure instrumentation
both enabled and disabled. They include invalid inner/outer arities, effects,
operand exceptions and value counts, recursive references, shadows and
unadopted constructor rules. Runtime cases additionally check actual output,
exactly-once effects, mutable identity and provider calls. No new resource or
instrumentation guarantees are inferred from the unchanged allocation policy.

The artifact-only consumer runs the box cases after its dependency source is
deleted. The cache suite edits the metadata and every adapter in an isolated
installation, checks actual rebuilds followed by no-op reuse, and requires
identical program output. Constructor-result and trivial-let regressions remain
part of the verification. This migration adds no new fold or performance claim.

## Review of the immutable?/box migration

The baseline already replaces `(immutable? (box x))` with a single-value binding
of `x` followed by `#f`. With an unknown producer, that binding preserves its
value-count check and evaluates it exactly once. Before connecting the new
metadata query, native Racket and all eight Wasm configurations pass the 33
common cases and nine additional module cases retained in the regression.

The `box` signature now returns `(values mutable-box)`. In `boxes.rkt`, `$box`
creates a `$Box` with its immutable field set to zero; `$immutable?` reads that
field. The new observer tag checks both `box?` and the absence of `immutable?`
independently of the metadata. Calibration probes reject immutable boxes,
vectors and numbers, and accept a mutable box. Existing mutation/freshness
witnesses and new content/identity cases check that the contained value does
not determine the container's mutability. A structurally valid false mutable-box
result declaration for `not` is rejected by observed evidence.

The result-mutability adapter requires verified core ownership, reviewed
lowering, unary `any` arguments and exactly one mutable-box result. Generic box
results, unknown facts and unsupported shapes decline with no legacy fallback.
Fresh mutable allocation alone cannot supply this result proof. The separate
box predicate adapter accepts both generic and mutable boxes; negative controls
check that weakening the declaration keeps the `box?` fact but loses mutability.
Raising and termination remain unknown; no fold permission is added.

Legacy, comparison and metadata paths must produce identical IR in 23 contexts,
with one/two simplifier passes and both debug settings. Actual runtime checks
cover result values, effects, output, operand failures, zero/multiple values,
recursive reads, renames, lexical shadows and unrelated providers. The existing
operand-only policy still elides the box allocation and makes no new resource
or instrumentation guarantees. Wrong arities retain their existing handling.

The artifact-only consumer exercises these cases after removing its dependency
source. Isolated edits to the metadata and every adapter require rebuilds,
subsequent no-op reuse and identical output. Constructor-result and trivial-let
checks remain part of the regression run. This is a behavior-preserving
migration, with no claimed speedup.

## Review of the two box mutability predicates

The baseline already folds `(mutable-box? (box x))` to a single-value binding
of `x` followed by `#t`, and `(immutable-box? (box x))` to the same binding
followed by `#f`. With an unknown operand producer, the call stays in that
binding exactly once. Native Racket and all eight Wasm configurations pass
66 common cases and 18 additional module cases before connecting the query.

In `boxes.rkt`, `$mutable-box?` checks for the `$Box` representation and an
immutable field of zero; `$immutable-box?` checks that representation and a
field of one. `$box` constructs the former. The existing `(values mutable-box)`
declaration therefore supplies both normal-result answers independently of
the contained value. No new type declaration or behavior summary is needed.

The shared result-predicate adapter now admits six pairs: three for make-vector
and three for box. The two new pairs use a stronger gate than `box?`: exact
unary `any` arguments, reviewed core ownership/lowering and one mutable-box
result. Generic box, unknown and unsupported signatures yield no proof. A
known false result stays tagged, so declining `immutable-box?` cannot silently
turn into a false fold. Fresh mutable allocation is insufficient evidence, and
the existing deletion policy is not inferred from other descriptive fields.

Negative controls weaken the result to generic box and require that only the
`box?` proof survives. They reject missing declarations, changed ownership or
lowering, unsupported argument/result shapes, and both absent and opposite
comparison answers. Neither new pair can use the unknown-to-constant exception
reserved for make-vector's three predicates. Binding checks cover renames,
lexical names, unrelated providers, provider-owned aliases and FFI names.

Legacy, comparison and metadata paths produce identical intermediate code in
52 contexts, with one/two passes and both debug settings. Runtime checks inspect
actual values, output, errors, single-value contexts, initialization failures,
mutable identity and shadowed bindings. Source-free execution checks both
folds after removing dependency source; cache checks edit isolated compiler
copies, require rebuilds followed by no-op reuse, and compare exact output.
Constructor-result and trivial-let regressions remain part of the full checks.
These migrations preserve existing allocation elimination and add no resource
or instrumentation guarantee, new rewrite or performance claim.

## Batched box-immutable predicate migration

The new entry was validated before changing its compiler consumers. Its 54
direct/indirect calls include 50 normal returns and four wrong-arity exceptions.
The observer independently recognizes immutable boxes. A false mutable-box
result claim is rejected, and successful-path allocation evidence rejects a
false `allocation none` claim. No result or allocation annotation is used to
infer general call-removal permission.

The four predicate folds share one pre-migration native/Wasm baseline. Host
checks then compare both paths in 100 contexts with one/two simplifier passes
and both debug settings. Comparison mode requires exact answers for every new
pair and exact simplified IR. Unknown results, changed signatures, callbacks,
rest/keyword arguments, unrelated ownership and unreviewed lowering are covered
by negative controls. Generic `box` proves only `box?`, not mutability.

The final native control and eight Wasm configurations run 124 common cases;
module configurations add 32 renamed/imported cases. Expected observations are
independent of metadata and cover evaluation order, output, operand and
constructor arities, errors, recursive reads, mutable contents, mutation
rejection, and same-named foreign bindings. The cache suite embeds the same
124 cases in its library and checks exact output and empty stderr on cold,
warm, invalidated, and source-free runs. This shares the costly verification
cycle without weakening the per-fold comparison checks.

## Batched vector predicate migration

The tenth entry was validated before changing its compiler consumers. Its 58
additional direct/indirect calls return mutable vectors, including the empty
case. The observer records type, length, contents and mutability independently
of metadata. A false mutable-box result claim is rejected. Runtime-source
evidence includes both internal argument representations and rejects a false
no-allocation claim. Variadic result-count comparisons use concrete argument
counts at and above the minimum, rather than passing an arity descriptor as a
count.

The baseline native control and all eight Wasm configurations run 156 common
fold cases; module configurations add 40 renamed/imported cases. The four folds
then require exact old/new answers and identical simplified IR in 152 contexts,
after one/two passes and with both debug settings. No new comparison exception
is added. The existing make-vector refinements remain confined to their three
reviewed pairs.

The projections admit only the reviewed zero-or-more-`any` signature. Fixed
prefixes, trailing arguments, keywords, extra signatures, changed ownership or
lowering, and unsupported results decline. A generic vector result proves only
`vector?`; the other three facts need a mutable-vector result. Negative controls
also cover false allocation-based proofs, missing declarations, absent/opposite
comparison answers, and binding identity through renames, lexical shadows,
foreign providers, provider-owned aliases and FFI names.

The final matrix checks all common and module cases against fixed expectations
and native output. Zero-, one-, two- and six-operand calls, unknown producers,
captured output, mutation, recursive reads, invalid outer arities and shadows
remain covered. Separate failures in each of three operand positions check
single-value enforcement and that later operands are not evaluated. Retained
vectors check content aliasing and independent mutation.

The source-free/cache fixture embeds all 156 common cases. It requires identical
output with empty stderr after source removal, isolated edits to each of the
eleven metadata/adapter files, and subsequent no-op reuse. One shared
final run includes constructor-result and trivial-let checks. The four folds
preserve their existing allocation elision; no new resource, instrumentation
or performance guarantee is inferred from the metadata.

## Batched string, bytes and immutable vector predicate migration

The schema and the runtime inventory cover all twelve declarations. Before
connecting the adapters, 150 new direct and first-class call observations
passed in native Racket and every Wasm configuration. They include zero and
several rest arguments, default and explicit fills, non-ASCII characters, the
byte boundary, invalid types, oversized lengths, and invalid first-class
arities. Each entry has a negative control for the opposite mutability.
Runtime source shows an allocating path for every entry, including conversions
that also have a reuse path.

The legacy and metadata queries agree for all 22 fold decisions. The compiler
regression compares the exact simplified code in 307 contexts after one and two
passes and with both debug settings. The legacy code digest also matched the
pre-migration run. Wrong arities, shadows, provider ownership and FFI names
remain covered. The new projections require the reviewed bindings, lowerings,
signature shapes and normal result types. Forged allocation annotations cannot
fill in a missing result proof.

The native control and all eight Wasm runs check 277 common cases. Module
configurations add 57 renamed and unrelated import cases. Captured output and
exceptions check the order of evaluated operands, including zero and multiple
values. Copy, alias and mutation checks exercise the retained operations. The
constructor-result suite separately checks rejection of malformed direct
constructor calls and the trivial-let suite checks single-value contexts.

The cache fixture embeds the same 277 cases, publishes its library, removes the
library source and executes an artifact-only consumer. Isolated edits cover
twelve metadata and adapter files, including the new shared signature inventory.
Build manifests establish actual rebuilds followed by zero-work reuse. Actual
program output is checked in every ordinary, separate, and source-free run.

## Arity and one normal result for fourteen constructors and conversions

The existing declarations supply positional arity and single-result facts for
fourteen more core bindings. Each of the 28 decisions agrees with the legacy
query. The test compares direct and tail-call argument packaging at zero, one,
two, three and six arguments. It also compares emitted Wasm with both proofs
enabled together and independently. The arity test still rejects mismatches
and the single-result test permits only the earlier `vector-ref` refinement.
Negative controls cover lexical and foreign names, provider ownership and FFI
overrides, including a core arity cached before an override.

The simplifier comparison covers 134 contexts, including trivial lets, unknown
operand producers, zero and multiple values, recursive reads, shadows, and
renamed imports. The native control and every Wasm run check 58 common
call cases. Module configurations add 15 cases using renamed core and
same-named foreign bindings. The size constructors exercise omitted and explicit
fills, and invalid fills still raise when the result is unused. Separate
constructor-result and trivial-let regressions check captured output, value
counts, and compile-time rejection of invalid direct calls.

The cache fixture embeds the 58 common cases and checks the actual output
after edits to each adapter. It also removes the dependency source and runs
an artifact-only consumer. The manifests verify rebuilds and subsequent
zero-work reuse.

## Arity, one normal result and deletion for seventeen unary predicates

The evidence suite verifies each declaration against its core Wasm helper and
the independent legacy queries. The helpers accept any one value and return
one boolean. The reviewed implementation of each helper consists of tag or
type tests, comparisons, and returns. Where the numeric helpers read flonum
payloads, those fields are immutable. They meet the existing deletion adapter's
requirements of one unrestricted argument, no allocation or effects, no
additional checks, and guaranteed completion.

The three adapters agree with the 51 legacy decisions. The comparison checks
one-argument permission and rejection at other arities, real renamed bindings,
lexical and foreign bindings with the same spelling, and provider and FFI
overrides. Changing one of the facts required for deletion must make comparison
fail for the affected call. The recursive IR comparison normalizes the generated
name of the initialization sentinel by its identity.

The native control and every Wasm run check 79 common call contexts. Native and
module configurations also check 19 cases with renamed imports, a re-export,
and an effectful foreign predicate returning two values. The shared cases cover
both boolean results, retained effects, zero and multiple operand values,
incorrect binder counts, and reads of uninitialized recursive bindings. The
source-free cache test executes the common cases from the published dependency's
artifacts after removing its source. Its build manifests establish recompilation
after isolated adapter edits followed by zero-work reuse.

## Syntax quotes, unary constant folding and repeatability

The original full-fold guard admitted `quote-syntax`. Its argument extractor
returned `#f` for that form, so both `(boolean? (quote-syntax marker))` and
`(not (quote-syntax marker))` folded to `#t` in module-free compilation. The
extractor now returns a list of genuine quoted datum operands or declines the
call. A list containing `#f` is a valid result. The focused regression checks
both expressions and the literal-false controls in native Racket and the eight
Wasm configurations. The two repro calls are direct top-level expressions,
which isolate the simplifier from syntax-literal lookup inside lifted modules.

The corrected compiler supplies the baseline for thirteen full-fold
permissions and their evaluator outcomes. The legacy and metadata paths agree
on 220 literal evaluations, 26 invalid arities, and simplified IR. The matrix
checks the same literal inputs through first-class Wasm calls and through direct
calls with simplification off and on. A wrong portable evaluator assignment is
also tested with a declaration that passes the schema checks.

The four new repeatability projections match the legacy whitelist in 28
simplifier contexts, with both debug settings and after one and two passes.
Character comparisons exercise the actual consumer while branching on
`boolean?`, `char?`, `string?`, or `symbol?`. The runtime cases check call
counts, value-count errors, uninitialized reads, and foreign predicates.
The common fold and repeatability observations also run from a published
dependency after its source is removed. Isolated edits to the adapters verify
cache rebuilds followed by zero-work repeats.

## Staged boolean-result and repeatability proofs for seventeen predicates

The baseline retained `boolean=?` when both operands called the same reviewed
predicate on the same variable. This occurred for all seventeen predicates.
The first stage enables a one-boolean normal-result proof for each entry.
Four comparisons fold at that point because their predicates already had
repeatability proofs. The other thirteen fold after the second stage admits the
reviewed lowerings to the repeatability adapter. For each stage, comparison
returns the old answer and accepts the expected false-to-true decisions.

Host checks require two ordered predicate calls before the folded boolean and
test each proof path independently. The new comparison cases cover equal and
distinct inputs, changing operands, lexical and foreign bindings, arity
failures, errors before subsequent operands run, and uninitialized recursive
reads. The native control and every Wasm run check 43 common contexts. Native
and module configurations also check nineteen renamed, re-exported or foreign
calls. The source-free fixture exercises the 43 common contexts from a published
dependency after removing its source. Its cache manifests verify rebuilds after
edits to the two adapters followed by zero-work repeats.

## Normal results and repeatability for character, string and symbol comparisons

The baseline captures 104 simplifier contexts, with both debug settings and one
and two passes. The twelve result proofs agree with the old primitive lists.
The thirteen repeatability decisions were compared in groups of six character
operations and seven string operations. All stages preserve the baseline IR.
The baseline includes ten comparisons whose inner call uses the wrong arity.
The original rule removes the comparison while leaving the arity errors in the
operand evaluation. Distinct bindings, effectful inputs and zero or multiple
operand values preserve the original comparison.

The runtime inventories cover the checked index path of `string-ref`, the
Unicode scalar check in `integer->char`, the host mapping calls for character
case, and the conditional allocation paths of append and interning. The
`string->symbol` proof relies on the table returning the interned symbol for
the same name. The string constructors and conversions supply equal content
on successful repeated calls. Full evaluation remains in the emitted rewrite.

The native control and every Wasm configuration assert 27 common comparison
cases. Native and module configurations also assert thirteen renamed imports.
The added declaration probes cover direct and first-class calls, scalar and
index boundaries, valid values, wrong types and arity errors. Zero-argument
`string-append` returns an immutable empty string in WebRacket and a mutable
empty string in native Racket. The fixture checks each result explicitly and
the declaration uses the shared `string` result kind. The common
comparison cases run from a published dependency with its source removed and
after isolated edits to the result and repeatability adapters.

## Arity and result counts for the reviewed operations and predicates

The baseline checked the nine character and string arities and eight existing
single-result proofs. Those seventeen decisions match the independent legacy
paths. The `string->symbol` repro `(lambda (s) (let ([x (string->symbol s)]) x))`
retained its forwarding binding in the old IR. The reviewed one-result proof
removes the binding and retains the complete interning call. Operand errors,
shadowed bindings, providers and FFI overrides have separate checks.

The 19 already approved unary predicates now supply fixed counts to SCC from
their signatures. The caller first checks deletion eligibility and single-valued,
initialized operands. The projection independently checks the unary shape and
the count of one. Invalid or unsupported shapes supply an unknown count. Fifty-seven
baseline IR contexts check zero, one and two binders. Ten guard cases compare
basic, Waddell and SCC lowering in both debug and simplification settings.

The baseline and final runtime matrix both exercise 75 added common cases and
13 added module cases, plus 45 additional first-class arity queries per
configuration. The 75 common cases also run from a published dependency with
its source removed and after isolated edits to the arity, single-result and
result-count adapters.

## Arithmetic arity and result proofs

The original compiler's ten arities and ten single-result answers match the
declarations. Both paths give the same result-type proofs in the seven numeric
and three bitwise cases. The last stage moves the conditional exact-integer
proofs for `add1` and `sub1`. Its negative controls remove the reviewed rewrite
rule or change the signature. Both edits block the conditional proof while the
numeric proof still applies.

The exact and inexact `bitwise-ior` repros exercise one and two simplifier passes.
The first drops the outer identity call. The other preserves its exact-integer
contract check. The host checks also exercise a fractional division result,
operand value counts, binding identity and unknown operand types.
The runtime matrix and inexact-regrouping regression compare observed values,
exactness, signed zero, divide-by-zero exceptions, and operand effect order.
The scaling regression checks the number of proof computations on growing
expressions.

The original compiler reported a zero-or-more arity for generic `bitwise-and`,
`bitwise-ior`, and `bitwise-xor`. Direct lowering rejected a zero-argument call.
First-class dispatch expected a rest-only Wasm entry with one parameter while
the runtime defined a mandatory operand and a rest parameter. The calling
convention fixes were verified separately before adopting the arithmetic
metadata. Both repros run in the full matrix and from published artifacts with
dependency sources removed. Cache checks cover edits to the arithmetic adapter
and the number runtime, with a warm repeat after each edit.

## Arithmetic folds

The 25 decisions were compared in three stages. The 14 identity and
annihilator decisions preserve single-value checks and operand evaluation. The
seven regrouping decisions preserve the distinction between exact integer
operands, unknown bitwise operands that still need runtime checks, and
possibly inexact numeric operands. The four constant-fold policies use the
same host operations and agree on exactness, signed zero, nonfinite results,
and refusal on bad arguments.

The regression includes the exact sum, inexact product, and constant and
partial division-by-zero repros. The runtime matrix compares direct literal
arithmetic to first-class calls. The inexact-regrouping regression also checks
rounding and exception order. The scaling test compares proof computations
on growing expressions and exercises wide bitwise calls and long constant runs.
The source-free fixture exercises the same arithmetic cases after removing
the published library's source. The cache regression checks the metadata and
fold adapter among its isolated edits.

## Pair and list arity, single-result and constructor proofs

The fourteen arities and fourteen single-result answers match the independent
legacy lookups. The first predicate stage compares ten decisions based on
fixed or arity-specific shape. The last stage compares the two `list?` decisions
that also require a proof about the final operand of `cons` or `list*`.
The conditional comparison shares one tail analysis between the two lookup
paths. It keeps the original recursive proper-list proof behavior for nested
constructor tails.

The host regression records the six minimal repros, compares one and two
simplifier passes, and checks both debug settings. The added cases distinguish
proof of false from an unknown tail and verify that unary `list*` forwards any
value. The runtime matrix compares direct and first-class calls at boundary
arities, proper and dotted results, bounds and arity errors, identities,
evaluation order, and renamed and foreign bindings. The separate compilation
fixture runs the common cases with the dependency source removed and checks
cache invalidation after edits to the declarations and adapters.

## Accessor selection from an immediate constructor

The three stages compared eleven box, vector and direct pair rules, twenty-two
fixed and indexed list rules, then three `rest` rules that also require
properness. Cases cover positive and empty arities, exact bounds, `list*`'s
final operand, unknown tails, renamed imports and lexical shadowing. Runtime
checks observe operand order, result identity, contracts and single-value
errors. The cache fixture also exercises these cases using published artifacts
with the dependency source removed.

The FFI regressions register `car` and `cons` independently and compile the
same expression with simplification enabled and disabled. Pass dumps verify
that the foreign call survives. The two runtime outputs distinguish a foreign
`car` returning true from a foreign `cons` returning a nonpair, and include
first-class calls and quoted pairs. The naming checks cover split, monolithic,
and explicit FFI sidecar builds.

## List call arities, result proofs and folds

The baseline checks ten arities and records the old one-result answers and
simplified forms. All ten arities and the two existing single-result answers
for `memq` and `memv` agree. The thirteen folds preserve the simplified form
over one and two passes, with debug instrumentation enabled and disabled.
Unknown operand counts, supplied comparators, lexical bindings, provider
aliases, and FFI collisions exercise refusal to rewrite.

The other eight calls have one normal result in the reviewed Wasm helpers.
`$append` returns the empty list, the original tail, or the accumulator after
prefix copying. The search helpers return a matching tail or association pair,
or false. `$remove` returns the original list or the rebuilt prefix with its
tail, and `$remq` and `$remv` delegate to it. Comparator results stay inside the
runtime helpers. The two trivial-let repros verify that metadata removes the
binding around `append` and `member` while keeping the applications.

The runtime matrix compares direct and first-class calls to native Racket.
It covers the repros, operand and callback order, final-tail identity, malformed
lists, bad comparators on empty lists, shadowed names, and value-count errors.
The validator distinguishes `append`'s final argument from the preceding rest
arguments. A deliberately false declaration requiring a list in the final
position fails on a successful call with a non-list tail.
The cache fixture embeds the common cases, removes the library source after
publication, and checks reuse and invalidation for the declarations and adapters.

## Comparison call arities, results and folds

The two runtime repros are `(string=? "a" "b" 42)` and `(< 2 1 'bad)`.
The original Wasm helpers returned `#f` as soon as the first pair failed,
before reaching the third argument. The corrected helpers continue validating
the remaining arguments after the outcome is determined. The numeric equality
path accepts complex numbers, and the four ordering paths require real
numbers. The first 39 observations in the focused regression cover the
repros, first-class equivalents, and well-typed tails whose comparison still
returns `#f`.

The full matrix also exposed a direct unary call bug. `(bytes=? #f)`,
`(bytes<? #f)`, and `(bytes>? #f)` returned `#t` in the committed compiler.
The lowering emitted a constant result after operand evaluation, bypassing the
type check. The three direct calls now supply an empty rest list to the runtime
entry point, which validates the operand. Twelve additional observations cover
direct and first-class calls, valid operands, and a single operand effect on both
normal and exceptional paths.

The migration captured the independent legacy answers with the runtime fix
in place. It then compared twelve arities, twelve single-result proofs,
twelve boolean-result proofs, nine literal fold policies and four typed
partial rules. Eight single-result answers matched and four were refined.
All twelve boolean-result proofs refine unknown. Both fold paths agree on
success and refusal, including invalid argument types and false results.
The simplifier regression checks the `string=?` trivial-let repro, retained
operand evaluation, and lexical, provider and FFI ownership boundaries.

The comparison batch checked 1,761 observations and 470 first-class arity queries
in each of the eight Wasm configurations. The cases include renamed bindings,
operand value-count errors, NaN, signed zeros, and integers near the precision
boundary for flonums.
The source-free fixture exercises the repros and verifies no-op reuse after
the dependency library source is removed. The cache editing checks cover
the compiler, the comparison declarations and adapters, and the four
affected runtime source files.

## Collection arities, results and quoted accessors

The baseline had exact arity agreement for all twenty operations. It kept the
bindings in the `unbox` and `vector-empty?` trivial-let repros. The metadata
path removes those bindings and retains their applications. The other eighteen
single-result decisions match the legacy answers, and `vector-empty?` supplies
the one new boolean-result proof. The runtime cases check arguments that raise
and check that a shadowed accessor can still return multiple values.

First-class calls to `subbytes`, `vector-copy!`, `bytes-copy!`, `string-set!`,
and `bytes-set!` reported “primitive procedure code does not match its arity shape.”
Their runtime functions had the correct parameters and lacked the explicit
function types that first-class dispatch checks. Focused repros cover the
defaulted calls and the two setters. The shared fixture also covers explicit
bounds, overlapping copies in both directions, immutable destinations, and
argument evaluation order. These cases run in the full matrix and through
source-free artifacts.

The seven literal rules retain the original value or refusal. The host checks
compare printed intermediate code in legacy, comparison and metadata modes.
The controls include a false vector element, a supplementary Unicode character,
wrong container types, syntax quotes, and negative, inexact or oversized
indices. Constructor folds and same-spelled provider or FFI bindings have
separate controls. The cache regression checks edits to the declarations,
adapters, compiler, and the affected vector, string and byte-string runtime files.

The collection batch checked 2,031 observations and 570 first-class arity
queries against the native control in each Wasm configuration. Its shared fixture contributes
85 focused cases to each configuration and three renamed-import cases to each
module configuration.

## Composed pair selectors and quoted pair and list accessors

The arity and single-result stages each compare 21 composed selectors with the
legacy compiler. They agree on arity one and one result on normal return. The
runtime evidence confirms that all 21 entry points declare `$Prim1`. The
runtime probes use dotted pairs, a false result, a selected pair, and an
invalid value at each level of access. They exercise direct and first-class
calls, incorrect arities, and renamed imports.

The literal stage compares all ten migrated folds and their refusals across
legacy, comparison, and metadata modes. The repros include a dotted tail
selected by `cddr`, a false element selected by `list-ref`, and an invalid
`caar`. An improper quoted list with an accessible prefix exercises a
deliberately conservative fold refusal. Other controls cover syntax quotes,
invalid indices, constructor operand order and value counts, lexical shadows,
and provider or FFI bindings with the same spelling.

The pair-selector batch checked 2,355 observations and 675 first-class arity
queries against the native control in each Wasm configuration. Its shared fixture added
32 focused cases to each configuration and three renamed-import cases to each
module configuration. The same cases run through a published dependency
whose source has been removed. The cache regression checks edits to the
compiler, the declarations, and all three adapters used by this batch.

## Ordered character, string and byte-string comparisons

The Wasm baseline returned true for `(char<? #\a #\c #\b)` and
`(char-ci<? #\A #\c #\B)`. Both loops compared later arguments with the
first character. The shared character loop now advances to the previous
argument after each pair. The baseline also returned false on
`(char-ci=? #\a #\b #f)` and `(string<? "b" "a" #f)`. The case-insensitive
character loop and four string ordering loops now remember the comparison
result while walking the remaining arguments for contract checks.

The comparisons adopt 15 arities and 11 legacy-equivalent single-result
proofs first, then four refined single-result proofs and 15 boolean-result
proofs. The IR tests compare all four string ordering calls before and after
the trivial-let simplification and check that all calls survive. The fold
stage compares the four existing evaluators on successful true and false
results, invalid types, and wrong arities. The comparison mode checks each
decision against its independent legacy answer.

The shared tests exercise the repros in direct and first-class calls, along
with ordered and out-of-order chains, unsigned byte and Unicode scalar
ordering, renamed bindings, operand evaluation order, and multiple-value
operand errors. The ordered-comparison batch compared 2,580 observations and
750 first-class arity queries with the native control in each Wasm
configuration. The same repros run from a published dependency whose source has
been removed. The cache regression checks edits to the declarations, compiler,
adapters, and the affected runtime helpers.

## Mutability and hash predicates

The first stage compares sixteen unary arities and sixteen single-result
proofs with the independent compiler lookups. The runtime evidence checks all
sixteen `$Prim1` interfaces. The second stage adopts sixteen boolean-result
proofs. The four hash-kind signatures require the new `hash` type. The
validator identifies hash arguments independently and rejects a declaration
that gives `hash-eq?` a box argument. An invalid argument still raises when
its result is unused, and an effectful argument is evaluated once.

The third stage compares the nine literal permissions and their intermediate
code in legacy, comparison, and metadata modes. The repros cover a folded
false result, syntax-quote refusal, a retained constructor length check,
and an unused hash-kind check. Other controls cover lexical shadows,
same-named providers and FFI calls, and a predicate without literal-fold
permission.

The runtime matrix covers direct and first-class calls on all four mutable
and immutable hash kinds, non-hash values, and the corresponding collection
mutability cases. Each Wasm configuration checks 2,872 observations and 830
first-class arity queries against native Racket. Its module fixtures use the supported `webracket/primitives`
exports for the mutability predicates and compare them with
`racket/mutability` on native Racket. The source-free regression executes the
repros from a published dependency with its source removed. Cache checks
cover edits to the declarations, compiler, and arity, result, and fold adapters.

## Hash construction, mutation, and lookup

The arity stage checks all 24 decisions against the independent lookup and the
actual Wasm function types. The optional direct forms still pad omitted
operands with `$missing`. The 22 single-result decisions include 15 matching
proofs and seven previously unknown results. The simplifier tests compare
trivial-let IR for each refinement, verifying that the call survives and the
redundant binding disappears. Both lookup calls retain their single-value
checks in the IR. The final stage adds the two boolean-result proofs.

The baseline checked the odd constructor calls and the zero- and two-value
fallbacks through direct and first-class calls. Odd calls raised after recording
all operand effects, and the fallbacks reached their receiver exactly once per
call. A forced single-result signature for either three-argument lookup fails
validation. The tests also reject an immutable result declaration for
`hash-copy`, check copy isolation and mutation, and observe a custom equality
hook even when the result of `hash-has-key?` is unused. A `hash-clear` result
can reuse an empty table, so its native identity comparison allows reuse.

The full matrix checks 3,210 observations and 950 arity queries per
configuration. Each of the eight Wasm runs agrees with the native control on
all 338 hash observations, including 122 contract exceptions and 70 arity
exceptions.

The baseline exposed a separate Wasm trap in `(hash-empty? (hashalw))`.
The runtime dispatch now reads the count for the immutable `equal-always?`
representation. The regression exercises both an empty and a populated
table. The source-free fixture includes the hash contexts, and cache
invalidation covers the changed runtime helper and the three adapters.
All 38 hash contexts pass with the published dependency's source removed.
The source-free build compiles one new consumer and its warm rerun performs
zero build work. The cache suite checks 24 input edits and compares the
complete runtime output after cold, warm, and source-free builds.

## Unicode classification, graphemes, and UTF-8 lengths

All 19 arities and 18 single-result proofs agree with the independent
compiler lookup. The comparison checks the Wasm entry points and the
`$missing` padding for the optional direct calls. The final stage adds
boolean-result proofs for the twelve unary classification predicates.
The simplifier tests retain both the grapheme step's single-value check and
the argument checks of unused character and length calls. The validator
rejects a one-result signature for `char-grapheme-step` and an integer-only
result for `bytes-utf-8-length`.

| Call | Native Racket 9.3.0.2 | WebRacket baseline |
| --- | --- | --- |
| `(char-grapheme-break-property #\uFE0F)` | `Extend` | `Other` |
| `(string-grapheme-span "a\uFE0Fx" 0)` | `2` | `1` |
| `(char-numeric? #\uF96B)` | `#t` | `#f` |
| `(bytes-utf-8-length (bytes #xC3 #xA9) #f 0 1)` | `#f` | `1` |

The first two calls exercise the same gap in the runtime grapheme property
table. The numeric predicate uses JavaScript's Unicode general category
`Number`, while native Racket uses the numeric-type property. The byte-length
baseline also exposed a slice bound check that permits a continuation byte
at the exclusive end. The repros check the recorded native and Wasm results
through direct and first-class calls. Streaming tests feed back each
runtime's own grapheme state and compare boundary flags and the zero-state
sentinel.

The full matrix checks 3,473 observations and 1,045 arity queries per
configuration. Each of the eight Wasm runs checks 263 Unicode observations,
including 60 contract exceptions and 71 arity exceptions, alongside the
focused repros. The focused transcripts match the pre-migration baseline
byte for byte.

The source-free regression checks all 23 Unicode contexts with a published
dependency's source removed. It compiles one new consumer and the warm rerun
performs zero build work. All 24 cache-invalidation edits recompile and
produce the same runtime transcript.

## Numeric predicate arities and results

The original Wasm runtime trapped on `(even? 2147483648.0)` and
`(odd? 2147483649.0)` in both runtime modes. The flonum path converted its
operand to a signed 32-bit integer, and `odd?` called that same path. Native
Racket returned `#t` in both cases. Both Wasm runtimes now return `#t` using
the exact half test. The regression exercises both direct and first-class
calls, negative bounds, signed zero, values around 2^53, the largest finite
flonum, and contract errors on nonintegers.

All 19 arities agree with the legacy lookup and the checked Wasm entry points.
Ten single-result proofs agree with legacy reflection. The other nine replace
unknown results and let the simplifier remove forwarding bindings while
retaining the calls. All 19 boolean-result proofs also replace unknown results.
Comparison mode returns the legacy answers. The test checks renamed core
bindings, provider aliases, FFI collisions, and the four existing folds. The
new declarations leave the effects, allocation, raising, and termination
fields unknown.

After the parity fix, the focused numeric matrix captured 308 observations and
95 first-class arity queries for each module-free configuration. Ordinary
module configurations cover 294 observations and 90 arity queries.
`fixnum-for-every-system?` has runtime coverage through the module-free compiler,
and the native control uses `racket/fixnum`. The ordinary module compiler rejects
the private provider for this import. A separate-compilation probe of the public
`racket/fixnum` module reaches an unsupported `fxvector-length` binding. The focused
Wasm output before and after the metadata migration agrees byte for byte in all
eight configurations.

The full matrix passed the native control and all eight Wasm configurations.
The native and module-free configurations each checked 3,781 observations and
1,140 first-class arity queries. Each ordinary module configuration checked
3,767 observations and 1,135 arity queries. The validator rejected an
exact-integer-only signature for `even?` and a nonboolean result for `odd?`.

The cache fixture exercises the 17 module contexts, including both parity
reproducers, after deleting the published library's source. The artifact-only
build compiles one new consumer, and the warm build performs zero build work.
All 24 compiler and runtime input edits invalidate the expected caches, and the
102 executions produce identical output, including the source-free runs.

## Division, roots, rounding, and bit operations

The original Wasm runtime returned `-536870912` for `(quotient -536870912 -1)`
and the same quotient with a zero remainder for `quotient/remainder`. The
fast paths tried to tag a result outside the fixnum range. Both now return
the exact bignum `536870912`. Native Racket and both Wasm runtimes agree on
the quotient and the two-value result.

A separate mixed-division probe found that `(quotient 536870912 2.0)` returns
`268435456.0` in native Racket. The Wasm inexact path rejects the bignum as
an argument.

The negative root paths returned NaN for `(integer-sqrt -9)` and two NaNs for
`(integer-sqrt/remainder -9)`. The fixed paths return `0+3i`, with an exact
zero remainder in the paired call. The checks include direct and first-class
calls, the smallest fixnum, a negative bignum, the signed imaginary zero in
an inexact remainder, signed input zero, and noninteger contracts.

All 24 arities agree with the independent compiler lookup and the checked
Wasm entry points. Reflection supplies the legacy arities for `numerator`
and `denominator`. Of the 22 single-result proofs, twelve replace unknown
legacy results. The boolean proof for `bitwise-bit-set?` also replaces an
unknown result. Comparison
mode returns the legacy answers, and the two paired calls still raise in
single-value contexts.

The focused suite exercises 388 observations, 120 first-class arity queries,
and 23 module-free or 28 module contexts. Each migration stage matches the
post-fix baseline byte for byte in all eight Wasm configurations. The full
matrix passes the native control and all eight Wasm configurations. The
native and module-free runs each check 4,169 observations and 1,260
first-class arity queries. The module runs each check 4,155 observations
and 1,255 first-class arity queries. The existing number-tower suite
requires exact zero from WebRacket for `(lcm 0 0.0)`. The Racket CS reference
used for this run returns `0.0`.

The cache fixture exercises the 28 module contexts after deleting the
published library's source. The artifact-only build compiles one new
consumer. All 24 compiler and runtime input edits trigger recompilation.
The 26 warm separate builds, including the source-free rerun, perform zero
build work. All 102 executions return identical output.

## Exactness, conversion, complex numbers, and elementary math

The legacy arity lookup and the checked Wasm entry points agree on 26 call
shapes, including the two arities of `log` and `atan`. The 26 normal-result
proofs refine sixteen unknown legacy answers, and five predicates have a
boolean normal result. Comparison returns the legacy answers. The active
proofs require a resolved core binding.

The original exactness predicates returned false for a nonnumber.
`inexact-real?` also returned false for NaN. The checked exactness predicates
now raise on a nonnumber, and `inexact-real?` recognizes all flonums.
`nan?` and `infinite?` originally skipped exact noninteger rationals and
treated all immediates as numbers. Both now return false for exact reals
and raise on nonreals.

The two-argument `atan` originally returned inexact zero at the exact
origin and for an exact zero y coordinate on the positive axis. It now
raises a divide-by-zero exception for `(atan 0 0)` and returns exact zero for
`(atan 0 1)` and `(atan 0 0.0)`. The checks distinguish direct and first-class
calls, signed zero, nonreal coordinates, and argument evaluation order.

All three stages match the corrected baseline byte for byte in all eight
Wasm configurations. The single-result refinements remove fifteen
forwarding bindings with canonical bootstrap identifiers, counting both call
shapes of `log` and `atan`. The unbound bootstrap names `magnitude`,
`angle`, and `conjugate` keep their forwarding bindings.

The original module bridge could link neither the direct nor the renamed
Racket import of `rationalize`. Its primitive database now registers the
existing two-argument Wasm function as ordered. Both import forms return
exact `1/3` in the focused module checks and after recovery from the
published artifacts with the dependency source deleted.

The full matrix passes the native control and all eight Wasm configurations
with zero metadata failures. The native and module-free runs each check
4,633 observations and 1,390 first-class arity queries. The module runs each
check 4,619 observations and 1,385 first-class arity queries. The four Wasm
transcripts match byte for byte within each compilation mode.

All 25 compiler and runtime input edits, including the primitive database
edit, trigger rebuilds. The 27 warm separate builds do zero work, and all
106 executions produce identical output. The artifact-only build compiles
one new consumer, and its warm rerun does zero work.

## Checked fixnum arities and results

The batch adopts 24 arities, 24 single-result proofs, and five boolean-result
proofs. All 24 arities agree with the independent legacy lookup. The two
zero-argument bound queries refine unknown legacy counts to one result.
The five comparison result proofs establish one boolean on normal return.
The host evidence checks the Wasm signatures of the public entries and their
binary specializations. Rename, shadowing, provider, and FFI checks exercise
binding ownership.

The baseline reproduced four classes of runtime failures. Variadic subtraction
grouped later operands incorrectly. Several first-class calls did not have the
Wasm type their advertised arity required. Some fixnum operations accepted
tagged non-fixnums, or stopped validating after the first false comparison.
Absolute value, division of the smallest fixnum by `-1`, and checked shifts
could wrap or ignore invalid shift counts. The fixtures exercise those cases
through direct and first-class calls and check operand order through contract
and overflow failures.

The native control uses its own bounds for relative overflow and shift cases.
For raw query observations it models the signed 30-bit target independently.
The cache fixture uses the same regressions in a dependency recovered from
published artifacts and includes an edit to the fixnum runtime.
Ordinary module checks use `racket/fixnum`. The source-free fixture imports
the operations from `webracket/primitives`. A separate build importing the
native `racket/fixnum` module reaches the unsupported `fxvector-length`
binding on both the legacy and migrated compilers.

The focused checks compare 324 observations and 120 first-class arity queries
in each Wasm configuration. All four stages reproduce the post-fix legacy
output byte for byte. The full matrix passes the native control and all eight
Wasm configurations with zero metadata failures. The native and module-free
runs each check 4,957 observations and 1,510 first-class arity queries. The
ordinary module runs each check 4,943 observations and 1,505 arity queries.
The four Wasm transcripts match byte for byte within each compilation mode.

All 26 compiler and runtime input edits invalidate
both caches. The 28 warm separate builds do zero work, and all 110 executions
produce identical output. The artifact-only build compiles one new consumer
and reuses the published dependency.

## Checked scalar flonum arities and results

The batch adopts 30 arities, 30 single-result proofs, and five boolean-result
proofs. All 30 arities agree with the legacy lookup. Twelve operations refine
an unknown legacy result count to one after checking their Wasm signatures
and normal returns. Rename, shadowing, provider, and FFI cases test which
bindings can use the proofs.

The baseline reproduced unchecked unary arithmetic, incorrectly grouped
subtraction and addition, and mismatched first-class Wasm entry points.
The regression probes check direct and first-class calls, operand order,
contract errors after a false comparison, NaN, and the sign of zero.
They compare exact integer outputs for wide conversions and bit fields,
including the sign bit of `-0.0` extracted as the unsigned integer
`9223372036854775808`.

The published-artifact fixture exercises renamed arithmetic and comparisons
alongside the two exact conversions and a 64-bit bit field. It denies both
the application dependency's source and the native `racket/flonum` sources.
The cache fixture covers changes to the compiler, its metadata adapters,
and the flonum runtime.

The focused checks compare 463 observations and 150 first-class arity queries
in each Wasm configuration. Each stage matches the corrected legacy output
byte for byte. The full matrix checks 48,724 observations and 1,118 flonum
contexts across native Racket and eight Wasm configurations with zero metadata
failures. The Wasm transcripts match within each compilation mode across both
runtimes and simplification settings. The fixture evaluates probe groups in
separate functions to keep the unsimplified module within V8's code-size limit.

The source-free build compiles one new consumer. Removing two published Wasm
files exercises recovery of both artifacts, and the warm builds perform zero
work. The Node and Chromium checks read the exact output from the source-free
consumer.

All 27 compiler and runtime input edits invalidate both caches. The ordinary
cache records 28 writes and 28 subsequent hits. The 29 warm separate builds
perform zero work. All 114 Node executions in the cache regression produce
identical output.

## Text conversion and identifier operations

The batch adopts 20 arities, 20 single-result proofs, and four boolean-result
proofs. All 20 arities agree with the independent legacy lookup. Four entries
refine an unknown legacy result count to one after checking their Wasm entry
points and normal returns. The simplifier tests exercise single-value
forwarding for `bytes-append*`, `string-append*`, `string->bytes/locale`, and
`string->uninterned-symbol`. Renamed, local, provider-owned and FFI bindings
exercise the ownership checks.

The baseline reproduced 15 failures in every Wasm configuration. The
regressions cover optional argument padding and dispatch, invalid replacement
bytes and bounds, mutable conversion results, contract errors after a false
comparison, and stable identifier names. The module checks also cover the
`string-append*` provider's handling of the final list. Empty concatenations
exercise the target's shared immutable results. The `gensym` observations
check type and identity and the contexts check the prefix.

The focused checks compare 287 observations and 100 first-class arity queries
per configuration. Each comparison and adoption stage matches the corrected
legacy output byte for byte. The full matrix passes 51,307 observations and
366 text contexts with zero metadata failures across native Racket and eight
Wasm configurations. Chromium loads all 18 Wasm files and produces the
expected output in the separately compiled text probe.

All 29 compiler and runtime input edits invalidate both caches. The ordinary
cache records 30 writes and 30 subsequent hits, and all 32 warm separate
builds perform zero work. All 124 Node executions produce identical output.
The source-free build compiles one new consumer. After removing the published
library Wasm, a fresh build recovers the library from its expansion artifact
and compiles the consumer. Its next build performs zero work.

## Core port operations

The declarations match all 26 legacy argument arities and nine existing
single-result proofs. The other 16 single-result proofs and eight boolean-result
proofs refine unknown legacy answers. The comparison path keeps the independent
legacy answer and checks the declared differences. The runtime evidence verifies
the public Wasm entry-point types and the three values of `port-next-location`.

The baseline reproduced EOF readiness returning false and mutation of the
`get-output-bytes` snapshot raising a contract error in both runtimes. The
regressions exercise direct and first-class calls, invalid and closed input
ports, incomplete UTF-8, snapshot mutation and independence, slicing and reset.
The location probe explicitly enables line counting. Reading `λ` moves the
position from 1 to 2 in WebRacket and Racket 9.3.0.2.

The `string-port?` probes check the target's false result for a non-port and the
native control's contract error for the same argument.

The matrix also checks peeking and reading, restoration of the current
parameters, a single-variable binding of the three location values, and
renamed and shadowed bindings. The focused comparison produces identical
output in legacy, comparison and metadata modes across 293 observations per
configuration. The full matrix passes 53,809 observations and 195 port
contexts across native Racket and eight Wasm configurations.

The cache regression reuses the module cases with the dependency source
removed and checks invalidation after edits to the port runtime along with
the metadata and its adapters. All 30 edits invalidate both caches. The
ordinary cache records 31 writes and 31 hits, and all 33 warm separate
builds perform zero work. The source-free build compiles one new consumer.
Deleting the published Wasm adds one recovery and brings the total to two
compilations. All 128 Node executions produce identical output.

## Bulk port I/O and capabilities

The batch compares 24 arities and six existing single-result proofs with
the legacy tables. Eighteen single-result proofs and six boolean proofs
refine previously unknown answers. The entry-point checks distinguish the
public two-through-six argument range of the avail peek calls from their
rest-list Wasm calling convention.

In the baseline, `read-bytes-line` rejected malformed UTF-8, the string
peek paths used character skips, and six bulk peek operations read from
closed in-memory ports. The repros check the raw bytes and the next unread
byte, offsets at and inside a multibyte character, and the exceptions from
positive-length peeks. Zero-length peeks still return an empty result or
zero. The line tests include all five separators, custom input ports, and
lines long enough to grow the byte buffer.

The observer accounts for WebRacket's shared empty read and peek results
and its immutable `read-line` results. Memory ports support progress
events and atomic byte writes. The port tests also check destination slices, source
position, first-class arities, and the one-value check on custom writers.

The focused comparison produces identical output for 315 observations per
configuration in legacy, comparison and metadata modes. Native Racket and
eight Wasm configurations pass 56,644 observations and 191 bulk port
contexts with zero metadata failures.

The focused cache run checks the metadata, the three adapters, and the port
runtime. Each of the five edits invalidates both caches, and all eight warm
separate builds perform zero work. With dependency source removed, the build
compiles only the consumer. Removing the library Wasm triggers one recovery
and two compilations. All 28 Node executions produce identical output.

## Lexical path operations

The path batch compares 29 argument arities and 14 existing single-result
proofs with the legacy lookups. Fourteen single-result proofs and eight
boolean proofs refine unknown answers. The comparison path keeps the legacy
answers for those refinements. The declaration for `split-path` records three
normal results, and only its argument arity crosses an adapter.

The committed compiler differed from native Racket on 65 of 381 observations
in each Wasm runtime. The regressions cover mutable conversion results,
first-class optional arguments to `bytes->path-element`, conventional Windows
roots, path-element encoding, trailing separators, and extension lookup.
They also check replacement characters in decoded paths and the identity of
an already clean path. The expanded focused replay matches all 427 native
observations in each runtime in legacy, comparison, and metadata modes.

The ordinary module bridge uses the compiled binding owner to route
`path-string?`, `path-replace-extension`, and `path-add-extension` to the core.
A mixed group retains the private provider for its other bindings. The
compiled host import metadata continues to identify the native owner.

Native Racket and eight Wasm configurations pass 61,252 observations,
224 path contexts, and 19,375 first-class arity queries with zero metadata
failures.

The focused cache run edits the metadata, the three adapters, the path
runtime, and the module extractor in turn. Each edit causes an ordinary
cache miss and a separate rebuild. Nine warm separate builds perform zero
work. The source-free consumer compiles once, and removing the published
Wasm adds one recovery and brings recompilations to two. All 32 Node
executions produce byte-identical output.

## Immutable treelist operations

The baseline at `b4830d26ef` used Racket 9.3.0.2. Each Wasm configuration
disagreed with Racket on 25 observations. Six operations skipped callback arity
checks for empty inputs, and six used callback results without checking how
many values were returned. The native WebRacket façade also rejected the
one-argument form of `make-treelist`, which uses `#f` for the fill value.

The suite keeps the minimal callback and constructor repros, exercises
first-class optional and variadic calls, and checks left-to-right traversal
and short-circuiting. It also checks treelist persistence at branch
boundaries and verifies that a vector produced from a treelist is a
mutable copy. `treelist-split-at` still returns two values, and a
single-value binding raises an arity exception.

The structural declarations supply 28 arities, 27 single-result proofs,
and two boolean proofs. The callback declarations supply seven arities,
seven single-result proofs, and one boolean proof. All 35 arities agree with
the legacy tables and the Wasm entry-point types. All 34 single-result and
three boolean-result proofs refine unknown legacy answers.

At each migration stage, the focused replay produced identical output in
legacy, comparison, and metadata modes. Each Wasm runtime matched the
347 module-free and 349 module observations from Racket 9.3.0.2.
The native reference uses explicit definitions for WebRacket's default fill
and `treelist-split-at` alongside the `racket/treelist` exports.
The full matrix passed 65,293 observations, 253 treelist contexts, and
20,950 first-class arity queries across the native run and eight Wasm
configurations, with zero metadata failures.

The focused cache run edited the metadata, the three adapters, and the list
and treelist runtime files in isolation. Each of the six edits caused an
ordinary cache miss and a separate rebuild. All nine warm separate builds
did zero work. With its dependency source removed, the consumer built and
ran after one compilation. Removing the library Wasm caused one recovery
and two compilations. All 32 Node runs produced identical output.

## Ordinary vector operations

The baseline at `9893e52c74` used Racket 9.3.0.2. Each module-free Wasm runtime
matched 293 of 324 observations. Twenty-four mismatches came from skipped
callback arity checks, unchecked callback result counts, stale vector reads,
and `vector-member`'s handling of truthy comparator results. The module
probes matched 273 of 326 observations, including every callback case.
The native vector-slice provider raised an `unsafe-vector-copy` error.
The module-free probes also found that
`vector-split-at-right` returned the two vectors in reverse order.

All 26 declared arities agree with the independent legacy lookup and the
Wasm entry-point types. Four single-result proofs agree with legacy answers
and 19 refine unknown answers. The three multi-value operations contribute
argument arities. The comparison path uses the legacy result proof when
checking each refinement.

After the four callback fixes, each module-free runtime matched 317 of
324 observations. Both migration stages produced identical output in legacy,
comparison, and metadata modes. The full matrix reported eight failing
Wasm configurations because of the two slice bugs. Rechecking the saved
outputs isolated those mismatches and verified the remaining comparisons
across 68,749 observations and 22,120 first-class arity queries, with zero
metadata failures. The identity checks account for Racket CS sharing empty
mutable vectors on `vector-map` results and still check the destination
identity returned by `vector-map!`.

The focused cache run covered the callback, extension, and conversion cases. Its six edits
invalidated both caches, and all nine warm separate builds did zero work.
With the library source removed, the consumer built and ran after one
compilation. Deleting the library Wasm caused one recovery and two
compilations. All 32 Node runs produced identical output.

## Equality and hash traversal

The baseline at `8accb833df` used Racket 9.3.0.2. Of 16 focused
observations, three matched native Racket in each module-free runtime and
nine matched in each module runtime. The repros cover reversed
`vector-split-at-right` results, the missing `unsafe-vector-copy` used by
the native vector provider, both first-class `hash->list` arities, and
missing callback result-count checks before consuming or storing values.

The matrix exposed two additional issues. Public hash iterators
were lowered to helpers using private cursors in ordinary module builds.
An immutable table then exposed a private cursor in a direct call, and a
direct `hash-iterate-key+value` with an invalid position trapped in the
private helper. Public calls now use their checked entry points. The
`hash-keys-subset?` runtime and host façade now enforce matching key
comparisons, including for empty tables.

The first stage adopts 18 arities, 17 single-result proofs, and five
boolean-result proofs. The second stage adopts eight arities and eight
single-result proofs. All 26 arities agree with the independent lookup and
Wasm entry-point types. Six single-result proofs agree with legacy answers
and 19 refine unknown answers. The five boolean proofs refine unknown
answers. `hash-iterate-key+value` contributes only an arity.

The focused replay matched all 16 observations in every Wasm
configuration after the fixes. Each adoption stage produced identical
output in legacy, comparison, and metadata modes. The full matrix checked
72,196 observations, 280 named hash traversal contexts, 290 named
vector contexts, and 23,290 first-class arity queries across the native
run and eight Wasm configurations. Metadata validation reported zero
failures.

The focused cache checks edited twelve inputs in isolated copies. Each
of the eleven compiler and runtime edits caused an ordinary cache miss
and sixteen separate Wasm compilations. The primitive façade comment
edit caused an ordinary cache miss and five separate expansions. The
separate build reused its Wasm and link output. All fifteen warm separate
builds reported zero work, and all sixty Node outputs matched byte for byte.

With the library source removed, the artifact-only build compiled and ran
the new consumer in one compilation. Removing the library Wasm recovered
the library and the `in-hash` checker from their published expansion
artifacts. Recovery compiled those two modules and the consumer. Both
warm source-free builds reported zero work, and their output matched the
cold runs byte for byte.

Hash codes and valid iterator positions are compared by their type and
tested through consistency and lookup probes. Hash filters can share an
unchanged immutable table. The matrix checks their contents, comparison
mode, and mutability, including for mutable inputs. It records the
existing `equal-always?` difference on two distinct immutable hashes as
an explicit target observation, whose result still satisfies the
boolean proof.

WebRacket accepts the optional `try-order?` argument without sorting.
The ordering diagnostic returned `(a b c m z)` in native Racket and
a different order in each WebRacket configuration. In Racket 9.3.0.2,
an ordered `hash-for-each` can also forward the last callback result.
The shared probe for the optional argument uses a void-returning callback. Separate
checks cover zero and multiple callback values and WebRacket's void
result.

## Base, contract, and reader exceptions

The baseline at `221547f74a` used Racket 9.3.0.2. Each Wasm
configuration disagreed with native Racket on all 88 focused
observations. The 22 constructor names accepted invalid continuation
marks and kept the mutable message supplied by the caller. Direct calls
and first-class calls exposed both differences.

The checked constructors now validate their inputs before taking an
immutable message snapshot. Reader-error helpers and the legacy
standard-library error paths pass captured marks to the constructors.
The regression cases also check subtype predicates, renamed bindings,
source locations, and argument errors that must survive simplification.

The first stage adopts 27 argument arities, 27 single-result proofs, and
eight boolean-result proofs for base and contract exceptions. The second
stage adopts ten arities, ten single-result proofs, and three boolean
proofs for reader exceptions. All 37 arities agree with the independent
legacy lookup and the Wasm entry-point types. Eleven single-result
proofs agree with legacy answers and 26 refine unknown answers. The
eleven boolean proofs refine unknown answers.

Both stages produced identical focused outputs in legacy, comparison,
and metadata modes. Each Wasm configuration matched the 88 observations
from native Racket.

The full matrix covered native Racket and eight Wasm configurations.
It checked 76,318 observations, 24,955 first-class arity queries, and
878 named exception contexts. Metadata validation reported zero
failures.

The module matrix also exposed a list-provider contract gap. The
`member`, `assoc`, and `remove` functions accepted a nonprocedure or a
unary procedure on an empty list. Six regression cases exercise the provider
bindings directly. Valid binary comparators are checked on empty and
nonempty lists.

Focused cache checks edited the metadata table, the three adapter
modules, the exception runtime, and the legacy exception helpers in
isolated installations. Every edit caused an ordinary cache miss and
three separate Wasm compilations. The warm separate builds reported
zero expansions, compilations, assemblies, and links. All 40 Node
outputs matched the expected results across these two cache runs.

After the dependency source was removed, the consumer caught the
published library's reader exception with the expected fields. The
artifact-only build compiled just the consumer. Deleting the library
Wasm forced recovery of the library from its published expansion artifact
and compiled both the library and the consumer. Both warm builds reported
zero compilation work. All eight combined-fixture runs, including the
ordinary and separate builds with source available, produced identical
output.

## Filesystem, network, syntax, and other failure exceptions

The baseline at `a90b51aa6b` used Racket 9.3.0.2. None of the 100
constructor observations that could run matched native Racket in
any of the four Wasm configurations. The working constructor names
accepted invalid continuation marks and kept the caller's mutable
message. In module-free builds all three missing filesystem bindings
raised unbound-variable exceptions. Ordinary modules could call the
constructor alias, while the predicate and accessor raised the same
exception. The compiler's primitive registry omitted all three names.

The runtime and registration fixes matched all 107 focused results in
each configuration before adopting metadata. The 44 arities agree with
legacy reflection and the Wasm entry-point types. Nine single-result
proofs agree with legacy answers and 35 refine unknown answers. Thirteen
boolean-result proofs refine unknown answers. The three adoption stages
cover out-of-memory, unsupported, and user exceptions first, then
filesystem and network exceptions, then syntax exceptions. They matched
24, 59, and 27 focused results, respectively, in each configuration.
Legacy, comparison, and metadata modes produced identical output.

The repros exercise direct and first-class calls through both constructor
names, the previously missing bindings, and renamed imports. The syntax
tests use `datum->syntax` to supply runtime syntax values because the
ordinary module probe `(syntax? (quote-syntax subject))` returned `#f`.
They check the four-argument calling convention and preserve supplied
syntax objects in the exception fields. Other cases cover bad errno pairs
and malformed syntax lists. The missing-module tests preserve the payload
even when it is an integer. The basics fixture also uses captured
continuation marks for its syntax-exception constructors.

The full matrix passed 81,322 observations, 26,935 first-class arity
queries, and 1,891 named exception contexts across native Racket and
eight Wasm configurations. All 556 observations for this batch matched
native Racket in every Wasm configuration. Metadata validation reported
zero failures. Basics chunks four through six returned 528 true results
and zero false results. The filesystem, file-permissions, and syntax
helper fixtures returned 93 true results and zero false results.

Each of the six edits to compiler inputs caused an ordinary cache miss,
three separate Wasm compilations, and one link. The focused cache shards
checked 40 Node outputs. The combined fixture checked eight more. All
15 warm separate builds reported zero work.

The artifact-only consumer caught reader, filesystem, and syntax
exceptions from the published library with its source removed. It
observed immutable messages, valid marks, and the expected subtype
fields. The first artifact-only build compiled just the consumer.
Removing the library Wasm recovered the library from its published
expansion artifact and compiled both the library and consumer. All of
these runs matched the output of the corresponding source builds.

## Source locations and runtime syntax objects

The baseline at `c0e4dd837d` used Racket 9.3.0.2. All five focused
observations differed from native Racket in every Wasm configuration.
The location formatter returned `"2:0"` for a location without a source
and `"subject:1"` when native Racket returned `"subject::4"`.
`datum->syntax` inherited omitted fields from its lexical context,
retained mutable strings and byte strings, and wrapped proper list tails
as syntax objects. The runtime fixes matched all five observations in
each configuration before the metadata was adopted. The syntax-error
helper uses the shared location formatter for position suffixes.

The three stages cover source locations, basic syntax operations, and
the location queries on syntax and exceptions. All 24 arities agree with
legacy reflection and the Wasm entry-point types. Two single-result
proofs agree with legacy answers and 22 refine unknown answers. Four
boolean-result declarations refine unknown answers. Every stage matched
13 named results in each module-free configuration and 14 in each
module configuration. Legacy, comparison, and metadata modes gave the
same output.

The named cases reuse the baseline repros. They also exercise the
four accepted arities for first-class `datum->syntax`, a syntax-valued
tail, custom exception location properties, renamed imports, and invalid
arguments that must survive simplification. Basics chunks four through
six returned 528 true results and zero false. The syntax-error fixture
returned 31 true results and zero false, including position-only messages
and messages with no source.

The full matrix passed 86,137 observations, 28,015 first-class arity checks,
and 122 named source-location and syntax checks, with zero metadata failures.
All 535 new observations matched the native result in each of the eight
Wasm configurations.

Each of the six edits to compiler inputs caused an ordinary cache miss,
two separate Wasm compilations, and one link. The focused cache shards
checked 40 Node outputs. The combined fixture checked eight more. All
15 warm separate builds reported zero work.

With the library source removed, the consumer observed the syntax datum
`(published form)` and the location `published-source::34` from the
published library. The first artifact-only build compiled just the
consumer. Deleting the library Wasm forced recovery from the published
expansion artifact and compiled both the library and the consumer. Those
runs produced the same output as the corresponding source builds.

## Structure types, properties, and prefab operations

The baseline at `e0fb0b7e0c` used Racket 9.3.0.2. The eight calling and
contract repros differed from native Racket in every combination of module
and module-free builds with split and combined runtimes. The two wide
factories trapped on the generic Wasm invoker's cast of a list of arities.
The field factories and the first-class property predicate reached Wasm
functions with the wrong types. The structure property list, super-property
list, and property realm each accepted an explicit `#f` as an omission.
The repaired calls passed all eight observations on the legacy path before
adoption.

The field factory check also exercised the specialized accessor's procedure
type. The full matrix found the same classification gap on the constructor
and predicate returned by `make-struct-type`. The three procedures now use
their corresponding existing runtime types. The matrix checks the predicates
through direct and first-class calls.

The three stages cover prefab operations, type and field factories, and
property operations. All 18 arities agree with legacy reflection and the
runtime entry points. Eleven single-result proofs agree with legacy answers
and five refine unknown answers. Eleven boolean-result proofs refine unknown
answers. The type and property factories describe five and three values,
respectively. Legacy, comparison, and metadata modes agreed on the observed
return values and exceptions at each stage.

The full matrix passed 88,405 observations, 28,825 first-class arity checks,
and 212 named structure checks, with zero metadata failures. All 252 new
observations matched the native result in each of the eight Wasm configurations.
Basics chunks four through six and the focused structure, procedure, and
prefab fixtures returned 603 true results and zero false.

The focused cache checks edited eight copied inputs covering the compiler,
the metadata and its three adapters, the procedure and structure helpers,
and the shared Wasm types. Each edit caused an ordinary cache miss, three
separate compilations and one link. All 16 warm separate builds did zero
work. The two shards checked 56 Node runs with byte-identical output per
fixture. The combined fixture checked 12 more runs and four zero-work warm
builds, including its source-free and recovery builds.

After the library source was removed, the consumer read the published
structure property and used the exported field procedures. The artifact-only
build compiled one consumer. With the library Wasm deleted, recovery from
the published expansion artifact rebuilt the library and consumer. Both
outputs matched the source build, including the witness
`(#t #t #t #t 41 changed published-pair)`.

The matrix uses a split-runtime cache in its own temporary directory. A
shared cache hit during verification yielded a sidecar with the previous
closure types. Regenerating the sidecar yielded the expected classification
on both cold and warm runs.

## Procedures and positional arity

The baseline at `8a7ffd39dc` used Racket 9.3.0.2. Each of the four core
Wasm configurations disagreed with native Racket on all 12 repros. Nine
returned an incorrect arity or procedure classification, accepted an
invalid argument, or rejected a valid call. Calling first-class
`apply` with only a procedure trapped
on its argument array. Decoding the positive and negative masks above
the fixnum range trapped on a cast. The repaired core paths passed all
12 original observations before metadata adoption.

First-class `apply` now uses the two-or-more argument invoker.
`procedure-arity-includes?` also uses the explicit optional-argument
entry-point type. Large mask tests exercise fixed arities 29 through 32,
sparse masks, and negative masks. Reduction probes check both finite
subsets and coverage by an at-least suffix. Wrapper probes check the name
and realm contracts and calls through case-lambda procedures and
applicable structures.

The three stages cover 21 arity-object and predicate decisions, 11
arity-query and reduction decisions, and 13 application and wrapper
decisions. All 20 arities match the corrected legacy descriptions and
Wasm invokers. Nine legacy single-result proofs agree, ten refine an
unknown result count, and six boolean proofs refine an unknown result
type. The three stage checks compare actual results and exceptions
across legacy, comparison, and metadata modes.

The full matrix passed 90,784 observations, 29,725 first-class arity
checks, and 279 named procedure checks across the native control and
eight Wasm configurations. Metadata validation reported zero failures.

The bootstrap matrix exercises the core composition calls, including
nonprocedure arguments. The ordinary module graph can substitute
`webracket/function`. Named module cases exercise the provider calls
and renamed imports. The module probes for core `apply` import its
verified kernel binding. A value reference to the language's `apply`
binding still reaches the pre-existing `new-apply-proc` import failure.

The focused cache runs edited 12 compiler and runtime inputs in isolated
copies. Every edit missed the ordinary cache and rebuilt four separate
Wasm modules. All 24 warm separate builds performed zero expansions,
compilations, assemblies, and links. The three checks compared 84 Node
outputs with their cold builds.

After the library source was removed, the consumer compiled against its
published artifacts. Removing the library Wasm then exercised recovery
from the expansion artifact. The first build compiled one consumer and
the second compiled the recovered library and the consumer. Both
preserved the exported procedure's name, realm, sparse mask, and call
result. The witness was
`(published-arity library-realm -4294967292 2 32 (left right))`.

## Dates and clocks

Racket 9.3.0.2 supplied the native control. Across both Wasm runtimes and
both source forms, the baseline reported `0+` for the four constructor
arities, returned `-447483648` for a clock fixed at `1700000000750`
milliseconds, and lost the fractional part of positive and negative
timestamps. With `TZ=America/New_York`, the July 1, 2024 date had year-day
181. The corrected legacy path reported arities `10, 10, 12, 12`, epoch
`1700000000`, fraction pairs `(0 750000000)` and `(59 999999000)`, and
year-day 182.

The three stages adopt 39 date record decisions, 10 clock decisions,
and four conversion decisions. All 25 arities agree with the corrected
legacy table and entry points. Eighteen normal-result proofs and three
boolean-result proofs refine unknown legacy answers. The focused checks
test exact constructor widths, first-class dispatch, operand effects on
arity errors, inherited record fields, fractional rounding, and Gregorian
leap-year boundaries. The full matrix also checks the fixed clock in all
eight Wasm configurations. The native control and those configurations
passed 92,944 observations, 30,850 first-class arity checks, and 133 named
date and clock checks, with zero metadata failures.

The browser fixture checks the epoch, fractional conversions, and reflected
arities with the combined runtime, split runtime, and separate modules. It
also samples the first epoch second outside the signed 32-bit range and a
negative fractional second. Chromium passed these three checks and the
existing host-intrinsic boundary check with the expected console output and
Wasm responses.

With the library source removed, an artifact-only build compiled one consumer.
Deleting the library Wasm exercised recovery from the published expansion
artifact and compiled the library and consumer. Both returned the same date
fields as the source build, including the `750000000` nanosecond field. Their
warm builds performed zero expansions, compilations, assemblies, and links.

In two date-focused cache runs, ten isolated edits to compiler inputs each
caused an ordinary cache miss and rebuilt two separate Wasm modules. The
edits covered the compiler, primitive database and reflection, metadata and
adapters, constructor dispatch, time runtime, and JavaScript host bridge.
All 16 warm separate builds did zero compiler work, and all 56 Node runs
returned identical output.

## Reader, printer, diagnostic, and loader parameters

The Racket 9.3.0.2 control accepted a non-boolean value in
`read-case-sensitive`, read `#t` from a truthy scoped binding of
`print-as-expression`, and recognized `print-box` as a parameter. Both Wasm
runtimes reproduced the contract error, raw symbol result, and false predicate
result with and without modules.

The repaired legacy path passes all three repros. The shared setter and
parameterization builder coerce values before storing them. Core
`parameter?` recognizes all 32 procedures using the same definitions used
to generate the setters. The tests cover first-class calls, nested scopes,
restoration after exceptions, and the leading quote produced by the scoped
printer setting.

The stages cover 22 printer decisions, 36 reader decisions, and six diagnostic
and loader decisions. All 32 arities agree with the legacy table and use the
same optional-argument Wasm type. Twelve single-result proofs agree with legacy
reflection and twenty refine unknown counts. The ordinary module fixture
checks the core bindings and the reader provider fixture separately exercises
the corresponding reader-owned settings.

The native control and all eight Wasm configurations passed 96,304
observations, 31,970 first-class arity checks, and 73 named policy checks
with zero metadata failures. The focused control-flow and parameterization
fixtures returned 21 true results.

The reader provider accepted and rejected dotted-pair input according to its
`read-accept-dot` setting in both runtimes. Chromium reported the same
scoped printing result through `port-print-handler` in combined, split, and
separate builds. All expected Wasm requests succeeded. The public `print`
call also passed the ordinary module matrix. A separate build of
`#lang webracket/base` followed by `(print 'sample)` reproduced
`missing-after-reflection` for `1/print` at baseline revision `8b8adbfeaf`.

The cache fixture imports a library that uses the default port print handler
under a scoped policy. After removing the library source, the artifact-only
build compiled one consumer. Removing the library Wasm exercised recovery of
the library and consumer from the published expansion artifacts. Four isolated
edits to the declarations, arity adapter, result adapter, and parameter runtime
each missed the ordinary output cache and rebuilt the two separate artifacts.
All seven warm separate builds did zero compiler work. All 24 Node runs
returned the same policy and rendering results.

## Typed parameters and parameterizations

The baseline at `5d577f9f70` passed 96,304 existing observations and
31,970 arity checks with Racket 9.3.0.2. The focused probes disagreed
with Racket in combined and split runtimes, with and without modules.
The scoped printer read its old value, the reader hook accepted a unary
callback, and a scoped error width of 2 reached the body. The syntax
width rejected `+inf.0`, and `parameter?` returned false for the
current random generator. Additional probes found that scoped random
generators and directories were ignored by their consumers, invalid
callback arities and parameter values could enter a scope, and calling
`call-with-parameterization` with a unary thunk produced an arity
exception instead of the parameterization call's contract exception.

The runtime shares each typed parameter's guard between its two setting
paths. Reads and writes go through the active binding or the global
default. The probes check scope restoration after exceptions, invocation
of a scoped error renderer, relative path resolution and random
generation under a scope, writes to captured bindings, and zero, one,
and multiple thunk results.

The standalone module repro in
`test/repro-call-with-parameterization-module.rkt` prints `42` in
Racket. Before the fix, both Wasm runtimes exhausted Node's heap without
printing a result. Lowering the continuation mark inside the public
`call-with-parameterization` wrapper generated a call that resolved to
that same wrapper. Webify now uses an unreadable symbol for the generated
core primitive reference. The bridge cache preserves this symbol's identity
and includes the lowerer source in its fingerprint. Both Wasm runtimes
now print `42` followed by the usual `#<void>` line, including on a
bridge cache hit.

The four adoption stages add 18 rendering decisions, 16 compiler and
environment decisions, eight runtime context decisions, and nine
parameterization decisions. All 25 arities agree with legacy lookup and
the Wasm function types. Fifteen single-result proofs match reflected
answers, nine refine an unknown result count, and two boolean-result
proofs refine an unknown result type. The ordinary module graph can
choose the reader provider's `current-readtable`. Its binding lies
outside the core metadata comparison, and the bootstrap matrix checks
the core getter and guard.

The native control and all eight Wasm configurations passed 98,455
observations, 33,075 first-class arity checks, and 227 named parameter
checks with zero metadata failures. Module tests cover direct,
first-class, and renamed installer calls. A shadowing case checks local
bindings with the same spelling as the public and generated names.
Legacy, comparison, and metadata modes produced identical results on all
116 focused observations per mode. The two bootstrap fixtures returned 48
true results across the combined and split runtimes.

Chromium verified the output of the saved-parameterization printer in
combined, split, and separate builds, with one, two, and three successful
Wasm requests, respectively. The focused cache fixture produced 32
identical Node results. Six isolated edits to the lowerer, the
declarations, the arity, single-result and boolean adapters, and the
parameter runtime each missed the ordinary output cache and rebuilt two
separate artifacts. The lowerer edit also missed the composed bridge
cache. All nine warm separate builds performed zero expansions,
compilations, assemblies, and links.

The source-free fixture compiled one consumer after the library source
was removed. Deleting the library Wasm exercised expansion-artifact
recovery and rebuilt the library and consumer. Both returned
`(#t 37 published #t)`, including the scoped printer output and
restoration of the outer printer.

The standalone core assembly suite has a pre-existing missing
`$procedure-arity-value->mask` helper, confirmed on `5d577f9f70` and the
parameter runtime changes.

## Random generators, thread state, custodians, and logging

With Racket 9.3.0.2, the isolated `5a2ad330ae` baseline passed 98,455
observations and 33,075 first-class arity checks. Focused controls then
confirmed the calling and generator-state gaps. Both Wasm runtimes
rejected three-argument `random` at compile time. First-class
`make-thread-cell` reported a call-type mismatch, and first-class
`log-message` trapped. A direct `log-message` call with a false topic
raised a contract error.

The host `flrandom` advanced the current generator when given a separate
one. Racket's checked wrapper also lost its supplied generator when it
called WebRacket's unchecked Wasm entry. The regressions compare generator
state or repeated draws under the same seed within each runtime.

The ordinary module bridge resolved both `flrandom` imports to
`racket/flonum` when they appeared together. The compiled linklet
records their distinct owners. The bridge now uses the recorded
`webracket/primitives` owner for the core import before searching
provider exports. The mixed-import regression checks both procedure
arities and calls both procedures with zero arguments.

The four adoption stages add 11 random-generator decisions, 14 thread
state decisions, 22 custodian and guard decisions, and 19 logging
decisions. Twenty-eight positional arities agree with the corrected
legacy path and checked Wasm entry points. The five single-result
refinements cover `random`, `flrandom`, `custodian-shutdown-all`,
`make-logger`, and `log-message`. The ten boolean proofs describe normal
results. The compiler tests compare legacy, comparison, and metadata
modes, including first-class argument packaging.

The full Racket 9.3.0.2 matrix passed 100,984 observations, 34,335
first-class arity checks, and 181 named resource checks. It ran native
Racket and both Wasm runtimes with and without modules and simplification.
All nine configurations reported zero metadata failures.

The four bootstrap fixtures returned 40 true results across both Wasm
runtimes. The invalid-input check for `custodian-shut-down?` uses the
Wasm contract result because Racket 9.3.0.2 reports an invalid memory
reference for that argument.

Chromium verified the runtime resource fixture in combined, split, and
separate builds. The expected output arrived after one, two, and four
successful Wasm requests, respectively. All three primitive policy modes
agreed on the 18 focused runtime checks. The independent mixed-import
probe also produced `((0 1) 1 #t arity)` in a separate build, and its
unchanged rebuild performed no expansion, compilation, assembly, or
linking.

The two focused cache runs produced 68 identical Node results. Edits to
the compiler, declarations, adapters, runtime components, and module
extractor triggered ordinary cache misses and rebuilt two separate
artifacts per edit. The extractor edit also invalidated the ordinary
bridge result. A comment-only façade edit expanded both modules and
reused their Wasm. All 19 warm separate builds performed zero expansions,
compilations, assemblies, and links.

With the library source removed, the build compiled just the consumer
against the published artifacts. Deleting the library Wasm recovered
`arity/library` from its expansion artifact and rebuilt it with the
consumer. Both runs printed `(10 #t initial #t updated live #t #f #t published)`.

## Channels, semaphores, events, and will executors

Racket 9.3.0.2 and both Wasm runtimes were used to reproduce the event
cases. A nested handler lost a ready `#f` value. A later invalid argument
let both `sync` and `sync/timeout` consume a ready semaphore. The Wasm
timeout path skipped a thunk that supplies two values and returned `#f`.

The shared event poll now validates all candidates before consuming a
ready event. An internal null Wasm reference denotes an unready event,
so a Scheme `#f` can pass through a handler. The timeout thunk runs once
when the poll finds no ready candidate and passes its result values
through. The two primitive database minima now agree with reflection
and Wasm argument packaging, including `(sync/timeout 0)` through
`apply`.

The four adoption stages add 24 arity decisions, 19 single-result
proofs, and eight boolean-result proofs. Each stage compared the
legacy, comparison, and metadata modes. Nine single-result proofs use
the checked Wasm return paths to refine the legacy decisions. Five
operations keep an unknown result count because the public call can
forward a callback's results.

The archived `5be5e3f59d` baseline passed 100,984 observations and 34,335
first-class arity checks. The updated matrix passed 102,955 observations,
35,415 first-class arity checks, and 172 named synchronization checks.
All nine configurations reported zero metadata failures, spanning native
Racket and both Wasm runtimes with and without modules and simplification.

The event and will-executor error fixtures returned 46 true results
across both Wasm runtimes. Chromium produced the same synchronization
result in combined, split, and separate builds, with one, two, and four
successful Wasm responses, respectively.

The focused cache run produced 36 identical Node outputs. Six isolated
edits to the primitive database, declarations, adapters, and event
runtime missed the ordinary output cache and rebuilt two separate Wasm
artifacts per edit. A comment-only façade edit expanded the two modules
and reused their Wasm. Ten warm separate builds performed zero expansions,
compilations, assemblies, and links.

After the library source was removed, only the consumer compiled against
the published library. Removing its published Wasm recovered the library
from the expansion artifact and rebuilt it with the consumer. Both
programs printed `((handled #f) (contract #t) (contract #t) (a b))`.

## Positional arities for the rest of the registry

The positional catalog covers 648 entries. Each uses an explicit core binding
and records fixed, optional, or rest argument counts. Source review adds facts
about normal results, effects, allocation, raising, and termination. Fields that
need more evidence use `unknown`. The fold policy is `never` and the rewrite
list is empty. Positional evidence describes the call shape of both complete
implementations and runtime stubs.

| Entries | Positional evidence |
| ---: | --- |
| 603 | The compiler's previous arity and the Wasm invoker agree with the function type. The check includes 15 functions emitted by the linklet and FFI generators. Where the compiler has an inline specification, it covers the recorded arity. |
| 17 | A direct Wasm entry point establishes the argument count. `inclusive-range` and `s-exp->fasl` have explicit inline rules for their optional arguments. These entries have no first-class runtime descriptor. |
| 28 | The same positional count is reported before and after the migration. The audit found 20 mismatched Wasm dispatch types, six missing type annotations, and two port constructors whose arities lack specialized invokers. |

For example, `struct->vector` accepts one or two arguments and its direct call
works. The runtime function uses `$Prim02` while first-class dispatch expects
`$Prim12`, so applying the procedure raises an arity-shape error. The legacy ABI
rows record gaps like this so their arities are usable without promising successful
first-class invocation. Runtime primitive initializer records are compared in
legacy, comparison, and metadata modes. The test also checks that the 17
direct-only entries have no first-class descriptors and that the table contains
exactly the compiler's registered names. A malformed direct call to
`string-take` produces a source-level arity diagnostic before Wasm assembly.

The regression matrix exercises fixed, optional, and variadic calls, including
first-class `current-thread`, `string->number`, `max`, and `map`. The module-free
cases also exercise direct-only range, string, and FASL helpers. Cache and
source-free checks include first-class calls to `string->number` and `max` in a
published dependency.

## Runtime behavior in the positional catalog

[`primitive-behavior-facts.rkt`](../pkgs/webracket-lib/compiler/private/primitive-behavior-facts.rkt)
records reviewed declarations. The schema checks their signatures against the
catalog arities. These declarations describe runtime behavior for verified core
bindings. Optimizer adapters have their own adoption lists.

All 648 original positional entries now have reviewed facts. The catalog still
uses `unknown` for individual fields where a complete guarantee is unavailable.
For example, a primitive can return the full result of a callback, follow an
arbitrary chain of pairs, or have a Wasm dispatch gap at a reported arity.

The leaf predicates use Boolean immediates, reference tags, or immutable
discriminants. Some compatibility predicates return the false immediate for
every input. The evidence test checks the rendered Wasm for these paths and
checks that the regexp and stencil discriminants are immutable fields.

Mutable-pair, box, and reader-placeholder reads and writes operate on named
heap fields. `mcons` and `make-placeholder` allocate fresh mutable objects.
`box-cas!` reads the existing value with reference equality and writes on a
match. The runtime matrix compares result types, mutations, rejected arguments,
and the identities of separately created objects. [Mutable-pair implementation](../pkgs/webracket-lib/compiler/runtime-wasm/core/mlists.rkt)

Flvector lengths read the capacity of fixed backing arrays. Element reads box
an `f64` and record allocation as `may`. Element writes update the backing
array and return one void value. The index rule models the checked bound.
The runtime matrix includes valid reads, writes, and out-of-range arguments.
[Flvector implementation](../pkgs/webracket-lib/compiler/runtime-wasm/core/flonums.rkt)

The Wasm-only fixnum operations describe valid tagged operands. Population
counts return nonnegative integers. The unsafe quotient and remainder family
requires a nonzero divisor. Variadic `unsafe-fx+` and `unsafe-fx*` can allocate
a temporary list when the helper receives an argument array.
[Fixnum implementation](../pkgs/webracket-lib/compiler/runtime-wasm/core/fixnums.rkt)

The direct zero-argument `make-inspector` call fails its parent check. The
one-argument compatibility path accepts and returns `#f`. The `list?` helper
follows `cdr` links until it reaches null or a non-pair. Its implementation
leaves termination unknown for the full input domain.

The module-variable helpers read and write module cells. Both reference
entry points check the undefined sentinel. The module-path-index splitter
packs two Racket values into a `$Values` array. The ordinary module call
reports the recorded first-class dispatch error because the helper lacks
the required Wasm type. Stencil truncation changes the logical mask while
retaining physical slots. Linklet recompilation returns a second value
when supplied a non-false key argument.
[Reflection implementation](../pkgs/webracket-lib/compiler/runtime-wasm/core/reflection.rkt)

The list position helpers use fixed, checked indices. Bounded left splits
accept any tail after a sufficient pair prefix. The right-edge walkers
need to reach the end of the pair chain. The evidence test checks that the
split helpers and `partition` pack the declared number of values.
`andmap`, `ormap` and the folds can forward a callback's entire result, so
their value counts stay unknown. Structural equality can invoke a
type's stored comparison procedure. The explicit comparator path
records the argument callback.
[List implementation](../pkgs/webracket-lib/compiler/runtime-wasm/core/lists.rkt)

The host-backed flonum helpers box the number returned by the current
JavaScript Math method. In both runtimes, the `flasinh` test replaces
`Math.asinh`, sees the call with input `1`, and observes its returned
value `42.25`. The declarations permit an external read, host invocation,
allocation, raising, and divergence. The Wasm-only degree conversions
use a constant multiplier and allocate a flonum without consulting the host.
[JavaScript Math bridge](../pkgs/webracket-lib/compiler/runtime-js/imports.js)

The compatibility constructors `make-weak-hasheq` and
`make-impersonator-property` describe the actual runtime objects. The former
builds a strong mutable hash table. The latter returns three values, including
shared predicate and accessor procedures. The accessor passes through a
supplied fallback procedure's values. The byte converter copies bytes and
returns three values, or returns two values from finalization. Closing it
sets a flag checked by subsequent conversion calls.
[Compatibility entries](../pkgs/webracket-lib/compiler/private/primitive-behavior-facts.rkt)

The virtual filesystem helpers call the JavaScript filesystem bridge.
`resolve-path` only converts a string to a path in the core runtime. A
virtual file probe observes immutable results from `file->bytes` and
`file->string`. The string slicing probes check that a count equal to the
length succeeds and that a larger count raises.
[Filesystem implementation](../pkgs/webracket-lib/compiler/runtime-wasm/core/filesystem.rkt)

The internal hash iterators use numeric slots for mutable tables and
entry-chain cursors for immutable tables. Runtime observations verify two
results from key/value access and duplicate fallback results for an absent
mutable slot. The structure-field checks read through the unsafe accessor
after a failed and a successful compare-and-set. The direct reader test
observes the unsupported-operation exception from the core `read` entry.
[Hash iterators](../pkgs/webracket-lib/compiler/runtime-wasm/core/hashes.rkt)

The cache regression changes the behavior catalog in an isolated copy and checks
that ordinary and separate compilation refresh their outputs. The next build
checks reuse and identical output. Source-free artifact tests also exercise
recovery from the published expansion artifacts.
[Cache regression](../test/primitive-arity-cache-regression.rkt)

## Positional single-result adoption

The comparison covers 603 reviewed entries with standard positional arities.
The first stage adopts the 139 decisions for which Racket 9.3.0.2 reflection
and every declared signature prove one normal result. The test checks the
exact adopted set, exercises all three modes, and checks legacy fallback for
the other entries in this group.

The second stage enables `reverse` and `string-find`. The legacy path
retains the single-value check in both trivial-let repros. The metadata
path forwards each original call. Comparison accepts these two
`#f` to `#t` refinements and returns the legacy answer.
[Comparison and IR regression](../test/primitive-single-result-migration-test.rkt)

The matrix runs both repros in native Racket and in module and module-free
builds with both Wasm runtimes and simplification settings. It checks values,
contract and arity errors, operand evaluation order, and single-value
contexts for operands and shadowed calls. The cache regression exercises
the same cases through an isolated result-adapter edit, warm reuse, and
recovery from the published expansion artifacts with the dependency source
unavailable. [Runtime and cache fixtures](../test/support/primitive-reviewed-single-result-cases.rkt)

## Positional predicate adoption

The evidence test checks 21 explicit unary lowerings against the rendered
`$Prim1` functions. These helpers return Boolean immediates after inspecting
tags, immutable fields, or stable compatibility values. The runtime baseline
checks matching and nonmatching operands through both direct and first-class
calls. The prompt-tag check uses the supported root tag.

The first stage adopts 21 Boolean-result proofs and 21 repeatability proofs.
The `mpair?` comparison repro requires both proofs to fold and preserves the
two evaluations at that stage. The second stage adopts 21 unary discard
permissions and 21 SCC result counts. The valid unary counts agree with the
legacy calculation. The discard comparison returns the old answer while
recognizing the approved unary refinements.

The matrix runs both repros, operand effects, zero and multiple operand values,
shadowed calls, `box-cas!` mutations, and recursive binding checks. The same
cases run through cache invalidation and recovery from published artifacts
with dependency source unavailable.
[Runtime and cache fixtures](../test/support/primitive-positional-predicate-cases.rkt)

## Literal-type constant-fold policies

The baseline and the metadata migration agree in `legacy`, `compare`, and
`metadata` mode on quoted datums, both invalid arities, syntax quotes, and the
regexp provider's binding exclusions. All five predicates now take their
constant-fold policy from the reviewed core records.

The runtime regression compares direct calls and calls through a procedure
value on all four regexp kinds, a quoted flvector, and nonmatching literals.
It assembles the compiler's core output directly and uses the CLI to exercise
the regexp provider. Each path runs with split and monolithic runtimes, with
simplification on and off.
[Runtime regression](../test/primitive-literal-type-fold-regression.rkt)

## Type and resource predicate constant-fold policies

The fourteen portable policies cover `bytes-converter?`,
`continuation-mark-key?`, `continuation-mark-set?`, `continuation-prompt-tag?`,
`security-guard?`, `custodian?`, `custodian-box?`, `date?`, `date*?`,
`procedure?`, `thread?`, `thread-group?`, `treelist?`, and `will-executor?`.
The three folding modes compare permission, refusal, and simplified output for
quoted operands and rejected call shapes. The runtime matrix pairs literal
controls with constructed values and first-class calls. It checks operand
effects and arity errors in both Wasm runtimes with simplification on and off.
[Runtime regression](../test/primitive-remaining-fold-regression.rkt)

## Identity and stencil constant-fold policies

The portable `identity` fold returns the same input datum, and its result guard
declines replacement objects. The target stencil evaluators distinguish plain
and system stencils and return the exact 26-bit mask width. The regression
exercises core and provider `identity` imports, stencil constructors and
first-class calls in both Wasm runtimes. The cache fixture publishes a library
that exercises all 19 migrated folds and then runs new consumers without that
library's source.
[Runtime regression](../test/primitive-remaining-fold-regression.rkt)
[Source-free and cache regression](../test/primitive-arity-cache-regression.rkt)

## Equality constant-fold policies

The original repro compares target bignums with `eq?`, byte literals with
`eqv?`, and `hasheq` tables with byte-string keys using `equal?`.
Host folding returned `(#t #t #t)` because the host fixnums and interned byte
literals have different identity from the values that the target allocates.
The corrected compiler produces `(#f #f #f)` in both Wasm runtimes with
simplification on and off.
[Original equality repro](../test/repro-primitive-fold-blockers/quoted-equality.rkt)

The corrected legacy evaluator and the target policies agree on both boolean
results and refusals. The `eq?` policy admits canonical atoms and signed target
fixnums, and `eqv?` admits exact integers as well. The `equal?` policy also
admits string and byte contents and checks nested pair, vector, and box
contents with a budget of 256 visits per operand. This preserves runtime
comparison for identity-sensitive literals, hashes at any depth, wrapped
objects, and graphs that exceed the budget.

The compiler tests check permissions, simplified forms, and refused calls in
all three folding modes. The runtime matrix asserts direct and first-class
results for the original repros, both fixnum boundaries, signed zero, NaN,
nested hashes, and ordinary structural literals. It also checks repeated
references, operand evaluation order, arity errors, and lexical shadowing.
[Compiler regression](../test/primitive-fold-migration-test.rkt)
[Runtime regression](../test/primitive-remaining-fold-regression.rkt)

## Quotation validation and constant-false folds

The original probes use a host fxvector, a chaperoned procedure, an escape
continuation, and a subprocess handle. With simplification enabled, the old
predicates folded to `#t` and erased those values. Quotation lowering rejected
the values when simplification was disabled.

The parser now validates runtime quotation payloads, including payloads of
`quote-syntax`. Validation and lowering share the literal kinds and child
traversal for pairs, vectors, boxes, prefab fields, hashes, keywords, and
regexps. Validation checks shared objects by identity, and lowering retains
its deterministic hash entry order. Both runtime modes now report the same
source-located diagnostic with simplification enabled or disabled, including
for an unsupported object nested in a vector, hash key, or syntax payload.

The four remaining legacy flags have been replaced with checked policies for
`fxvector?`, `chaperone?`, `continuation?`, and `subprocess?`. Their target
signature requires a single `#f` result for a representable operand. A refused
fold is distinct from a successful fold to `#f`. The comparison checks cover
permissions, results, refusals, and simplified output in all three modes.

The runtime regressions exercise actual supported quotation results, including
the four hash equality modes, flvectors, prefab fields, regexps, syntax
payloads, and the unsafe-undefined marker. They also check direct and
first-class calls to the four predicates on supported inputs, including
operand evaluation and arity errors.
[Quotation and diagnostic regression](../test/repro-primitive-fold-blockers/host-literals.rkt)
[Predicate runtime regression](../test/primitive-remaining-fold-regression.rkt)

## Migration of the remaining primitive database properties

Profiling and `letrec` lowering now read signatures directly. The profiling
sample includes `not`, `fixnum?`, `box`, `vector-ref`, and `+` as arguments to an
unknown call. Legacy and comparison modes counted four occurrences in each
purity-related bucket. The metadata path counts two, reflecting the heap read in
`vector-ref` and the possible allocation in `+`. The simplified IR agrees with
profiling enabled or disabled.

The original live `(+ #f 1)` initializer raised before an earlier output effect
under Waddell lowering. Native Racket, basic lowering, and SCC all printed
`before` first. The migrated classifiers keep the call sequential, including
when its result is referenced. Calls such as `not` and `fixnum?` can still move
with safe operands. An assigned operand, an unknown value count, or an
uninitialized read keeps its order. Passing a heap number to `not` keeps its
allocation in order even though `not` itself does not allocate.

The `cons`, `box-immutable`, and `vector` helpers each allocate a fresh object
on a successful call. Their descriptors now record that fact for ordered
initialization. A size-sensitive `make-vector` call uses general sequential
lowering. The comparison tests distinguish this downgrade from a change in
observable behavior. At this stage the old module still supplied its ordered
primitive-name list.
[Initializer and profiling regression](../test/primitive-initializer-regression.rkt)

## Consolidation of primitive names

The compiler registered 1,443 names and the old shared list contained 1,435.
Both listings kept their exact order when moved into `private/primitive-inventory.rkt`.
The 18 names specific to compiler registration keep that role, including the
assignment helpers and the bootstrap formatter. The ten compatibility names
keep their existing synthetic kernel and runtime symbol positions.

An FFI declaration named `error` previously duplicated the core Wasm name and
failed assembly. Reserving every compiler registration for FFI wrapper naming
gives the wrapper its own name. The regression checks direct and first-class
calls, assignment capture, the `prop:procedure` value, bootstrap and provider
formatting, and a source-free consumer of a published module.
[Primitive inventory regression](../test/primitive-inventory-regression.rkt)

## Optional-argument calling conventions

The inventory at `0b55854d6` examined 1,447 core registrations using Racket
9.3.0.2. The public signatures, direct inliner (including its exceptions),
generic call path, and named Wasm entry points identified 300 candidates.
259 share the positional prefix and trailing missing-value convention. Three
were in the pilot, 228 more had explicit inliner entries, and 28 used generic
direct calls. The latter preserve runtime arity errors. The migration removes
228 manual inliner registrations and 147 duplicate lowering arities. The 259
procedures have 652 legal name-and-arity combinations across 17 Wasm entry types.
[Independent entry-point and error-policy catalog](../test/support/primitive-padded-call-catalog.rkt)

| Other convention | Count | Bindings and reason |
|---|---:|---|
| Packed arguments | 14 | `bytes-convert`, `call-with-output-file`, `call-with-output-file*`, `with-output-to-file`, `do-raise-syntax-error`, `fx-/wraparound`, `unsafe-fx-/wraparound`, `instance-set-variable-value!`, `instance-variable-value`, `log-message`, `make-input-port`, `make-output-port`, `peek-bytes-avail!`, and `peek-bytes-avail!*` pass a rest list. |
| Concrete default | 17 | `hash->list`, `hash-for-each`, `hash-keys`, `hash-map`, `hash-map/copy`, `hash-values`, `instantiate-linklet`, `make-treelist`, `number->string`, `procedure-arity-includes?`, `raise`, and `struct-type-property-predicate-procedure?` supply false. `string-join` supplies a space, `string-replace` supplies true, `struct->list` supplies the symbol `error`, and `treelist-index-of` and `treelist-member?` supply `equal?`. |
| Overloaded formals | 3 | The roles or types of earlier arguments change with arity in `atan`, `check-list`, and `random`. |
| Direct-only entry | 2 | `inclusive-range` and `s-exp->fasl` have no first-class procedure object. The first-class `inclusive-range-proc` declares padding. |
| Additional direct arity | 2 | `peek-bytes` and `peek-string` accept a one-argument direct call outside their public arity. |
| Reordered argument | 2 | Unary `range` and `range-proc` place the supplied end in the *second* Wasm slot. |
| Specialized entry | 1 | The two-argument direct `vector-member` calls `$vector-member/2`. |

The emitted-code regression compares ordinary and tail calls for every legal
count. It checks the monolithic and split definitions, the split-program
import, the first-class invoker's typed call, and both sides of each arity
range. Of 414 calls just outside the accepted ranges, 363 raise compilation
errors and 51 evaluate the operands and raise a guest arity exception. The
runtime matrix observes operand evaluation order and exercises defaults with
ports, buffers, parameters, and structures. In module programs it checks
the kernel procedure at every arity and compares each direct call to the
same imported binding used as a first-class procedure.
[Emitted Wasm regression](../test/primitive-optional-call-test.rkt) ·
[Runtime matrix](../test/primitive-padded-call-regression.rkt)

Three facade imports reached their host modules during ordinary module
lowering. The extractor now recognizes `find-executable-path` from
`racket/private/executable-path` and `datum->correlated` and
`correlated-property` from `racket/linklet` as core runtime bindings.
The source-free regression recovers a library using all three, including
after deleting its published Wasm.
[Separate-compilation regression](../test/separate-primitive-dispatch-regression.rkt)

Importing `normalize-path` brings `racket/path` into an ordinary module's
provider graph. The compiler uses the recorded `webracket/primitives` owner
of `find-relative-path` to select the core positional procedure. An import
of the same name from a local module resolves to that module's own export.

```racket
#lang webracket/base
(require (only-in webracket/primitives normalize-path find-relative-path read))
(displayln (list (procedure? normalize-path)
                 (procedure-arity find-relative-path) (procedure-arity read)))
```

Racket 9.3.0.2 and ordinary WebRacket modules print `(#t (2 3 4 5) (0 1))`.
The public reader reads from `(current-input-port)` when the caller omits
the port and from the supplied port in the one-argument form.
[Path repro](../test/repro-find-relative-path-provider.rkt) ·
[Reader repro](../test/repro-read-default-port.rkt) ·
[Runtime regressions](../test/module-provider-call-regression.rkt)

## Before further adoption

All 1,443 positional arities, 913 single-result proofs, 235 boolean-result proofs,
12 character, string and symbol result proofs, 12 arithmetic result proofs,
69 constant-fold policies, 21 arithmetic partial folds, four typed comparison
partial folds, 17 quoted accessor folds, nine quoted predicate folds, 40 unary unused-call permissions, 40 fixed result counts and the
call-specific result count and unary identity rules for `values`, plus
53 comparison-repeatability decisions and result mutability for
`make-vector`, three vector predicates of its result, and the `box?`,
`mutable-box?`, `immutable-box?` and `immutable?` facts around core `box` and `box-immutable`,
plus `vector?`, `mutable-vector?`, `immutable-vector?` and `immutable?` around core
`vector`, the 22 string, bytes and immutable vector folds, twelve pair and list
constructor predicate proofs, 36 direct constructor accessor folds, and thirteen
direct list-call folds are adopted
consumers. Each query establishes only its reviewed fact.
Further adoption requires a separately reviewed consumer, binding ownership,
explicit handling of unknown facts,
validation of argument evaluation and exceptional paths, and a reviewed evaluator
that respects the refusal protocol. Resource/trap behavior, instrumentation and
call-site packaging must be accounted for before making stronger guarantees.
