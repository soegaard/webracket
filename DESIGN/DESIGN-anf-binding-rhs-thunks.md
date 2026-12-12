# Removing unnecessary thunks from binding right-hand sides

The **Audit compiler.rkt** review finished at `7f5dea4d0`. The first stage now emits eligible ordinary `let-values` initializers directly. The `add1` regression checks that its caller contains no closure, capture-array, or argument-array allocation with closure analysis either enabled or disabled. [Regression](../test/anf-let-values-test.rkt)

## Why the wrapper exists

In WebRacket's A-normal form (LANF), each lexical binding clause takes a computation (`CExpr`). A computation may have full expressions inside it, but a leading `let-values` or `letrec-values` is only legal as a full expression (`Expr`). For example, normalizing `(+ 1 (* 2 3))` introduces a binding for the product. Putting the resulting expression inside a nullary lambda and calling it immediately gives the outer clause a legal `closedapp`. The temporary stays inside its initializer, and the binding receives exactly the values the initializer returns. The call runs when evaluation reaches that clause. [LANF grammar and normalizer](../pkgs/webracket-lib/compiler/compiler.rkt#L10573)

Urlang's 2016 Racket-to-JavaScript compiler already had this rule and a test expecting exactly that multiplication example. WebRacket carried it into its first compiler commit in 2025. The grammar and test explain why the wrapper works for a general RHS. The history gives no separate reason to wrap an RHS that already fits. Before the first stage, `RHS` exempted bare `lambda` and `case-lambda` and wrapped everything else, including a literal, a variable, and `(add1 x)` with a lexical operand. [Original rule](https://github.com/soegaard/urlang/blob/93f201909e946683f3f123984408c6d50b4cd281/compiler-rjs/compiler.rkt#L1194) · [Original test](https://github.com/soegaard/urlang/blob/93f201909e946683f3f123984408c6d50b4cd281/compiler-rjs/compiler.rkt#L1291) · [First WebRacket implementation](https://github.com/soegaard/webracket/blob/2382a3a594de5be71580ac6303a6e2586344579e/compiler.rkt#L1605)

## First change — ordinary `let-values`

Each ordinary clause normalizes its RHS once in isolation. Unguarded variable reads, quoted values, and primitive calls on those operands can initialize the clause directly. Bare source lambdas and case-lambdas retain their representation. A leading binding or another unsupported form gets a wrapper around its already-normalized body. The clause's existing zero-, one-, or many-value check runs before evaluation starts on its next sibling. [Normalizer](../pkgs/webracket-lib/compiler/compiler.rkt#L10732) · [Binding checks](../pkgs/webracket-lib/compiler/compiler.rkt#L19986)

The `string`, `vector`, and `vector-immutable` constructors keep their wrappers. Their emitter allocates the backing array on function entry, so removing one of these wrappers could allocate for a skipped branch. For `(lambda (x) (let ([y (add1 x)]) (cons y y)))`, the audited compiler generated a wrapper capturing `x`. The direct form calls `$add1` in the source lambda, checks its result count, and passes `y` to `$cons`. [Pass and Wasm regressions](../test/anf-let-values-test.rkt)

## Empty groups in ordinary single-clause initializers

For an RHS of the form `(let-values () body)`, the normalizer can use `body` directly when the enclosing ordinary `let-values` has one clause and `body` qualifies for direct emission. A clause with zero binders, `[() rhs]`, must evaluate `rhs` once and check that it returns zero values. The enclosing binding also checks its own result count. [Normalizer](../pkgs/webracket-lib/compiler/compiler.rkt#L10732) · [Zero-binder regressions](../test/test-trivial-let-values.rkt#L43)

## What the six test-basics chunks measured

The counter records each execution of a closure constructor followed immediately by a direct, zero-argument call to the same code label. All eight compiler versions used the same six inputs, Racket 9.3.0.2, and early simplification disabled. Running both plain and instrumented Wasm produced byte-identical result trees across the comparison, including the two existing false leaves for `inexact-real?` and `printer boolean parameters`.

| Compiler | Executed immediate zero-argument closure allocations | Reduction from preceding row |
| --- | ---: | ---: |
| Audited baseline | 26,800 | — |
| Stage one | 17,311 | 9,489 (35.4%) |
| Empty groups in single-clause initializers | 10,099 | 7,212 (41.7%) |
| Guarded forwarding in single-clause initializers | 1,851 | 8,248 (81.7%) |
| Scoped blocks for nested empty-group initializers | 816 | 1,035 (55.9%) |
| Scoped blocks for ANF-generated operand temporaries | 189 | 627 (76.8%) |
| Scoped blocks for the five remaining eligible single-clause RHS shapes | 48 | 141 (74.6%) |
| Scoped blocks for nonempty single-clause RHSs and eligible multi-clause initializers | 0 | 48 (100%) |

All eight counts matched with closure analysis on and off. The empty-group change reduced chunk 3 from 16,626 allocations to 9,414. Guarded forwarding reduced it again to 1,166. The scoped-block change reduced chunk 3 to 142 and removed another 11 allocations across chunks 1, 4, and 5.

**Prioritization.** In both closure-analysis modes, only 627 of the 17,311 stage-one executions of immediate wrappers (3.6%) came from single-clause RHSs whose leading temporary was introduced by ANF to evaluate an operand. Another 16,528 started with an ordinary `let-values` already present in the input to ANF. That includes 8,247 with zero clauses and 8,281 with actual bindings. The hottest empty group encloses `treelist-add` in a `for` expansion and executed 6,210 times. The operand-temporary rewrite handles them inside their original initializers. [Workload](../test/test-basics.rkt)

## Nonempty binding groups after the empty-group change

Of the 10,099 executed wrappers, 8,908 have a single enclosing clause and a normalized RHS beginning with a nonempty ordinary `let-values`. In 8,272 executions that binding was already at the root before ANF. In nine more, normalization exposed an existing binding in an operand. The other 627 have a temporary introduced by ANF itself. Thus 8,281 executions, at 59 distinct sites, involve a pre-existing nonempty binding. Fresh attribution runs matched the production counters and output for every chunk in both closure-analysis modes.

At 22 sites accounting for 8,236 executions, the inner clause binds one value and its body returns exactly that variable through unary `values`. At these sites the compiler can evaluate the inner clause, then bind the outer targets to its result at the original evaluation point. For example, `(let ([x (let ([t E]) (values t))]) body)` becomes `(let ([fresh E]) (let ([x (values fresh)]) body))`. The fresh identifier prevents capture in `body`. Both bindings still check their result counts. The four measured treelist operations are `treelist-add`, `treelist-insert`, `treelist-delete`, and `treelist-cons`.

| Isolated compiler | Remaining allocations in either CC mode | Removed from 10,099 |
| --- | ---: | ---: |
| Reassociate a forwarding binding around one of the four direct treelist operations on plain operands | 2,887 | 7,212 |
| Also accept an existing immediate call to an ordinary zero-argument lambda, keeping the call and its body in place | 1,863 | 8,236 |
| Also accept an unguarded variable read whose inner binder is returned directly | 1,851 | 8,248 |

All three experiments reproduced the six production result trees byte for byte. Focused native and Wasm checks covered shadowing, a skipped branch, exceptions, zero- and multi-value mismatches, and an inner procedure that records when it runs. The production normalizer now removes the same 8,248 wrapper allocations in both closure-analysis modes. It checks the identity of the forwarded variable, gives the moved binder a fresh name, and preserves both value-count checks and the inner call when present. [Binding code generation](../pkgs/webracket-lib/compiler/compiler.rkt#L19986)

The other 33 executions involving pre-existing nonempty bindings perform further work in a nested body. One structure definition binds five values, builds a field accessor, and supplies four values to the outer binding. The general case must preserve that computation and both arities. Also inspect allocations emitted on function entry, such as sequence backing arrays and case-lambda arm arrays. Moving these across a function boundary can allocate on a skipped path. [Case-lambda arm storage](../pkgs/webracket-lib/compiler/compiler.rkt#L18845) · [Sequence storage](../pkgs/webracket-lib/compiler/compiler.rkt#L19213)

## Empty groups whose normalized body starts with another binding

Of the 1,851 remaining immediate zero-argument closure constructions, **1,035 (55.9%)** came from 26 sites where a single ordinary binding had an empty `let-values` at the root of its RHS and another `let-values` at the head of the normalized body. The second group was empty in 631 executions and bound an ANF-generated operand temporary in 404. Only 11 executions already had both groups at the head before normalization. The other 1,024 were in chunk 3. Both closure-analysis modes gave the same attribution.

| Work inside the wrapper | Executions |
| --- | ---: |
| Arithmetic or `car`/`cdr` before a treelist operation, or singleton treelist construction before `cons` | 602 |
| `build-list` with a capturing procedure, then `list->treelist` and `cons` | 400 |
| Nested bindings, calls, and control flow ending in `cons` | 22 |
| Structure-property setup ending in a five-value `make-struct-type` binding | 11 |

The production compiler represents each eligible initializer as a `scoped-rhs` computation and emits a Wasm block that produces its result. All six chunks then produced byte-identical output. The immediate allocation count fell from **1,851 to 816** in both closure-analysis modes. The count of all executed closure constructors fell by the same 1,035 in each mode. A narrower post-ANF experiment handling only the first two rows reached 849.

The block evaluates once at the original call site and delivers its result to the enclosing clause's arity check. The original bindings retain their scopes and value-count checks, including the zero-value check for `[() rhs]`. Source procedures such as the `build-list` callback retain their closures. Full alpha-renaming gives each Wasm local a unique name. The enclosing function declares those locals, and the block initializes them whenever execution reaches the RHS. [Normalizer](../pkgs/webracket-lib/compiler/compiler.rkt#L10761) · [Wasm emitter](../pkgs/webracket-lib/compiler/compiler.rkt#L19090)

The dedicated ANF form survives `begin` flattening and is eligible for the existing forwarding rewrite. In the prototype, omitting forwarding support reintroduced an enclosing wrapper in 1,024 executions. Regressions check the forwarding case, effect order on an arity error, a five-value result, and placement of vector, string, and case-lambda backing arrays inside the taken branch. [Forwarding and allocation placement](../test/anf-let-values-test.rkt#L119) · [Value counts](../test/test-trivial-let-values.rkt#L202)

## Single-clause initializers with an ANF-generated operand temporary

Of the 816 executed wrappers left after the scoped-block change, **627 (76.8%)** occur at 137 sites where the normalized RHS begins with a binding created by `Expr/name`. In 452 executions the initializer builds the predicate and handler lists for `catch*`, which implements `with-handlers`. The outer clause expects one value in 621 executions, three in two, and five in four. [Operand normalization](../pkgs/webracket-lib/compiler/compiler.rkt#L10893) · [Handler lowering](../pkgs/webracket-lib/compiler/compiler.rkt#L2608)

The production normalizer marks each operand binding when `Expr/name` creates it. Under full alpha-renaming, an ordinary single clause with that mark on its leading binding uses `scoped-rhs` around the complete normalized initializer. Checking the mark distinguishes generated temporaries from source bindings exposed while normalizing an operand. All six chunks produced byte-identical output. The immediate allocation count fell from **816 to 189** in both closure-analysis modes, with the same counts for every other closure-constructor category. The six chunks removed 136, 185, 85, 125, 88, and 8 allocations respectively. Of the 189 outside this group, 33 start with a pre-existing nonempty binding, 141 have other single-clause initializers, and 15 belong to multi-clause bindings.

The temporary checks that its operand returns one value before the next operand runs. The outer clause checks the final result separately. Function-local storage initializes when execution reaches the scoped block. Focused comparisons with native Racket exercised guarded reads, lexical capture, skipped branches, handler order, re-raising, and multiple values. The `catch*` predicates, handlers, and protected body retain their procedure values. The regression suite checks that an operand arity error stops evaluation before the next operand or call, and that an outer arity error occurs after the call. [Guard and handler lowering regressions](../test/anf-let-values-test.rkt#L118) · [Runtime regressions](../test/test-trivial-let-values.rkt#L92)

## Other single-clause initializers in the 189-allocation baseline

The 141 wrappers in this category executed at 101 sites. The table counts the root of each normalized initializer, so a call through a variable with a lambda argument appears in the application row.

| Normalized RHS | Executed wrappers | Executed sites | Work inside the wrapper |
| --- | ---: | ---: | --- |
| Primitive call with an ordinary lambda operand | 69 | 44 | `build-list` (22), `make-input-port` (10), `build-vector` (7), and other callback-taking primitives (30) |
| Application through a variable | 35 | 35 | Zero to three arguments. Eighteen calls take a lambda argument. |
| `letrec-values` binding one ordinary lambda | 30 | 15 | Named loops with two parameters. Each calls the recursive procedure it creates. |
| `begin` ending in `(values)` | 6 | 6 | Four hash mutations and two string mutations. The enclosing clause expects zero values. |
| `vector` on plain operands | 1 | 1 | A mutable vector and its backing array. |

The production normalizer emits `scoped-rhs` for these five shapes under the existing single-clause and full alpha-renaming guards. Primitive calls with ordinary operands still take the direct path when eligible. [Normalizer](../pkgs/webracket-lib/compiler/compiler.rkt#L10767) The immediate allocation count fell from **189 to 48** with closure analysis both off and on. Plain and instrumented outputs matched the baseline byte for byte in all six chunks, and every other measured closure-constructor category retained its count. The 48 comprise 33 initializers starting with an existing nonempty ordinary binding and 15 allocations from multi-clause bindings.

The block evaluates the complete normalized initializer. The caller still checks zero, one, or multiple results, including the two returned by `splitf-at` and `splitf-at-right`, and the five returned by `make-struct-type`. Generating the block in value position lets an ordinary call return to its receiving binding. A regression closes two ports in reverse order after their initializers return and observes each callback’s captured tag. The vector's backing-array allocation stays inside a taken branch. [Scoped block emitter](../pkgs/webracket-lib/compiler/compiler.rkt#L19131) · [Callback and value-count regressions](../test/test-trivial-let-values.rkt#L118)

The recursive guard accepts one binder initialized by an ordinary lambda. The existing recursive binding emitter allocates the closure and patches captures before the body runs. Native and Wasm checks exercised escaping recursive closures, arity failures, and 25,000 tail iterations followed by work in the caller. A mutually recursive pair retained its wrapper. [Recursive binding emitter](../pkgs/webracket-lib/compiler/compiler.rkt#L20103)

## The final 48 executions in test-basics

Before the final two rewrites, the production counter recorded 48 immediately invoked zero-argument wrapper allocations at 43 sites. The attribution was identical with closure analysis off and on. A site can run more than once.

| Ordinary binding | Work inside the wrapper | Sites | Executions |
|---|---|---:|---:|
| Single clause | Structure expansion binds five results, constructs field accessors or mutators, then returns four or five values | 11 | 11 |
| Single clause | Treelist `for/fold` initializes and runs a loop over a range or list | 9 | 12 |
| Single clause | `for/list` builds a reversed list in a nested binding, then `alt-reverse` finishes it | 7 | 9 |
| Single clause | A `let*` builds successive immutable hashes and collects root metadata and lookup results | 1 | 1 |
| Multiple clauses | Ordinary procedure call on atomic operands, including four structure constructor calls and six `shape` calls | 10 | 10 |
| Multiple clauses | ANF binds `(hasheq)` before calling `shape` | 1 | 1 |
| Multiple clauses | ANF binds a `hash-map` result before `sort` | 3 | 3 |
| Multiple clauses | `hash-for-each` takes a callback that captures an accumulator | 1 | 1 |

**Single-clause guard.** For 24 of the 33 executions the input to ANF already starts with a nonempty ordinary binding. The other nine start with `alt-reverse`. Normalizing its operand exposes a nonempty binding at the head of the RHS. Under full alpha-renaming, the normalizer puts the complete RHS in a `scoped-rhs` block when it begins with a nonempty ordinary `let-values`. The existing forwarding rule can then reassociate its eligible cases directly. Both paths preserve the inner and outer binding checks. For example, nine structure definitions check five values inside and four outside. The remaining two check five in both places. [Structure example](../test/test-basics.rkt#L353) · [Operand-exposed binding](../test/test-basics.rkt#L5018)

**Multi-clause guard.** The 15 allocations occur in five binding groups. Their normalized forms are an ordinary application, a binding of an ANF-generated operand temporary, or a primitive application with an ordinary lambda operand. Under full alpha-renaming, the normalizer applies the guard independently to each ordinary initializer. Other eligible siblings use the existing direct path. The eleven-clause hash test, for example, has seven wrapped `shape` calls interleaved with four direct metadata reads. [Hash iteration and mapping](../test/test-basics.rkt#L7084) · [Eleven-clause binding](../test/test-basics.rkt#L7853)

The expansion and alpha-renaming passes resolve every sibling RHS in the outer environment. The Wasm emitter evaluates each initializer in order and checks its own target count before moving to the next. A separate `scoped-rhs` per selected initializer preserves those boundaries and emits its local initializations when that clause runs. Lambda operands still produce callable closures with their captures. [Lexical binding](../pkgs/webracket-lib/compiler/compiler.rkt#L8062) · [Scoped RHS emitter](../pkgs/webracket-lib/compiler/compiler.rkt#L19131) · [Ordered value-count checks](../pkgs/webracket-lib/compiler/compiler.rkt#L20069)

The isolated single-clause rewrite reduced the count from 48 to 15. The production compiler implements both rewrites. All six chunks now record zero immediate zero-argument wrapper allocations with closure analysis both off and on. Total executed closure constructions fell from 3,210 to 3,162 with analysis off and from 3,078 to 3,030 with analysis on. Every other constructor category matched by chunk. Plain and instrumented outputs matched production byte for byte, including the two existing false results for `inexact-real?` and `printer boolean parameters`. [Single-clause measurements](../local/anf-last48-analysis/single/summary.json) · [Production measurements](../local/anf-last48-production/summary.json)

Focused native and Wasm runs distinguished an inner five-value failure from an outer four-value failure, exercised shadowing in an operand and between sibling clauses, and verified that an escaping callback kept its outer value. In a group expecting one, two, zero, and one result respectively, each failing check suppressed all subsequent effects. Inspection of the generated Wasm placed a vector's backing-array initialization inside the selected branch and the relevant initializer. [Nested-binding cases](../local/anf-last48-analysis/single/cases.rkt) · [Multi-clause cases](../local/anf-last48-analysis/groups/cases.rkt)

The runtime regression checks nested five-to-four value conversion, distinguishes inner and outer arity failures, and traces a three-clause group that expects one, two, then zero values. Native Racket and all eight Wasm configurations produced the expected traces and kept sibling reads bound to the outer variable. [Runtime fixture](../test/test-trivial-let-values.rkt#L136) · [ANF guard regressions](../test/anf-let-values-test.rkt#L96)

## Measured payoff across the six chunks

The comparison used the audited `compiler.rkt` from `7f5dea4d` and the compiler after the last 48 rewrites, both loaded with the same current driver and runtime. The shared runtime was 1,096,231 bytes in both builds. Program sizes below sum the six program modules. Each time is the median of whole six-chunk runs after one warm-up, alternating compiler order. Five compile rounds used an already loaded compiler with early simplification and the frontend cache disabled. Twelve execution rounds ran each chunk in a fresh Node 26.3.1 process. The entry timer surrounds the call to the Wasm export and includes program initialization and result construction. The process timer also includes startup, module loading and output. All outputs matched the existing result trees. [Timing data](../local/closure-payoff/timings.json)

| Metric | Closure analysis off, original → current | Closure analysis on, original → current |
|---|---:|---:|
| Executed closure constructions | 29,962 → 3,162 | 29,834 → 3,030 |
| Program Wasm bytes | 2,477,558 → 2,265,220 | 2,365,033 → 2,165,168 |
| Compile time | 5.42 → 5.31 s | 5.59 → 5.37 s |
| Wasm entry time | 206.2 → 192.4 ms | 202.0 → 188.1 ms |
| Whole Node process time | 644.0 → 621.1 ms | 630.3 → 618.1 ms |

Entry time fell in all twelve paired rounds in both modes. Compilation improved in four of five rounds with analysis off and three of five with it on, so the compile-time difference is less certain. These timings describe one pass over the test workload in fresh instances. [Benchmark harness](../local/closure-payoff/bench.rkt) · [Execution harness](../local/closure-payoff/runtime.py)

## Zero-capture procedures after wrapper removal

With closure analysis off, 1,593 ordinary zero-capture constructions came from 1,175 sites. With analysis on, 1,524 came from 1,106 sites. In either mode, 71 sites ran more than once, accounting for 489 constructions. Creating at most one procedure per site and instance would save 418 constructions. Of those, 401 came from repeated `with-handlers` callbacks, including 387 from `(lambda (exn) (exn-message exn))`. The other 17 came from callbacks to `build-list`, `build-vector`, `map` and `andmap`. [Attribution](../local/closure-payoff/profile.json)

An isolated Wasm experiment cached just the 67 repeated handler sites on first use and removed 401 constructions in each mode. Caching all 71 repeated sites removed 418. These experiments used the observed site list to measure the opportunity. A compiler rule would need to establish that the generated handler list is private to `catch*`, that each procedure has zero captures and stable metadata, and that reuse is confined to one source lambda in one instance. [Experimental counts](../local/closure-payoff/experiments.json) · [Handler dispatch](../pkgs/webracket-lib/compiler/runtime-wasm/core/exceptions.rkt#L594)

Racket permits a source lambda to reuse a procedure from an earlier evaluation of that same lambda. In a factory probe, native Racket and WebRacket both produced two distinct keys in a `hasheq` table. Sharing the returned closure changed that count to one. Sharing only the empty environment preserved both keys. [Racket object identity](https://docs.racket-lang.org/reference/Equality.html#%28part._model-eq%29) · [Identity probe](../local/closure-payoff/identity.json)

The first optimization shared `$empty-free` for zero-length environments. The later `$ArrayClosure` change removed that global. Ordinary and recursive allocations count an array only when they construct one. A factory can still return distinct procedures with separate identity hashes. [Allocation and identity regressions](../test/debug-allocation-regression.rkt)

The compiler also caches a closed unary handler when ANF introduces a private temporary for a singleton handler list immediately consumed by `catch*`. Each lifted label has its own nullable global per Wasm instance. The first evaluation creates the procedure. Skipped paths allocate nothing, and the handler list and protected thunk remain fresh. Capturing handlers still receive a new procedure on every evaluation.

| Dynamic allocations across six `test-basics` chunks | Analysis off | Analysis on |
|---|---:|---:|
| Empty capture arrays | 1,597 → 0 | 1,528 → 0 |
| Procedures | 3,162 → 2,761 | 3,030 → 2,629 |
| Immediately invoked zero-argument wrappers | 0 → 0 | 0 → 0 |

Both modes saved 401 procedure allocations across 67 repeatedly evaluated handler sites. All twelve runs preserved the prior output byte for byte, including the existing false leaves for `inexact-real?` and `printer boolean parameters`. [Production comparison](../local/closure-handler-production/summary.json)

## Single-capture closures

Both pipelines now use `$Closure1` for one captured value. The compiler chooses the layout from the converted capture list. A closure keeps its value in `$free0`. The initial layout also inherited an array field that held `$empty-free`. If the variable is mutable, the field holds the shared box. Recursive closures patch the field after allocation. The allocation counter now includes recursive closure shells, case closures and their arms. [Layout selection](../pkgs/webracket-lib/compiler/compiler.rkt#L17025) · [Mutation and recursion regressions](../test/debug-allocation-regression.rkt#L193)

| Dynamic allocations across six `test-basics` chunks | Analysis off | Analysis on |
|---|---:|---:|
| Single-capture arrays | 1,190 → 0 | 0 → 0 |
| Procedures using `$Closure1` | 0 → 1,190 | 1,151 → 1,151 |
| Total procedures | 2,761 → 2,761 | 2,629 → 2,629 |

All twelve outputs matched the preceding build byte for byte. At this stage the default pipeline still used separate arrays for 255 double captures, 82 triple captures and 20 larger environments. [Production counts](../local/closure-one-capture-production/summary.json)

With analysis off, the six program binaries totaled 2,269,801 bytes before and 2,265,065 bytes after the change. These warm builds used identical source chunks and matching import names. The comparison excludes the shared runtime. A cold build of chunk 3 imported 135 additional globals, so comparing that build with a warm build would overstate the savings. [Paired binary sizes](../local/closure-one-capture-production/warm-size.json)

## Two- and three-capture closures

Both pipelines now use `$Closure2` and `$Closure3` for two and three captures. The default build removed all 255 two-slot arrays and all 82 three-slot arrays. The 20 remaining arrays hold four values (19 arrays, 95%) or six values (one array, 5%). Analysis already enabled both layouts, so its counts stayed the same.

| Six `test-basics` chunks | Default before → after | Reduction | Analysis on before → after | Reduction |
|---|---:|---:|---:|---:|
| Capture arrays | 357 → 20 | 337 (94.4%) | 15 → 15 | 0 (0%) |
| Procedures | 2,761 → 2,761 | 0 (0%) | 2,629 → 2,629 | 0 (0%) |
| **Procedures and capture arrays** | **3,118 → 2,781** | **337 (10.8%)** | **2,644 → 2,644** | **0 (0%)** |

Across all three inline layouts, the default build now avoids 1,527 of the original 1,547 nonempty capture arrays (98.7%). The program binaries with matching imports totaled 2,263,326 bytes, down 1,739 bytes (0.077%) from the single-capture baseline. This excludes the shared runtime. All 12 runs (100%) preserved the preceding output, including the two known false leaves. [Measurements](../local/closure-small-production/summary.json) · [Capture and allocation regressions](../test/debug-allocation-regression.rkt#L222)

## Unused environment loads

The compiler emits the `$free` local and its initial load together only when the generated body or a local initializer needs the array. Ordinary argument setup and arity checks are unchanged. The startup matcher now recognizes closed wrappers without an environment load and single-capture wrappers that read `$Closure1.$free0` directly. [Emitter](../pkgs/webracket-lib/compiler/compiler.rkt#L20551) · [Startup matcher](../pkgs/webracket-lib/compiler/runtime-wasm/bridge-startup-thunks.rkt#L127)

| Six `test-basics` chunks | Before | After | Saved | Reduction |
|---|---:|---:|---:|---:|
| Emitted environment loads, analysis off | 4,830 | 14 | 4,816 | 99.71% |
| Emitted environment loads, analysis on | 4,781 | 12 | 4,769 | 99.75% |
| Program bytes, analysis off | 2,263,326 | 2,181,426 | 81,900 | 3.62% |
| Program bytes, analysis on | 2,169,623 | 2,088,618 | 81,005 | 3.73% |

These are static instruction counts and warm program binary sizes with matching imports, excluding the shared runtime. Each removed load also removed one local declaration. All 12 outputs matched the preceding build, including the two known false leaves. Dynamic procedure counts were unchanged at 2,761 off and 2,629 on (0% change). [Production measurements](../local/closure-pruned-production/summary.json) · [Chromium startup results](../local/verify-separate/runs/20261212T125827-browser-et4nh1v6/browser-results.json)

## Removing the inherited array reference

Only `$ArrayClosure` and its subtypes now carry `$free`. The compiler keeps the inline limit at three captures. Closed procedures, inline procedures and `case-lambda` dispatchers each lose one field. The latter still own the arity table and array of arms. [Layouts](DESIGN-closure-conversion.md#71-runtime-type-definitions) · [Recursive capture and reflection tests](../test/debug-allocation-regression.rkt)

| Analysis | Generated closures | Array-backed | One field smaller | Struct fields before → after | Reduction |
|---|---:|---:|---:|---:|---:|
| Off | 2,761 | 20 (0.72%) | 2,741 (99.28%) | 24,070 → 21,329 | 11.39% |
| On | 2,629 | 15 (0.57%) | 2,614 (99.43%) | 22,876 → 20,262 | 11.43% |
| Both runs | 5,390 | 35 (0.65%) | 5,355 (99.35%) | 46,946 → 41,591 | 11.41% |

The counts weight each emitted layout by the number of times its constructor ran in the six `test-basics` chunks. They include inherited fields and exclude array elements, runtime-internal procedures, object headers and padding. Actual heap bytes depend on the Wasm engine. All 12 outputs matched the preceding build at `6afde66e5`, including the existing false leaves for `inexact-real?` and `printer boolean parameters`. The number of generated closures and nonempty capture arrays stayed the same in both modes. [Measurements](../local/closure-array-production/summary.json)

With warm builds, the only import removed was `$empty-free`. Combined program Wasm across the six chunks fell from 2,181,426 to 2,178,267 bytes with analysis off (3,159 bytes, 0.14%) and from 2,088,618 to 2,085,689 with analysis on (2,929 bytes, 0.14%). The separate runtime grew from 1,096,224 to 1,096,275 bytes (51 bytes, 0.005%).

## Closure analysis readiness

Direct calls with a mismatched fixed or rest arity now retain the procedure for checked dispatch. This preserves the name and expected count in the error and avoids repacking too few arguments. [Call-context regressions](../test/cc-use-context-regression.rkt)

A two-module check exercised skipped and repeated handlers, a rest-arity failure and escaping closures with one, two and three captures. The two larger closures share a mutable variable. Both modes produced the same result with the provider source present and with only its published artifacts. Repeating each build performed zero expansions, compilations, assemblies or links. Keep analysis opt-in pending a disable flag and broader separate-compilation and browser coverage. [Source-free results](../local/verify-separate/runs/20261212T122738-tests-4qfpu2xh/00-modules.stdout.log)

## Remaining wrappers

- **Module and top-level definitions.** `define-values` already accepts a full `Expr`; its emitter evaluates into a temporary and then checks and publishes the values. Give it a separate change using `Expr(E, id)` for supported destinations. Reconcile startup code that recognizes wrapper labels, exported debug identities, and procedure/allocation probe counts before switching this path. Preserve source locations for real callbacks and verify source-free linking. Treat `define-syntaxes` separately. [Definition emitter](../pkgs/webracket-lib/compiler/compiler.rkt#L20569) · [Startup expectations](../test/test-literal-startup-thunks.rkt#L39) · [Callback source maps](../test/test-callback-source-map.rkt)
- **Recursive bindings.** Keep residual `letrec-values` on its current path. Its emitter allocates closure shells and fills captures so peers can refer to each other. Ordinary clauses produced by earlier `letrec` lowering already benefit from the first change. Revisit residual recursive RHSs only with a specific example and a proof that early reads, assignment, and mutual capture still work. [Recursive binding emitter](../pkgs/webracket-lib/compiler/compiler.rkt#L20035) · [Initialization regressions](../test/letrec-initialization-regression.rkt)

## Acceptance

- Compare native Racket and Wasm on values, exceptions, and the effects observed before each exception. A first clause that records `A` and supplies two values to one binder must raise before a later clause records `B`. A sibling RHS shadowed by a new binder must see the outer variable. Include zero binders, multiple binders, a guarded read, an unselected failing branch, and `begin0` with multiple results. [Binding regressions](../test/trivial-let-values-regression.rkt) · [Conditional tests](../test/if-test-values-regression.rkt) · [Guarded reads](../test/discarded-top-read-regression.rkt)
- Run the focused cases through `tools/verify-separate.py tests --racket <selected-racket>`. Repeat the pass-shape and semantic comparisons with closure analysis and early simplification on and off. Exercise supported `letrec` strategies on the recursive fixtures. For the definition change, include instrumented startup, source-free artifacts, and the browser startup check. [Verification runner](../tools/verify-separate.py) · [Startup artifact tests](../test/test-startup-binding-roles-artifacts.rkt)
- At the `add1` site, require the primitive directly in the clause, no lifted wrapper label, and no closure, capture array, or argument array for that wrapper. Compare pass output, emitted Wasm, and dynamic counts on identical workloads. A prior six-chunk `test-basics` run counted **26,800** immediately invoked zero-argument closure constructions with closure analysis both off and on. Attribute the removed subset to ANF sites by source and shape. For top-level changes also measure Wasm size, largest initializer, and browser startup time.
