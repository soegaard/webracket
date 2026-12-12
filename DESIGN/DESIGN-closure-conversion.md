# DESIGN-closure-conversion.md

This document explains closure conversion.

It answers four questions:

1. What is closure conversion?
2. Which analysis is needed before we can do it?
3. How is it implemented now in `compiler.rkt`?
4. Which representations and current design constraints shape the implementation?


## 1. What closure conversion is

A lambda can use variables that are not parameters of the lambda
itself.

Example:

```racket
(let ([y 10])
  (lambda (x) (+ x y)))
```

The lambda has one parameter, `x`, but it also uses `y`.
When the lambda is called later, `y` still needs to be available.

That is the job of a closure.

A closure is:

- code
- plus the saved values of the free variables used by that code

So this source program:

```racket
(let ([y 10])
  (lambda (x) (+ x y)))
```

is turned into something like:

```text
closure(
  code = label:add-y,
  free = [10]
)
```

and the code at `label:add-y` is changed so that it reads `y` from the
saved environment instead of from the original lexical scope.


## 2. Why we need closure conversion

Racket source code uses lexical scope.
WebAssembly does not have lexical closures built in.

That means the compiler must make closures explicit.

Informally:

```racket
(lambda (x) body)
```

becomes:

```text
make-a-closure(label-for-body, saved-free-variables)
```

and every reference to a free variable inside `body` becomes something
like:

```text
read slot i from the closure's saved environment
```


## 3. A small example

Start with:

```racket
(let ([y 10])
  ((lambda (x) (+ x y)) 5))
```

Before closure conversion, the lambda can mention `y` directly.

After closure conversion, we conceptually get:

```text
let y = 10
let clos = closure(label1, [y])
call clos with 5
```

and the lifted code becomes:

```text
label1(closure, args):
  x = first argument
  y = free variable 0 from closure
  return (+ x y)
```

So closure conversion does two big things:

- it lifts lambda bodies into separately named code labels
- it makes the environment explicit


## 4. What counts as a free variable

A free variable of a lambda is a variable that the lambda uses, but does
not bind itself.

Example:

```racket
(lambda (x) (+ x y))
```

Free variables:

- `y`

Not free:

- `x`
- `+`

Another example:

```racket
(let ([a 1]
      [b 2])
  (lambda (x)
    (let ([y 3])
      (+ a x y b))))
```

Free variables of the lambda:

- `a`
- `b`

Not free:

- `x`
- `y`

This analysis is the foundation of closure conversion.
If we get the free variables wrong, then the generated closure saves the
wrong values.


## 5. Which analysis is needed

At minimum, closure conversion needs:

- free-variable analysis
- a way to give each lambda a stable code label

In practice, a stronger closure conversion pass can also use:

- classification of lambdas
- caller information
- information about which lambdas are only called directly
- extended free-variable analysis


### 5.1 Free-variable analysis

For each lambda, we must compute the variables it captures.

Example:

```racket
(lambda (x) (+ x y z))
```

Free variables:

- `y`
- `z`

Then the closure can be represented as:

```text
closure(label, [y, z])
```


### 5.2 Stable labels

Each lifted lambda body needs a label so other generated code can call
it.

Example:

```text
label17
label18
label19
```

The exact names do not matter.
What matters is that each lambda gets a unique name.


### 5.3 Optional but useful: classifying lambdas

Not every lambda needs the full general closure treatment.

There are three useful categories:

- lambdas that really need closures
- lambdas with no free variables
- lambdas that are only ever called directly from known places

Example of a lambda with no free variables:

```racket
(lambda (x) (+ x 1))
```

This lambda does not need to save any environment.
It may still need to exist as a procedure value if the program passes it
around.

Example of a recursive helper that is only called directly:

```racket
(letrec ([loop (lambda (n)
                 (if (= n 0)
                     0
                     (loop (- n 1))))])
  (loop 10))
```

If `loop` is never passed around as a value, then we may not need a
full heap closure for it.

These are different properties:

- "has no free variables" means there is no environment to save
- "is only called directly" means we may be able to avoid treating it
  as a first-class procedure value


### 5.4 Extended free-variable analysis

Ordinary free-variable analysis tells us what a lambda uses directly.

Sometimes that is not enough.

Suppose one directly-called helper calls another directly-called helper.
Then the caller may need access not only to its own free variables, but
also to variables that it must pass onward to the callee.

Example:

```racket
(let ([z 10]
      [w 20])
  (letrec ([g (lambda (x) (+ x w))]
           [f (lambda (y) (g (+ y z)))])
    (f 1)))
```

The direct free variables are:

- `g` uses `w`
- `f` uses `g` and `z`

If `g` is treated as a directly-called helper, then `f` will need `w`
available too, so that `f` can pass it along when calling `g`.

So `f` may need more than its ordinary free-variable set.

This larger set is often called the extended free-variable set, or just
the set of variables that the binder needs.

Informally:

```text
extended(f) =
  direct free vars of f
  plus the extended needs of directly-called helpers called by f
```

This is a backwards-flow problem, not just a simple recursive tree
walk.

In Shivers' formulation, the analysis is especially important for
first-order lambdas, because they do not receive a closure record.
Instead, their callers pass needed values directly.

That makes the "what do I need to have available?" question transitive.


## 6. The main rewrite performed by closure conversion

Ignoring details, the rewrite looks like this:

```racket
(lambda (x) body)
```

becomes:

```text
(closure label free-vars ...)
```

and a new top-level code definition is added:

```text
(define-label label
  (converted-lambda body'))
```

where:

- `body'` is the converted body
- references to free variables are rewritten to closure-environment
  accesses

That is the ordinary closure-backed shape.

The current compiler still uses that as its baseline representation, but
it now also recognizes some narrower direct-helper cases.

So conceptually there are two layers:

- the fundamental closure-conversion rewrite:
  - lift code
  - make the environment explicit
- narrower helper-specific lowerings:
  - keep the lifted label
  - but avoid some closure allocation or ordinary closure-entry costs

The second layer does not replace closure conversion.
It specializes it in cases where analysis proves that the full
closure-backed path is not needed.


## 7. Closure representations in the current compiler

Closure analysis runs on every compilation. The comparisons labeled
“Analysis off” and “Analysis on” below record earlier experiments.
The “on” column describes the behavior selected for the compiler.


### 7.1 Runtime type definitions

The compiler and runtime share [these Wasm types](../pkgs/webracket-lib/compiler/runtime-wasm/shared-types.rkt).

The most important closure-related definitions are:

```wat
(type $Args      (array (mut (ref eq))))
(type $Free      (array (mut (ref eq))))

(type $ProcedureInvoker
      (func (param $proc (ref $Procedure))
            (param $args (ref $Args))
            (result (ref eq))))

(type $ClosureCode  (func (param $clos (ref $Closure))
                          (param $args (ref $Args))
                          (result (ref eq))))
(type $UnaryClosureCode (func (param $clos (ref $Closure))
                              (param $arg (ref eq))
                              (result (ref eq))))
(type $BinaryClosureCode (func (param $clos (ref $Closure))
                               (param $left (ref eq))
                               (param $right (ref eq))
                               (result (ref eq))))
(type $KnownCode0   (func (param $args (ref $Args))
                          (result (ref eq))))
(type $KnownCode1   (func (param $env0 (ref eq))
                          (param $args (ref $Args))
                          (result (ref eq))))

(type $ProcedureInfo
      (struct
        (field $arity  (ref eq))
        (field $realm  (ref eq))
        (field $invoke (ref $ProcedureInvoker))))

(type $Procedure
      (sub $Heap
           (struct
             (field $hash (mut i32))
             (field $name (ref eq))
             (field $info (ref $ProcedureInfo)))))

(type $Closure
      (sub $Procedure
           (struct
             (field $hash     (mut i32))
             (field $name     (ref eq))
             (field $info     (ref $ProcedureInfo))
             (field $debug-id (ref eq))
             (field $code     (ref func)))))
```

Each subtype repeats the five fields of `$Closure`, shown as `...` below.
Case dispatchers, structure constructors and mutators narrow the immutable
code field to `(ref $ClosureCode)`. Structure predicates use
`(ref $UnaryClosureCode)`. Structure accessors retain `(ref func)` because
field-specific and indexed accessors have different signatures.

```wat
(type $ArrayClosure
      (sub $Closure
           (struct ... (field $free (ref $Free)))))

(type $CaseClosure
      (sub $Closure
           (struct ... (field $arities (ref $I32Array))
                       (field $arms (ref $Array)))))


(type $Closure1
      (sub $Closure
           (struct ... (field $free0 (mut (ref eq))))))

(type $Closure2
      (sub $Closure
           (struct ... (field $free0 (mut (ref eq)))
                      (field $free1 (mut (ref eq))))))

(type $Closure3
      (sub $Closure
           (struct ... (field $free0 (mut (ref eq)))
                      (field $free1 (mut (ref eq)))
                      (field $free2 (mut (ref eq))))))
```

These definitions already show the main representation split:

- eligible unary closures use `$UnaryClosureCode` and take their operand directly
- eligible binary closures use `$BinaryClosureCode` and take both operands directly
- other closure-backed calls use `$ClosureCode` and receive an argument array
- known direct-helper entries use `$KnownCode0` or `$KnownCode1`
- closure values themselves are still `$Procedure` values
- captured env payload may live in `$Free` or in the inline
  `$Closure1`/`$Closure2`/`$Closure3` fields

The compiler uses the converted capture list to select the
layout. With no captures the five fields of `$Closure` suffice. One to
three captures go directly in mutable fields. Four or more go in the
`$Free` array of an `$ArrayClosure`. Recursive bindings patch individual
fields or array elements after allocation. The array reference is immutable.
A `$CaseClosure` holds the arity table and the arms, each of which has
its own layout.

Runtime procedures with array-based payloads, including structure operations,
also use `$ArrayClosure` or a subtype. Property reflection tests for
`$ArrayClosure` before reading the array. The number of captures is
independent of the entry's calling convention.

### 7.2 Ordinary closure-backed helpers

This is the full general case.

The helper is represented as:

- a closure value
- carrying a closure payload
- pointing to a lifted label

Its lifted code reads captured variables through the closure env view.

This path is needed when the helper must behave like an ordinary
procedure value:

- it can escape
- it can be stored or returned
- it may be called through generic procedure machinery
- or the specialized helper predicates do not apply


### 7.3 Direct helpers with known entries

Some helpers are classified as `direct`.

These helpers may get specialized known-helper entries such as:

- `known0`
- `known1`

The important point is:

- “direct” does not automatically mean “not closure-backed”

A helper can have:

- a known direct-call entry
- and still keep an ordinary closure-backed entry

This is the transition-tax case that the analysis scripts have been
measuring.


### 7.4 Known-only helpers

Known-only helpers are the cases where the compiler can delete the
ordinary closure-backed path entirely.

For these helpers:

- direct calls use the known-helper entry
- no helper closure allocation remains
- no ordinary closure-backed entry remains

The currently active known-only buckets are:

- `known0-only`
- `known1-only`

These are not just ABI classifications.
They are deletion classifications.


### 7.5 Lifted-body env layout versus closure payload layout

The current implementation distinguishes:

- the env layout used by the lifted body
- the env layout stored in a closure payload

These correspond to:

- `body-layout-of`
- `closure-env-of`

They may coincide, but they are not the same concept.

This matters because:

- a helper body may use a propagated direct-helper env view
- while closure allocation still follows the ordinary closure payload
  layout

So the compiler now treats env access and closure storage as related but
separate design questions.


### 7.6 Why representation matters

Most of the recent work in this area turned out not to be about adding
another ABI name.

It turned out to be about representation cost:

- can we avoid closure allocation?
- can we avoid the ordinary closure-backed entry?
- can we avoid growing closure payload elsewhere?

That is why the current design distinguishes:

- closure-backed helpers
- known-entry helpers
- known-only helpers

This representation split is now more important than the older
“everything is a closure” story.

### 7.7 Sharing immutable procedure metadata

`$ProcedureInfo` holds `$arity`, `$realm` and `$invoke`. Each procedure
keeps its own `$hash` and `$name`. Closures also keep their `$debug-id`,
`$code` and captures. The mutable identity hash belongs to
one object. Names vary too much to share efficiently. The split runtime
has 1,445 primitive constructor sites with 1,444 distinct name/arity/realm
combinations, 37 arity/realm combinations and 47 arity/realm/invoker
combinations.

After pruning and splitting, the [compiler pass](../pkgs/webracket-lib/compiler/runtime-wasm/procedure-info.rkt)
emits a private lazy getter for each distinct constant tuple in a module.
Each module instance owns its cache. A getter checks the current realm
against the cached realm so an early call during startup cannot leave a
placeholder in use once the realm symbol is ready. Only literal arities
and private read-only arity tables qualify. Dynamic inputs and global
initializers retain their own descriptors.

An earlier Wasm experiment rewrote both sides of the split boundary
after self-capture elimination. Each variant replaced the selected fields
in the common `$Procedure` prefix with one descriptor reference. A lazy
getter per constant tuple shared the descriptor within the module
instance. Dynamic tuples such as wrappers with a caller-provided realm
received fresh descriptors.

The counters covered 5,390 generated closures and 20,018 runtime-created
objects across the two runs. The latter include primitive procedures and
instances of `$Struct`, which also inherits `$Procedure`. The table counts
all fixed fields on these 25,408 objects plus fields on new descriptors.
It excludes global initializers, array elements, cache globals, object
headers and alignment. The baseline was 182,396 fields. The binary totals
include six programs and one runtime per mode.

| Shared fields | Extra descriptors | Fields saved, off | Fields saved, on | Total field change | Wasm bytes changed |
|---|---:|---:|---:|---:|---:|
| Arity, realm | 831 (+3.27%) | 11,938 | 11,808 | −23,746 (−13.02%) | −14,747 (−0.23%) |
| Arity, realm, invoker | 962 (+3.79%) | 24,094 | 23,836 | −47,930 (−26.28%) | −21,846 (−0.34%) |
| Name, arity, realm | 18,558 (+73.04%) | −2,363 | −2,495 | +4,858 (+2.66%) | +168,114 (+2.60%) |

For generated closures alone, the three-field arity/realm/invoker
descriptor saved 5,366 of 21,212 fields with analysis off and 5,108 of
20,260 with analysis on. That includes 52 and 50 descriptors respectively.
All 36 program outputs matched the unmodified build, both with and without
counters. [Experiment](../local/closure-self-production/experiment.py) ·
[Measurements](../local/closure-self-production/studies/)

Moving `$invoke` adds a dependent read to generic calls. A Node 26.3.1 loop
made two million indirect calls per sample with analysis enabled. Across
six fresh processes per variant, discarding two warmups and retaining
five samples each, median times were 43 ms for the baseline and 42 ms for
both arity-first variants. This small difference does not establish a
speedup. [Workload](../local/closure-self-production/workload.rkt) ·
[Samples](../local/closure-self-production/bench/times.json)

The [production measurements](../local/procedure-info/measurements.json)
compare the three-field implementation with `b0874508b` using the same
counting rules. All twelve `test-basics` outputs matched the baseline.

| Closure analysis | Procedure objects | Extra descriptors | Fields before | Fields including descriptors | Fields saved | Wasm bytes saved |
|---|---:|---:|---:|---:|---:|---:|
| Off | 12,770 | 482 (+3.77%) | 91,674 | 67,580 | 24,094 (26.28%) | 6,447 (0.20%) |
| On | 12,638 | 480 (+3.80%) | 90,722 | 66,886 | 23,836 (26.27%) | 8,790 (0.28%) |
| Total | 25,408 | 962 (+3.79%) | 182,396 | 134,466 | 47,930 (26.28%) | 15,237 (0.24%) |

Repeating the indirect-call workload with the production builds gave
a median of 44 ms for both builds across 30 timed samples each.
[Production samples](../local/procedure-info/bench/times.json)

The shared Wasm types changed, so rebuild the runtime and consumers
together. Retained heap and browser dispatch costs on a larger application
remain open measurements.

### 7.8 Specializing calls for common arities

At `bdd408afc`, both modes of closure analysis allocate 75,377 `$Args`
arrays in the six split-runtime chunks of `test-basics`. The counters
record each executed `array.new*` naming `$Args` in the program and core,
including the actual length for dynamic allocations. They exclude other
array types, pairs, and host allocations. Runtime helpers sometimes reuse
one array for many calls. These counts measure allocations.

| Source per mode | Arrays | Share |
|---|---:|---:|
| Empty local initializer in `$values` | 43,053 | 57.12% |
| Generated procedure calls | 19,808 | 26.28% |
| Primitive rest arguments | 7,052 | 9.36% |
| Other runtime allocations | 5,464 | 7.25% |
| Total | 75,377 | 100% |

An array's length is the source arity only when it holds the complete
argument list. For example, `(< x y)` passes `x` separately and packs
only `y`. The procedure-call row includes raw arguments before variadic
repacking. The second array created by `$repack-arguments` counts under
runtime allocations.

| Source arity | Procedure calls per mode | Share | Exact direct calls, off | Exact direct calls, on |
|---|---:|---:|---:|---:|
| 0 | 722 | 3.64% | 212 | 240 |
| 1 | 7,034 | 35.51% | 1 | 1,559 |
| 2 | 11,674 | 58.94% | 0 | 11,013 |
| 3 | 188 | 0.95% | 0 | 176 |
| 4+ | 190 | 0.96% | 0 | 88 |
| Total | 19,808 | 100% | 213 | 13,076 |

#### Implemented optimizations

1. In [`$values`](../pkgs/webracket-lib/compiler/runtime-wasm/core/control-flow.rkt),
   remove the initial empty `$Args`. Every read of `$as` follows a
   successful cast and assignment within the same branch. Retain the
   zero-values result. This alone removes 43,053 allocations per mode.
2. Lower exactly two arguments to `=`, `<`, `>`, `<=` and `>=` to the
   [existing binary helpers](../pkgs/webracket-lib/compiler/runtime-wasm/core/numbers.rkt).
   The variadic path already calls these helpers for its first pair.
   This removes 6,883 rest arrays per mode (9.13%) and skips their
   conversion to lists. Keep the existing checks for other arities.
The [production measurements for stages 1 and 2](../local/args-production/summary.json)
used fresh builds with and without closure analysis. All 12 chunk outputs
matched `bdd408afc` byte-for-byte, both with and without counters. The
counts for every other allocation source and length were unchanged.

| Analysis | Baseline | Remaining | Arrays saved | Element slots saved |
|---|---:|---:|---:|---:|
| Off | 75,377 | 25,441 | 49,936 (66.25%) | 6,883 (15.04%) |
| On | 75,377 | 25,441 | 49,936 (66.25%) | 6,883 (15.04%) |
| Total | 150,754 | 50,882 | 99,872 (66.25%) | 13,766 (15.04%) |

#### Stage 3 direct calls

The [direct argument pass](../pkgs/webracket-lib/compiler/runtime-wasm/direct-arguments.rkt)
specializes fixed-arity lifted labels with exact direct callers at arities
0–4. Ordinary calls retain their environment prefix (a closure,
no environment, or one environment value). Each argument becomes a separate `(ref eq)`
parameter. The numbers in `known0` and `known1` count environment values,
independently of call arity.

The compiler registers eligible functions during code generation and
rewrites direct calls after startup bypasses and outlining. It skips
module initializers, functions replaced during startup optimization and
diagnostic hooks that need the raw array. An exact call keeps its original
`call` or `return_call` instruction and operand order. Removing the array
also removes its allocation probe.

An exact direct call or a surviving unary or binary closure allocation
can require a private scalar entry.
The original checked entry retains its export and function type. It
checks the argument count, unpacks the array and tail-calls the same
scalar body. Successful calls run the procedure probes in that body.
Failed arity checks run them before raising the original error.

The [initial results for arities 0–2](../local/args3/summary.json) match the
[experiment's](../local/args-profile/experiment.py) allocation predictions.
All twelve outputs matched `a56f2db57` byte-for-byte with and without
counters. The table measures stage 3 alone, including one runtime and
six programs per mode. Binary sizes exclude instrumentation.

| Analysis | Baseline | Remaining | Arrays saved | Element slots saved | Wasm bytes added |
|---|---:|---:|---:|---:|---:|
| Off | 25,441 | 25,228 | 213 (0.84%) | 1 (<0.01%) | 7,506 (0.23%) |
| On | 25,441 | 12,629 | 12,812 (50.36%) | 23,585 (60.65%) | 9,943 (0.31%) |
| Total | 50,882 | 37,857 | 13,025 (25.60%) | 23,586 (30.33%) | 17,449 (0.27%) |

With analysis enabled, 240 calls took zero arguments, 1,559 took one
and 11,013 took two. Of these calls, 11,099 (86.63%) were tail calls.
Across all three stages the reduction from the original 75,377 arrays
per mode is 50,149 (66.53%) off and 62,748 (83.25%) on, totaling
112,897 of 150,754 (74.89%).

After retiring the switch, compiling the same six chunks with the new
default reproduced the former opt-in allocation profile. Compared with
the default at `508e5cd26`, this saved 12,599 of 25,228 `$Args` arrays
(49.94%) and 23,584 of 38,884 element slots (60.65%). All six programs
printed the same output in all three runs.

Binary calls deserve priority. One loop in chunk 3 accounts for 6,210
of the 11,018 exact binary calls to generated procedures (56.36%).
Arity 3 adds at most 178 exact generated calls per mode (0.24% of all
arrays). Check other workloads before expanding the set of arities.

#### Non-escaping tail-recursive helpers

A singleton direct `letrec-values` binding may still allocate a closure
solely to transport its captures. The compiler records a candidate when
the only external use is an immediate exact tail call, the helper takes
one or two arguments, and the final payload contains one to three fields
with no recursive links. Assignment conversion and direct classification
exclude mutable bindings and first-class uses. Debug allocation and
procedure modes keep the ordinary calls and probes.

The direct argument pass inspects only the candidate bodies. Each use of
`$clos` must read an inline field or pass the same environment to an
exact self tail call. At least one such call is required. Any additional
use, including a non-tail self call, leaves the closure in place.

For a helper with two captures and two arguments the private entry
`$label.N.env2.scalar` receives `(env0 env1 arg0 arg1)`. The initial
call evaluates the original captures once, in layout order, before its
operands. Recursive calls forward the environment parameters unchanged.
A box therefore remains shared. The exported entry retains its original
arity check and supplies the same fields from the caller's closure.
Both paths use one body. The benchmark profiler excludes the hidden
parameters when counting source arguments.

#### Passing callbacks to non-escaping tail helpers

A literal closure passed to a higher-order function can leave its defining
expression without becoming observable as a procedure. For example, the
two predicates passed to `map-and` in
[lattice2](../benchmarks/closures/kernels/lattice2.sch) capture two values
apiece. The receiver either returns immediately or forwards the predicate
to its private tail helper. That helper only applies the predicate and
forwards it to itself.

[Callback specialization](../pkgs/webracket-lib/compiler/runtime-wasm/callback-arguments.rkt)
uses the surviving scalar call nodes, registered tail workers and pairs of
application temporaries created by the compiler. It checks three bindings.

1. The receiver may use its first formal only to forward it once as the
   first environment operand of a registered worker.
2. The worker may forward that parameter unchanged to itself and invoke
   it at one fixed arity, either one or two. Any other use disqualifies it.
3. The literal must have the matching fixed arity, one to three inline
   captures and a body that uses its closure only for reads of those fields.

The caller evaluates the captures in their original position, even when
the receiver returns without running the callback. The callback body moves
to a private entry taking those references followed by the ordinary
arguments. Its original scalar entry can still unpack a real closure and
tail-call the same body. The caller's value-count checks, short-circuit
branches and the final invocation's tail position are preserved.
Allocation and procedure debugging disable the underlying tail-helper
transformation, leaving no eligible workers.

All sites targeting the same worker with the same capture count share a
loop. One distinct callback label allows a direct call. Two or more
labels cause the loop to take a typed code reference alongside the
captures. For the unary predicates above, the signature is `$Prim3`.
The loop uses `call_ref` on intermediate elements and `return_call_ref`
on the last one. The receiver and recursive steps forward the code and
captures without allocating arrays.

The pass caches both accepted and rejected receivers, workers and callback
layouts. It remembers the first label per group and a bit recording whether
a different label appeared. Each worker accepts one arity and at most
three capture counts, bounding the number of copies even across receivers.
With expected constant-time lookups by binding identity, the additional
analysis, emission and space are linear in the folded Wasm input size.
No call graph iteration or pairwise comparison of sites is needed.

#### Indirect calls and safeguards

The [target profile](../local/args-profile/allocations.json) identifies
another 15,986 calls with analysis off and 3,387 with it on that reached
generated fixed-arity code at arities 0–2 through `$ProcedureInvoker`.
Specializing all of those would leave 9,242 arrays per mode (87.74%
removed overall). This is an upper bound for these paths. The experiment
kept the indirect ABI intact.

#### Indirect call experiment at `d58ae26e3`

Of the 12,629 remaining arrays, the runtime allocated 5,464 (43.27%).
Generated programs allocated 6,631 (52.51%) for indirect calls, 264
(2.09%) for direct calls with three or more arguments and 270 (2.14%)
for repacking and other uses. The [profile](../local/cc-default/allocations.json)
distinguishes code generated for a lambda from runtime code stored in
an ordinary closure.

Of the 6,618 indirect calls at arities 0–2, 3,387 (51.18%) reached
fixed-arity generated closures with exactly matching counts. The rest
were 2,664 runtime closures, 554 primitives, four variadic generated
calls, four case closures and five other procedure values. All 3,387
candidates used ordinary closures. Only one call was in tail position.

| Arguments | Indirect calls | Exact generated calls | Hit rate | Distinct target labels |
|---|---:|---:|---:|---:|
| 0 | 482 | 476 | 98.76% | 476 |
| 1 | 5,475 | 2,906 | 53.08% | 30 |
| 2 | 661 | 5 | 0.76% | 5 |
| Total | 6,618 | 3,387 | 51.18% | 511 |

Two [immutable HAMT stress tests](../test/test-basics.rkt#L7937)
account for 2,848 calls (84.09% of candidates). The larger test called
four key generators 472 times each and `updated-value` 408 times. The
other test called four key generators 138 times each. Among unary
fallbacks, specialized structure field accessors accounted for 1,720
calls and structure predicates for 593. Together they account for
2,313 of 2,569 unary misses (90.04%).

**Where to store the entry.** The 511 labels share just 11
`$ProcedureInfo` cache keys across the six programs. Storing a
label-specific function there would require splitting descriptors by
code identity. Instead the [WAT experiment](../local/cc-default/indirect.py)
preserved that sharing and the number of fields per closure. It widened
the existing `$Closure.$code` field to `(ref func)` in both modules.
Only eligible generated functions received a scalar code reference.
The checked array entry remained available for its existing callers.

Each dispatch helper receives the validated procedure and evaluated
operands. It tests for a closure and the correct scalar function type
before tail-calling the entry. On a miss it packs the operands and
calls the existing invoker. Generic invocation and case dispatch can
also unpack an existing array and call a scalar entry after their
normal checks. This preserves calls from the runtime and via `apply`.

The [measurements](../local/cc-default/indirect.json) count executed
array constructors. Sizes sum six programs and one shared runtime
without counters. All six outputs matched the baseline byte-for-byte
with and without counters for each variant.

| Specialized arities | Arrays left | Arrays saved | Wasm bytes | Bytes added |
|---|---:|---:|---:|---:|
| None | 12,629 | 0 | 3,182,695 | 0 |
| 1 | 9,723 | 2,906 (23.01%) | 3,205,815 | 23,120 (0.73%) |
| 0–1 | 9,247 | 3,382 (26.78%) | 3,234,819 | 52,124 (1.64%) |
| 0–2 | 9,242 | 3,387 (26.82%) | 3,239,868 | 57,173 (1.80%) |

The [dispatch microbenchmark](../local/cc-default/time-four.py) used
two million unary calls per sample in Node 26.3.1. Each variant ran in
six fresh processes, with two warmups and five measured samples per
target per process. [Median times](../local/cc-default/indirect-four.json)
in milliseconds describe these loops only.

| Target | Current | Unary only | Arity 0–2 |
|---|---:|---:|---:|
| Generated identity | 8.69 | 3.17 | 3.54 |
| Structure predicate | 11.38 | 11.26 | 11.58 |
| Structure field accessor | 14.33 | 14.18 | 14.72 |
| Primitive `add1` | 7.39 | 8.11 | 8.14 |

Unary calls deliver 85.80% of the possible savings. Adding zero arguments costs
29,004 bytes for 476 calls, each to a different target. Adding two
arguments costs another 5,049 bytes for five calls.

#### Unary dispatch in the compiler

The [scalar entry pass](../pkgs/webracket-lib/compiler/runtime-wasm/direct-arguments.rkt)
rewrites the code field of a generated unary closure only when its
original lifted function survives startup optimization. Direct calls
and closures share the same body. The exported label still checks an
array and tail-calls that body. The two entries share a debug identity.

The compiler emits one `$dispatch-unary` helper in programs that use it.
An exact code-type match preserves the invocation probe and skips the
array and its allocation probe. All other targets go through the
procedure's invoker. The [runtime](../pkgs/webracket-lib/compiler/runtime-wasm/core/procedures.rkt)
also recognizes unary code after checking the arity of a generic call
or selecting a case arm. This handles `apply` and callbacks with
arguments already in an array.

Across the six chunks, [production measurements](../local/unary/summary.json)
show 188 indirect unary call sites and 492 unary entries. Compared
with `a19999ac6`, arrays fell from 12,629 to 9,723 (23.01%) and element
slots from 15,300 to 12,394 (18.99%). The runtime still allocated 5,464
arrays. Combined Wasm size rose from 3,182,695 to 3,197,444 bytes
(0.46%). Outputs matched with and without counters.

The [same microbenchmark](../local/unary/times.json) measured 8.66 ms
before and 3.24 ms after for the identity closure. The indirect
`add1` fallback increased from 7.48 ms to 8.24 ms. Structure predicates
and accessors changed by less than 2%. Check other workloads before
extending specialization to additional arities.

#### Comparing unary runtime procedures

The [experiment](../local/dispatch-study/experiment.py) used an isolated
compiler copy. The baseline already specialized generated unary closures.
All four variants matched the six baseline outputs with and without
allocation counters. The [mixed workload](../local/dispatch-study/mix-source.rkt)
also checked inheritance, wrong types and arities, `apply` and `map` in
both split and monolithic builds.

**Structure operations** can reuse the existing dispatch test. Give
`$struct-predicate` and `$struct-field-accessor/specialized` the
`$UnaryClosureCode` signature and read the operand from the parameter.
Preserve the type hierarchy check, inherited field offset, error contract
and procedure name. The indexed accessor still takes two arguments.
The prototype widened the code fields of the predicate and accessor
subtypes and kept their payloads and shared metadata intact.

**Exact unary primitives** used a subtype of `$PrimitiveProcedure` with
the same fields and a non-null `$Prim1` code reference. Only built-ins
with the exact unary invoker (shape 1) qualified. One additional test in
`$dispatch-unary` selected that path after the closure check. Of 123
indirect unary primitive calls, [115 qualified](../local/dispatch-study/primitives.json).
`car` and `cdr` accounted for 48 each. Optional, variadic, FFI and
custom invokers kept their array path.

| Variant | Arrays left | Saved | Wasm bytes | WebRacket build | Mixed loop |
|---|---:|---:|---:|---:|---:|
| Current | 9,723 | 0 | 3,197,411 | 5.702 s | 106.04 ms |
| Structures | 7,410 | 2,313 (23.79%) | 3,197,361 | 5.732 s | 91.79 ms |
| Primitives | 9,608 | 115 (1.18%) | 3,197,818 | 5.664 s | 105.60 ms |
| Both | 7,295 | 2,428 (24.97%) | 3,197,768 | 5.645 s | 88.80 ms |

[Sizes](../local/dispatch-study/controlled.json) include one shared
runtime and six programs. Holding unrelated program code and constant
ordering fixed isolates the small changes. Structure operations saved
38 runtime bytes and two bytes per program. Primitive support added
76 runtime bytes, 36 bytes per program and another 23 bytes per program
containing the dispatch helper. None of these changes add object fields.

[Build times](../local/dispatch-study/build.jsonl) are medians of six
rotating rounds compiling all chunks with a warm compiler and separate
runtime caches on Racket 9.3.0.2. The differences were within run-to-run
variation. The [mixed loop](../local/dispatch-study/mixed-loop.json)
ran two million iterations, each calling a predicate, field accessor and
`add1` indirectly. Medians cover 16 fresh Node 26.3.1 processes per variant.

| Target | Current | Structures | Primitives | Both |
|---|---:|---:|---:|---:|
| Generated identity | 3.38 | 3.40 | 3.36 | 3.38 |
| Structure predicate | 12.15 | 6.41 | 13.15 | 6.43 |
| Structure field accessor | 14.91 | 8.96 | 15.85 | 8.87 |
| Primitive `add1` | 8.48 | 8.53 | 4.61 | 4.56 |
| Primitive `cdr` | 2.02 | 2.02 | 0.93 | 0.91 |
| Variadic `list` | 1.96 | 1.97 | 2.17 | 2.18 |
| Optional `hash-keys` | 3.53 | 3.59 | 3.74 | 3.80 |

These are median milliseconds for [two million calls](../local/dispatch-study/micro.json)
in each of the first four rows and [500,000 calls](../local/dispatch-study/fallback.json)
in each of the last three. Each target had 40 measured samples across
eight processes. Compare variants within a row.

For the [full suite](../local/dispatch-study/suite.json), median entry
time rose by 0.84–1.52% across the three variants. A second run
[holding unrelated program code fixed](../local/dispatch-study/fixed.json)
reversed the direction. Each round summed six fresh Node processes.
Across 16 rounds, median entry times were 163.42 ms for the baseline,
161.28 ms for structures, 161.39 ms for primitives and 161.53 ms for
both. Engine compilation took 20.15–20.29 ms per round. Neither run
establishes a reliable improvement in overall suite latency.

The structure prototype removed 2,313 arrays with no new dispatch
test and reduced mixed-loop time by 13.44%. Adding primitive
specialization saves 115 more arrays and another 3.26% of mixed-loop
time, but some fallback calls get slower. Relative to the baseline,
the primitive-only variant slowed indirect `list` by 10.45% and
`hash-keys` by 6.14%. Before adopting it, check application workloads
and preserve invocation probes and generic arity errors. The experiment
measured ordinary builds with debug probes disabled.

#### Unary structure predicates and field accessors

The [runtime](../pkgs/webracket-lib/compiler/runtime-wasm/core/structs.rkt)
now passes the operand directly to both unary entries. The existing
`$dispatch-unary` test selects them. The two-argument indexed accessor
still receives an array. The [regression](../test/debug-allocation-regression.rkt)
checks both paths, including invocation counts, inherited fields,
callbacks and errors, in monolithic and split builds.

Across all six `test-basics` chunks, [allocation counts](../local/struct-unary/summary.json)
matched the prediction for 593 predicates and 1,720 field accesses.
Output matched `d06ee29c6` with and without counters.

| Metric | Before | After | Saved |
|---|---:|---:|---:|
| Program arrays | 4,259 | 1,946 | 2,313 (54.31%) |
| Runtime arrays | 5,464 | 5,464 | 0 (0.00%) |
| Total arrays | 9,723 | 7,410 | 2,313 (23.79%) |
| Element slots | 12,394 | 10,081 | 2,313 (18.66%) |

This brings the cumulative reduction since `bdd408afc` to 67,967 of
75,377 arrays (90.17%). Holding program bodies and constant ordering
fixed, the [size comparison](../local/struct-unary/size-delta.json)
showed a saving of 37 bytes in the runtime and one byte in each of
six programs, 43 bytes in total. The precise predicate code type costs
one extra byte per module compared with the prototype's `(ref func)`.

#### Binary dispatch and wider direct calls

The [closure benchmarks](../benchmarks/closures/README.md) motivated
extending direct calls through arity four and adding indirect binary
dispatch. A binary call evaluates the operator and both operands once.
The compiler emits one `$dispatch-binary` helper when needed. A closure
with a `$BinaryClosureCode` entry receives the two scalar operands via
`return_call_ref`. The generated body records the invocation. Other
targets receive a fresh argument array through their original invoker.

A generic invocation checks arity before reading either operand from
an existing array. Case dispatch selects the matching arm first. Both
paths can tail-call the same binary body. Known helpers keep their
environment conventions and never advertise a binary closure entry.

## 8. Another example

Source:

```racket
(let ([a 10])
  (lambda (x)
    (* x a)))
```

After free-variable analysis:

```text
free-vars = [a]
```

After closure conversion:

```text
(closure label:multiply-by-a [a])
```

and:

```text
label:multiply-by-a(clos, args):
  x = argument 0
  a = free-ref(clos, 0)
  return (* x a)
```

Before the next examples, it helps to separate two ideas.

- `known0` and `known1` describe specialized direct-call entries for a
  helper.
- `known0-only` and `known1-only` describe deletion: the helper can use
  the specialized entry and also drop the ordinary closure-backed path.

So:

- `known0` versus `known1` is about how many env operands the known
  entry takes.
- the `-only` forms are about whether closure allocation and the
  ordinary closure-backed entry can be removed.

The exact labels and local names in generated `.wat` are unstable, so
the snippets below show the shape of the current output rather than a
byte-for-byte dump of a full module.


### 8.1 `known0`

Source:

```racket
(let ([f (lambda (x) (+ x 1))])
  (f 5))
```

`f` has:

- fixed arity
- no extended env needs
- direct-call structure

So it can use the `known0` helper ABI.

Conceptually, the compiler can keep an ordinary closure-backed
representation available if needed, but direct calls may target a known
entry that does not need an environment payload.

This is still not `known0-only`.
The point is:

- the helper can use a specialized direct-call path
- but the ordinary closure-backed path may still exist

Generated WebAssembly shape:

```wat
(func $f.known0 (param $args (ref $List)) (result (ref eq))
  ...)

(func $f (param $clos (ref $Closure)) (param $args (ref $List)) (result (ref eq))
  (return_call $f.known0
    (local.get $args)))

...
(call $f.known0 <args>)
```

The important point is that the direct call can go to `$f.known0`, even
though the ordinary closure entry `$f` may still exist.


### 8.2 `known1`

Source:

```racket
(let ([x 10])
  (let ([f (lambda (y) (+ x y))])
    (f 2)))
```

`f` has:

- fixed arity
- one authoritative env need: `x`
- direct-call structure

So it can use the unary `known1` helper ABI.

Conceptually:

```text
known1 entry receives:
  env0 = x
  args = [y]
```

Again, this does not yet imply deletion of the ordinary closure-backed
path.
It means the helper qualifies for a specialized unary direct-call entry.

Generated WebAssembly shape:

```wat
(func $f.known1 (param $env0 (ref eq)) (param $args (ref $List)) (result (ref eq))
  ...)

(func $f (param $clos (ref $Closure)) (param $args (ref $List)) (result (ref eq))
  ...)

...
(call $f.known1 <env0> <args>)
```

Here the direct call passes the single carried env operand explicitly,
while the ordinary closure entry may still remain for general procedure
use.


### 8.3 `known0-only`

Source:

```racket
(let ([f (lambda (x) x)])
  (let ([g (lambda () (f 1))])
    (g)))
```

Here `g` is a good zero-env known-only helper:

- fixed arity
- no env payload
- no value use
- no closure identity requirement
- non-recursive local binding

So the compiler can delete:

- helper closure allocation
- the ordinary closure-backed entry

and keep only the `known0` path.

This is the first real deletion case.
It is not just “call a nicer label.”

Generated WebAssembly shape:

```wat
(func $g.known0 (param $args (ref $List)) (result (ref eq))
  ...)

...
(call $g.known0 <args>)
```

In this case there is no ordinary `$g` closure entry and no helper
closure allocation for `g`.


### 8.4 `known1-only`

Source:

```racket
(let ([x 1])
  (let ([f (lambda (y) (+ x y))])
    (f 2)))
```

This is the unary known-only analogue.

`f` has:

- one env value
- direct-only use
- no value escape
- no nested lift-sensitive form
- no nested capture of the carried env value
- callers that can already source the env

So the compiler can keep only the unary known-helper entry and delete:

- helper closure allocation
- the ordinary closure-backed entry

This is the most important nontrivial known-only case currently
supported by the implementation.

Generated WebAssembly shape:

```wat
(func $f.known1 (param $env0 (ref eq)) (param $args (ref $List)) (result (ref eq))
  ...)

...
(call $f.known1 <env0> <args>)
```

Unlike plain `known1`, this case has no ordinary `$f` closure entry and
no helper closure allocation.


## 9. What the current implementation does

The current implementation lives in `compiler.rkt`.

The main moving parts are:

- `determine-free-variables`
- `classify-lambdas!`
- `determine-extended-free-variables!`
- `closure-conversion-analysis`
- `closure-conversion`
- `finish-closure-conversion`

And then later code generation support for:

- `closure`
- `case-closure`
- `free-ref`
- `self-ref`
- `closedapp`
- `define-label`
- the current known-helper entry paths


### 9.1 Analysis state before rewriting

After computing free variables, `closure-conversion-analysis` always runs
`classify-lambdas!` and `determine-extended-free-variables!`. The first
identifies direct calls and uses that require a procedure value. The
second determines which variables direct helpers need from their callers.
Escaping procedures retain their closure representation.

The analysis stage records:

- the free variables of each abstraction
- the list of abstractions
- a lambda classification:
  - `closed`
  - `trivial-closed`
  - `direct`
- direct-call information
- value-use disqualification
- local binder/origin information
- extended env needs for direct helpers
- direct-callee relationships

This is all packaged by `closure-conversion-analysis`.

So closure conversion now starts from a richer view than:

```text
lambda -> free vars
```

It starts from:

```text
lambda -> free vars + kind + direct-call structure + extended env needs
```


### 9.2 Current helper categories

The implementation currently distinguishes three important cases:

- ordinary closure-backed lambdas
- trivial closed lambdas
- direct helpers

Ordinary closure-backed lambdas still follow the general closure path.

Direct helpers are the interesting middle case:
- they may use known direct-call lowering
- they may still remain closure-backed
- and only a subset can currently become known-only helpers

So “direct” does not mean “no closure exists.”
It means the compiler has enough structure to consider a more specialized
path.


### 9.3 Current layout concepts

The implementation now treats three env views as separate concepts:

- the ordinary free-variable set
- the extended env needs of a direct helper
- the current closure payload layout

Inside `finish-closure-conversion`, this becomes:

- `extended-layout-of`
- `body-layout-of`
- `closure-env-of`

Their roles are:

- `extended-layout-of`
  - the propagated env needs of a direct helper
- `body-layout-of`
  - the env layout the lifted helper body currently uses
- `closure-env-of`
  - the env layout actually stored in a closure payload

These are intentionally not the same concept.

In many cases today:
- `body-layout-of` and `closure-env-of` are still equal

But the compiler no longer assumes that they must always stay equal.
That split is already part of the implementation.


### 9.4 Current rewrite shape

The core closure-conversion rewrite still has the traditional shape.

For a lambda:

```racket
(lambda (x) body)
```

the compiler:

1. creates a fresh label
2. rewrites the body
3. lifts the rewritten body into `define-label`
4. replaces the original lambda expression with an explicit closure-like
   constructor or a known-helper form

So the baseline result is still conceptually:

```text
(closure inferred-name label arity free-var-exprs ...)
```

plus:

```text
(define-label label converted-body)
```

That part has not changed.
What changed is that some direct helpers can now avoid parts of the full
closure path.


### 9.5 Current free-variable references

Inside closure-backed lifted code, `free-ref` reads a capture. A reference
to the procedure itself can use `self-ref`, which reads the incoming
`$clos` parameter without indexing the environment.

For direct known-helper paths, the implementation may instead source env
values from specialized operands such as unary known-helper env passing.

So today there are two conceptual env access modes:

- closure-backed access:
  - `free-ref`
- specialized direct-helper access:
  - use the selected known-helper env path

The important point is that the compiler no longer assumes every lifted
helper must read its environment through a closure record.


### 9.6 Current known-helper lowering

The current implementation already has a real known-helper layer.

The important current buckets are:

- `known0`
- `known1`
- `known0-only`
- `known1-only`

Meaning:

- `known0`
  - direct helper with no authoritative env needs
- `known1`
  - direct helper with one authoritative env need
- `known0-only`
  - same basic helper family, but with closure allocation and ordinary
    closure entry deleted
- `known1-only`
  - unary-env version where the same deletion is safe

The implementation also includes a narrow body-layout migration for a
zero-env direct-helper subset.

What is not implemented as an active lowering path:

- `known2`
- broader unary carried-layout migration
- recursive known-only lowering for `letrec`


### 9.7 Current direct-helper analysis summaries

The compiler now contains a substantial analysis/reporting layer for
closure-conversion work.

This includes summaries for:

- raw closure-conversion analysis
- extended free-variable analysis
- direct-helper env plans
- direct-edge env availability
- layout concepts
- payoff/frontier analysis
- known-helper deletion opportunities
- binary-env (`known2`) frontier
- direct-letrec dependency/allocation/SCC summaries

These are analysis-only summaries.

They exist so that:

- tests can lock down expected behavior
- measurement scripts can evaluate optimization ideas
- experimental migration work can be checked before touching lowering

The current implementation also factors common summary state through a
shared helper instead of recomputing separate local versions in each
report.


### 9.8 Current `letrec-values` status

The compiler eliminates self-captures in a single-binder recursive
clause whose RHS is a plain lambda classified as `closed`. Assignment
conversion has already boxed mutable bindings. The compiler removes
the binder from both the payload and the lifted body's index map.
Nested closures capture the outer `$clos` while their operands are being
converted. Their own bodies then use their own environment. A direct
entry may receive a dummy closure, and a `case-lambda` arm receives the
arm rather than the dispatcher. These paths keep their existing rules.

The six `test-basics` chunks in each mode produced byte-identical output
to `d1c29fdfa`. The first two rows count emitted inline capture writes,
including accesses through initializer frames. The remaining rows count
runtime executions. Capture counts include array elements.

| Measure | Analysis off | Analysis on | Combined | Reduction |
|---|---:|---:|---:|---:|
| Writes of a closure to itself | 63 → 0 | 2 → 0 | 65 → 0 | 100% |
| Writes of sibling references | 1 → 1 | 1 → 1 | 2 → 2 | 0% |
| Generated closures | 2,761 → 2,761 | 2,629 → 2,629 | 5,390 → 5,390 | 0% |
| Captured values | 2,028 → 1,896 | 1,870 → 1,868 | 3,898 → 3,764 | 3.44% |
| Capture arrays | 20 → 15 | 15 → 15 | 35 → 30 | 14.29% |

Five closures moved from four captures to three, removing their separate
arrays. Identity, tail recursion, nested callbacks, mutation and sibling
links are covered by [allocation regressions](../test/debug-allocation-regression.rkt).
[Before and after counts](../local/closure-self-production/summary.json)

The compiler has improved analysis for direct `letrec` groups, but it
still treats recursive known-only lowering as a separate problem.

So today:

- direct-letrec structure is analyzed in detail
- allocation and patching summaries exist
- SCC structure is summarized
- some direct-letrec allocation simplifications exist

But:

- recursive known-only helpers are still intentionally out of scope
- the current known-helper deletion work is focused on non-`letrec`
  helpers

That boundary is deliberate.


## 10. What the recent experiments changed

The implementation has already explored several optimization directions,
and those experiments changed the design in important ways.


### 10.1 Extended-env analysis is now real

This is no longer just a design idea.

The compiler now computes a Shivers-style extended env view for direct
helpers, and the analysis/reporting layer uses it heavily.

That means the design question is no longer:

```text
Should we add extended env analysis?
```

It is:

```text
How far should lowering follow that analysis, and at what cost?
```


### 10.2 Known2 is currently shelved

The implementation investigated a sibling-only `known2` frontier.

The result was negative:

- the strict safe subset came out empty on the measured workloads
- the blocked cases were dominated by:
  - layout mismatch
  - env-not-in-closure
  - non-direct structure

So `known2` is not currently a practical next optimization.


### 10.3 Broad carried-layout migration did not pay for itself

Unary carried-layout migration was explored and backed out.

It was correct, but it did not improve code size enough to justify the
compile-time cost, especially on `pict`.

That means the compiler has already learned an important lesson:

- a more principled env layout is not enough by itself
- a change must delete something expensive to be worthwhile


### 10.4 Known-helper deletion is now the main remaining frontier

The compiler now has reports that distinguish:

- deletion-producing known-helper cases
- from shape-only or blocked cases

That work showed:

- many easy known0/known1 wins have already landed
- the remaining residue is small
- the remaining residue is not a clean local lowering tweak


### 10.5 Pure unavailable-env residue is payload-cost dominated

The current analysis can isolate the “pure unavailable-env” residue:

- helpers that are otherwise clean
- but still cannot become known-only because callers cannot source the
  needed env

The explanation report shows that these cases are mostly
`closure-payload-cost`, not cheap lexical-only or body-layout-only
fixes.

So the current frontier is not:

- “relax one more predicate”

It is:

- “understand whether env propagation would cost more in closure payload
  than it saves by deleting helper closure baggage”


## 11. Current design invariants

The current implementation relies on a few important invariants.


### 11.1 `body-layout-of` and `closure-env-of` are different concepts

Even when they currently coincide for many helpers, they mean different
things:

- `body-layout-of`
  - the env layout used by the lifted body
- `closure-env-of`
  - the env layout stored in the closure payload

The compiler is no longer written as though those must always be the
same.


### 11.2 Known-only means real deletion

A helper in a known-only class is not just “a nicer ABI label.”

It means:

- no helper closure allocation
- no ordinary closure-backed entry for that helper
- no ordinary closure path is required for procedure identity

That is why the analysis/reporting work tracks deletion explicitly.


### 11.3 Analysis summaries are conservative

The summary layer is intentionally conservative.

It is used for:

- regression tests
- measurement scripts
- design validation

So the summaries are supposed to describe the current compiler state,
not an optimistic future lowering.


### 11.4 `letrec` stays a separate problem

Recursive helper optimization is not being mixed casually into the
non-recursive known-helper work.

That remains an intentional design boundary because `letrec` brings:

- SCC structure
- patching requirements
- closure shell questions
- procedure-identity complications


## 12. What this means for future work

The closure-conversion implementation is no longer at the stage where
the obvious next step is “add another direct-helper ABI.”

The easy known-helper wins are mostly already in.

The hard remaining question is now a cost-model question:

- when should we propagate direct-helper env needs if doing so may grow
  closure payloads elsewhere?

So if this area is extended again, the next useful work is likely to be
payload-aware analysis rather than another immediate lowering tweak.

In particular, future work in this area should probably start with:

- who would need to carry new env values
- whether that would enlarge closure payloads
- whether enlarging those payloads would outweigh the known-helper
  deletion win

That is a different kind of work from the earlier known0/known1/known2
experiments, and the current implementation has reached the point where
that distinction matters.
