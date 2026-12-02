#lang racket

;; Exercise outlined functions in a real Wasm engine, including a callback that
;; reenters the same initializer before its earlier invocation has completed.
(require rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/runtime-wasm/initializer-splitting.rkt"
         (only-in "../pkgs/webracket-lib/compiler/assembler.rkt" wat->wasm node-executable)
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" comp)
         "../pkgs/webracket-lib/compiler/private/parameters.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-composer.rkt")
(define-runtime-path repo "..")

(define functions
  '((func $initialize (export "init") (param $n i32) (result i32)
      (local $saved (ref eq))
      (block (result i32)
        (local.set $saved (ref.i31 (local.get $n)))
        (call $callback (local.get $n))
        (global.set $completed (i32.add (global.get $completed) (i32.const 1)))
        (return (i31.get_u (ref.cast (ref i31) (local.get $saved))))))
    (func $nested (export "nested") (result i32)
      (local $a (ref eq)) (local $b (ref eq))
      (local.set $a
        (block (result (ref eq))
          (local.set $b (ref.i31 (i32.const 71)))
          (call $callback (i32.const 0))
          (local.get $b)))
      (local.set $b (ref.i31 (i32.const 88)))
      (return (i31.get_u (ref.cast (ref i31) (local.get $a)))))
    (func $conditional (export "conditional") (param $condition i32) (result i32)
      (local $saved (ref eq))
      (local.set $saved (ref.i31 (i32.const 3)))
      (if (local.get $condition) (then (local.set $saved (ref.i31 (i32.const 7)))))
      (call $callback (i32.const 0))
      (return (i31.get_u (ref.cast (ref i31) (local.get $saved)))))
    (func $typed (export "typed") (result i32)
      (local $arr (ref $Array)) (local $saved (ref eq))
      (local.set $arr (array.new $Array (ref.i31 (i32.const 9)) (i32.const 1)))
      (call $callback (i32.const 0))
      (drop (local.tee $saved (array.get $Array (local.get $arr) (i32.const 0))))
      (array.set $Array (local.get $arr) (i32.const 0) (ref.i31 (i32.const 10)))
      (return (i31.get_u (ref.cast (ref i31) (local.get $saved)))))
    (func $arity-table (export "arity-table") (result i32)
      (local $arities (ref $I32Array))
      (local.set $arities (array.new_fixed $I32Array 3 (i32.const 0) (i32.const 1) (i32.const -1)))
      (call $callback (i32.const 0))
      (array.set $I32Array (local.get $arities) (i32.const 1) (i32.const 7))
      (return (i32.add (array.get $I32Array (local.get $arities) (i32.const 1))
                       (array.len (local.get $arities)))))
    (func $callback (param $n i32) (call $notify (local.get $n)))))

(test-case "real Wasm preserves nested operands, conditional state, reentry and exception order"
  (define work (make-temporary-file "initializer-engine-~a" 'directory (build-path repo "local")))
  (dynamic-wind
    void
    (lambda ()
      (define outlined (split-startup-initializers functions (list->seteq (map cadr functions))
                                                  #:max-expressions 5))
      (check-true (> (length outlined) (length functions)))
      (check-true
       (for/or ([f outlined]) (string-prefix? (symbol->string (cadr f)) "$startup-stage:$arity-table:"))
       "integer arity arrays cross private stage boundaries")
      (for ([forms (list functions outlined)] [label '("original" "split")])
        (check-true
         (wat->wasm
          `(module (type $Array (array (mut (ref eq))))
             (type $I32Array (array (mut i32)))
             (import "test" "notify" (func $notify (param i32)))
             (global $completed (export "completed") (mut i32) (i32.const 0))
             ,@forms)
          #:wat (build-path work (string-append label ".wat"))
          #:wasm (build-path work (string-append label ".wasm")))))
      (define script (build-path work "check.mjs"))
      (display-to-file
       #<<JS
import assert from 'node:assert/strict';
import fs from 'node:fs';
for (const name of ['original', 'split']) {
  let instance, fail = false, calls = [];
  const notify = n => {
    calls.push(n);
    if (fail && n === 1) throw Error('stop');
    if (n > 0) assert.equal(instance.exports.init(n - 1), n - 1);
  };
  ({ instance } = await WebAssembly.instantiate(
    fs.readFileSync(new URL(name + '.wasm', import.meta.url)), { test: { notify } }));
  assert.equal(instance.exports.init(3), 3);
  assert.deepEqual(calls, [3, 2, 1, 0]);
  assert.equal(instance.exports.completed.value, 4);
  instance.exports.completed.value = 0;
  fail = true;
  assert.throws(() => instance.exports.init(3), /stop/);
  assert.equal(instance.exports.completed.value, 0);
  fail = false;
  assert.equal(instance.exports.init(4), 4);
  assert.equal(instance.exports.completed.value, 5);
  assert.equal(instance.exports.nested(), 71);
  assert.equal(instance.exports.conditional(0), 3);
  assert.equal(instance.exports.conditional(1), 7);
  assert.equal(instance.exports.typed(), 9);
  assert.equal(instance.exports['arity-table'](), 10);
}
console.log('initializer-engine-ok');
JS
       script)
      (define output (open-output-string))
      (define errors (open-output-string))
      (define status
        (parameterize ([current-output-port output] [current-error-port errors])
          (system*/exit-code (node-executable) script)))
      (check-equal? status 0 (get-output-string errors))
      (check-equal? (get-output-string errors) "")
      (check-equal? (get-output-string output) "initializer-engine-ok\n"))
    (lambda () (delete-directory/files work))))

(for* ([allocations? '(#f #t)] [procedures? '(#f #t)])
  (test-case (format "large independent initializer: allocations ~a; procedures ~a" allocations? procedures?)
    (define roles (make-hasheq))
    (define names (for/list ([i (in-range 192)]) (string->symbol (format "binding~a" i))))
    (define forms
      (webify-lower-independent-linklet
       (webify-linklet-slice-spec
        'probe `(linklet () ,names
                  ,@(for/list ([name names]) `(define-values (,name) (cons ',name '())))) '())
       #:binding-roles roles))
    (define module
      (parameterize ([current-enable-simplify? #f] [current-frontend-cache-enabled? #f]
                     [current-debug-allocations? allocations?] [current-debug-procedures? procedures?]
                     [current-module-unit-interface (hasheq 'binding-roles roles)])
        (comp (datum->syntax #f forms))))
    (define stages
      (filter (lambda (x)
                (match x [`(func ,name ,_ ...) (string-prefix? (symbol->string name) "$startup-stage:")]
                  [_ #f])) (cdr module)))
    (check-true (>= (length stages) 4) "large initializer and argument setup are split")
    (for ([stage stages])
      (check-true (<= (count (lambda (x) (and (pair? x) (eq? (car x) 'local))) (cddr stage)) 128))
      (check-false (ormap (lambda (x) (and (pair? x) (eq? (car x) 'export))) (cddr stage))))))

;; constructor-body : symbol? -> datum?
;;   Reproduce a large factory whose case-lambda arity arrays survive stage boundaries.
(define (constructor-body seed)
  (define names (for/list ([i (in-range 192)]) (string->symbol (format "constructor~a" i))))
  `(let-values ,(for/list ([name names])
                  `[(,name) (case-lambda [() ,seed] [(value) (cons value ,seed)])])
     (vector ,@names)))

;; generated-functions : datum? -> (listof datum?)
;;   Select lifted source functions without fixing any generated label number.
(define (generated-functions program)
  (filter (lambda (f) (match f [`(func ,name ,_ ...)
                               (string-prefix? (symbol->string name) "$label.")] [_ #f]))
          (cdr program)))

;; local-count : datum? -> natural?
;;   Count locals in one generated function.
(define (local-count function)
  (count (lambda (x) (and (pair? x) (eq? (car x) 'local))) (cddr function)))

;; compile-factory : datum? -> datum?
;;   Preserve real initializer metadata through independent linklet lowering.
(define (compile-factory rhs)
  (define roles (make-hasheq))
  (define forms
    (webify-lower-independent-linklet
     (webify-linklet-slice-spec 'factory `(linklet () (constructors) (define-values (constructors) ,rhs)) '())
     #:binding-roles roles))
  (parameterize ([current-enable-simplify? #f] [current-frontend-cache-enabled? #f]
                 [current-module-unit-interface (hasheq 'binding-roles roles)])
    (comp (datum->syntax #f forms))))

(test-case "immediate multiple-value factory continuations are split"
  (define program
    (compile-factory
     `((lambda ()
         (call-with-values (lambda () (values (box 7)))
           (case-lambda [(seed) ,(constructor-body 'seed)]
                        [args (error 'factory "wrong values")]))))))
  (check-true (<= (apply max (map local-count (generated-functions program))) 128)
              "the nested consumer and its arity arrays must be outlined"))

(test-case "returned closures and user-defined call-with-values are not initializers"
  (for ([rhs (list `(lambda (seed) ,(constructor-body 'seed))
                   `(let-values ([(call-with-values) (lambda (producer consumer) (vector producer consumer))])
                      (call-with-values (lambda () (box 7))
                                        (lambda (seed) ,(constructor-body 'seed)))))])
    (define program (compile-factory rhs))
    (check-true (> (apply max (map local-count (generated-functions program))) 128)
                "an escaping constructor factory retains its ordinary function body")))
