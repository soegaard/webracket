#lang racket

(require json rackunit racket/runtime-path
         (only-in "../pkgs/webracket-lib/compiler/assembler.rkt" wat->wasm)
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-helper.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-dependencies.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/core-runtime.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/shared-types.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/core/lists.rkt")

(define-runtime-path repo "..")
(define helper-names '($list-length/validate/who $validate-andmap-ormap-lists))
(define core-forms (cdr (generate-core-runtime)))
(define monolithic-list-forms
  (list-post-contract-runtime-helper-forms
   (make-core-runtime-helper-index list-runtime-only-helpers) core-runtime-helper-index))

;; named-functions : (listof any/c) symbol? -> (listof any/c)
;;   Find definitions of a helper in an emitted module or helper section.
(define (named-functions forms name)
  (filter (lambda (form) (match form [`(func ,n . ,_) (eq? n name)] [_ #f])) forms))

(for ([name (in-list helper-names)])
  (test-case (format "standalone core defines and exports ~a exactly once" name)
    (define matching (named-functions core-forms name))
    (check-equal? (length matching) 1)
    (check-equal? (count (lambda (part) (equal? part `(export ,(symbol->string name))))
                         (cddr (first matching)))
                  1))
  (test-case (format "monolithic list section defines ~a exactly once" name)
    (check-equal? (length (named-functions monolithic-list-forms name)) 1)))

(for ([name (in-list (append helper-names '($andmap $ormap)))])
  (test-case (format "all dependencies of ~a are available in the core" name)
    (check-equal?
     (core-runtime-helper-dependency-problems
      (core-runtime-helper-form core-runtime-helper-index name)
      core-runtime-callable-name-set (shared-type-name-set) core-runtime-global-name-set)
     '())))

(test-case "length diagnostic constants are available in the core"
  (for ([name '($string:all-lists-same-size $string:list-first-length
               $string:list-other-length $string:list-length-procedure)])
    (check-true (hash-has-key? core-runtime-global-name-set name))))

;; Build the real length helper with a tagged error stub. This permits testing
;; cycles directly without relying on currently unsupported cyclic reader graphs.
(define work (make-temporary-file "andmap-ormap-helper-~a" 'directory (build-path repo "local")))
(define wat-path (build-path work "length-helper.wat"))
(define wasm-path (build-path work "length-helper.wasm"))
(define runner-path (build-path work "check.mjs"))
(define helper-module
  `(module
     ,@(generate-shared-types)
     (tag $contract (export "contract"))
     (global $null (ref eq) (ref.i31 (i32.const 1)))
     (global $string:list? (ref eq) (global.get $null))
     (func $raise-argument-error1 (param (ref eq) (ref eq) (ref eq))
           (throw $contract))
     ,(core-runtime-helper-form core-runtime-helper-index '$list-length/validate/who)
     (func $chain (param $n i32) (param $tail (ref eq)) (result (ref eq))
           (local $i i32)
           (local $cur (ref eq))
           (local.set $cur (local.get $tail))
           (loop $build
                 (if (i32.eq (local.get $i) (local.get $n))
                     (then (return (local.get $cur))))
                 (local.set $cur (struct.new $Pair (i32.const 0) (global.get $null) (local.get $cur)))
                 (local.set $i (i32.add (local.get $i) (i32.const 1)))
                 (br $build))
           (unreachable))
     (func (export "proper") (param $n i32) (result i32)
           (call $list-length/validate/who (global.get $null)
                 (call $chain (local.get $n) (global.get $null))))
     (func (export "improper") (param $n i32) (result i32)
           (call $list-length/validate/who (global.get $null)
                 (call $chain (local.get $n) (ref.i31 (i32.const 17)))))
     (func (export "cycle") (param $stem i32) (param $size i32) (result i32)
           (local $head (ref eq))
           (local $cur (ref eq))
           (local $left i32)
           (local.set $head (call $chain (local.get $size) (global.get $null)))
           (local.set $cur (local.get $head))
           (local.set $left (i32.sub (local.get $size) (i32.const 1)))
           (block $done
                  (loop $walk
                        (br_if $done (i32.eqz (local.get $left)))
                        (local.set $cur (struct.get $Pair $d (ref.cast (ref $Pair) (local.get $cur))))
                        (local.set $left (i32.sub (local.get $left) (i32.const 1)))
                        (br $walk)))
           (struct.set $Pair $d (ref.cast (ref $Pair) (local.get $cur)) (local.get $head))
           (call $list-length/validate/who (global.get $null)
                 (call $chain (local.get $stem) (local.get $head))))))

(test-case "length helper counts proper lists and rejects improper or cyclic lists"
  (check-true (wat->wasm helper-module #:wat wat-path #:wasm wasm-path))
  (display-to-file
   #<<JS
import assert from 'node:assert/strict';
import {readFileSync} from 'node:fs';
const {instance} = await WebAssembly.instantiate(readFileSync(new URL('./length-helper.wasm', import.meta.url)));
const {proper, improper, cycle, contract} = instance.exports;
const lengths = [0, 1, 2, 3, 4, 5, 128];
const tails = [0, 1, 2, 3, 128];
const cycles = [[0, 1], [0, 2], [0, 3], [1, 1], [1, 2], [3, 2], [5, 4]];
function rejects(thunk) {
  assert.throws(thunk, error => error instanceof WebAssembly.Exception && error.is(contract));
}
for (const n of lengths) assert.equal(proper(n), n);
for (const n of tails) rejects(() => improper(n));
for (const [stem, size] of cycles) rejects(() => cycle(stem, size));
console.log(JSON.stringify({proper: lengths.length, improper: tails.length, cycles: cycles.length}));
JS
   runner-path)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-output-port out] [current-error-port err])
      (system*/exit-code (find-executable-path "node") runner-path)))
  (define actual (get-output-string out))
  (display-to-file actual (build-path work "node.stdout.log"))
  (display-to-file (get-output-string err) (build-path work "node.stderr.log"))
  (printf "Length helper actual output: ~a" actual)
  (check-equal? status 0 (get-output-string err))
  (check-equal? (get-output-string err) "")
  (check-equal? (string->jsexpr actual) (hasheq 'proper 7 'improper 5 'cycles 7)))

(printf "Helper artifacts: ~a\n" work)
