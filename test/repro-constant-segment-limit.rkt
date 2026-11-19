#lang racket/base

;; Build the compiler's original per-constant representation without compiling
;; a huge application. The assembler must pack it before emitting the module.

(require racket/list
         "../pkgs/webracket-lib/compiler/runtime-wasm/constants.rkt")

(provide constant-segment-repro)

;; constant-segment-repro : [exact-positive-integer?] -> list?
;;   Construct distinct compiler constants exceeding V8's data-segment limit.
(define (constant-segment-repro [count 100001])
  (define constants
    (for/list ([i (in-range count)])
      (list (string->symbol (format "literal.~a" i)) (format "value-~a" i))))
  (define registry (make-runtime-constant-registry constants '() '()))
  `(module
     (type $I8Array (array (mut i8)))
     ,@(filter (lambda (form) (eq? (car form) 'data))
               (runtime-constant-declaration-forms registry))
     ,@(for/list ([i (in-list (list 0 (quotient count 2) (sub1 count)))]
                  [export-name (in-list '("first" "middle" "last"))])
         (define payload (format "value-~a" i))
         `(func (export ,export-name) (param $index i32) (result i32)
            (array.get_u $I8Array
              (array.new_data $I8Array
                ,(string-data-name (string->symbol (format "literal.~a" i)))
                (i32.const 0) (i32.const ,(string-length payload)))
              (local.get $index))))))
