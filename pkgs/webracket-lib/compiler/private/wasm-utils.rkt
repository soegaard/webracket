#lang racket/base
;;;
;;; WebAssembly Utilities
;;;

; This module contains small helper function for generating WebAssembly.
; We are generating WebAssembly in the folded, textual format.

;;; Exports
(provide (all-defined-out))

;;; Imports
(require racket/format
         "immediates.rkt"
         "structs.rkt")


;;; Utilities

; 1. WebAssembly requires all identifiers to begin with $.

(define ($ x)
  (if (syntax? x)
      ($ (syntax-e x))
      (string->symbol (~a "$" x))))

; 2. Identifiers from the user program are prefixed with $$.
;    This way the compiler can use all other identifiers freely.

(define ($$ x) ($ ($ x)))

; 3. The runtime representation of a primitive, say, fx+ is stored
;    in a global variable $prim:fx+ that holds an $PrimitiveProcedure.

(define (prim: sym)
  (if (syntax? sym)
      (prim: (syntax-e sym))
      (string->symbol (~a "prim:" sym))))

; 4. All immediates are stored in an `ref.i31.

(define (I31 n)
  `(ref.i31 (i32.const ,n)))

; 5. Imm will given a immediate (Racket value) return a wasm expression,
;    that computes the wasm representation of the immediate.
(define (Imm x)
  (I31 (immediate-rep x)))

; 6. imm returns an i32
(define (imm x)
  (immediate-rep x))

(define (Undefined [_ #f])
  (I31 undefined-value)) ; it is mapable


; 7. Names of labels and primitives
(define (Label v)                ($  (variable-id v)))
(define (Prim pr)                ($  (variable-id pr)))

; 8. Variable names from the user program.
(define (Var v)                  ($$ (variable-id v)))
(define (TopVar v)               ($$ (variable-id v)))
(define (ModuleVar v)            ($$ (variable-id v)))
(define (LocalVar v)             ($$ (variable-id v)))

; 9. Reference to a variable
(define (Ref v)                  ($$ (variable-id v)))

; 10. Reference to a primitive
(define (PrimRef pr)             `(global.get ,($ (prim: (variable-id pr)))))

;; flonum-pair-test : datum? datum? -> datum?
;;   Check two already evaluated operands before extracting either payload.
(define (flonum-pair-test x y)
  `(i32.and (ref.test (ref $Flonum) ,x)
            (ref.test (ref $Flonum) ,y)))

;; flonum-payload : datum? -> datum?
;;   Read a previously checked flonum as an f64.
(define (flonum-payload x)
  `(struct.get $Flonum $v (ref.cast (ref $Flonum) ,x)))

;; flonum-binary-fast-path : symbol? [procedure?] -> datum?
;;   Return early for two flonums and leave all other pairs to generic arithmetic.
;;   The optional payload reader defaults to a direct field access.
(define (flonum-binary-fast-path op [payload flonum-payload])
  (define x '(local.get $x))
  (define y '(local.get $y))
  `(if ,(flonum-pair-test x y)
       (then (return (struct.new $Flonum (i32.const 0)
                                 (,op ,(payload x) ,(payload y)))))))

;; vector-access-fast-path : boolean? [#:unboxed? boolean?] -> (listof datum?)
;;   Check the vector, bounds and write permission. Runtime primitives take
;;   a tagged $i by default. Private cores take an already decoded $idx.
(define (vector-access-fast-path write? #:unboxed? [unboxed? #f])
  (define vec '(ref.cast (ref $Vector) (local.get $v)))
  (define vector? '(ref.test (ref $Vector) (local.get $v)))
  ;; Unsigned comparison also excludes negative indices.
  (define bounds '(i32.lt_u (local.get $idx) (array.len (local.get $arr))))
  (define allowed
    (if write?
        `(i32.and (i32.eqz (struct.get $Vector $immutable ,vec)) ,bounds)
        bounds))
  `(,@(if unboxed? '() '((local $idx/tag i32) (local $idx i32)))
    (local $arr (ref $Array))
    (if ,(if unboxed? vector? `(i32.and ,vector? (ref.test (ref i31) (local.get $i))))
        (then
         ,@(if unboxed?
               '()
               `((local.set $idx/tag (i31.get_s (ref.cast (ref i31) (local.get $i))))
                 (local.set $idx (i32.shr_s (local.get $idx/tag) (i32.const ,fixnum-shift)))))
         (local.set $arr (struct.get $Vector $arr ,vec))
         (if ,(if unboxed?
                  allowed
                  `(i32.and (i32.eqz (i32.and (local.get $idx/tag) (i32.const ,fixnum-mask)))
                            ,allowed))
             ,(if write?
                  '(then (array.set $Array (local.get $arr) (local.get $idx) (local.get $val))
                         (return (global.get $void)))
                  '(then (return (array.get $Array (local.get $arr) (local.get $idx))))))))))
