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

;; prefixed-symbol : string? any/c -> symbol?
;;   Construct a WAT name in one step, retaining display formatting for non-symbols.
(define (prefixed-symbol prefix x)
  (cond
    [(syntax? x) (prefixed-symbol prefix (syntax-e x))]
    [(symbol? x) (string->symbol (string-append prefix (symbol->string x)))]
    [else        (string->symbol (~a prefix x))]))

;; $ : any/c -> symbol?
;;   Prefix a compiler-generated WebAssembly identifier.
(define ($ x) (prefixed-symbol "$" x))

;; $$ : any/c -> symbol?
;;   Keep user identifiers distinct without interning an intermediate name.
(define ($$ x) (prefixed-symbol "$$" x))

;; prim: : any/c -> symbol?
;;   Name the primitive procedure stored in a $prim: global.
(define (prim: sym) (prefixed-symbol "prim:" sym))

(module+ test
  (require rackunit)
  (for ([x (in-list (list 'fx+ '$x 'λ '|| '|a b| (string->uninterned-symbol "fresh")
                          "quoted" 17 '(a b)))])
    (for ([name (in-list (list $ $$ prim:))]
          [prefix (in-list '("$" "$$" "prim:"))])
      (define expected (string->symbol (~a prefix x)))
      (check-eq? (name x) expected)
      (when (symbol? x)
        (check-eq? (name (datum->syntax #f x)) expected)))))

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
;;   Check the vector, bounds and write permission. Instrumented loops take
;;   a tagged $i. Both runtime and private i32 cores take a decoded $idx.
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

;; vector-index-wrapper : symbol? boolean? -> (listof datum?)
;;   Forward signed fixnums to the core. Leave other indices intact for
;;   the primitive so it can check the original arguments in Racket order.
(define (vector-index-wrapper core write?)
  `((local $idx/tag i32)
    (if (ref.test (ref i31) (local.get $i))
        (then
         (local.set $idx/tag (i31.get_s (ref.cast (ref i31) (local.get $i))))
         (if (i32.eqz (i32.and (local.get $idx/tag) (i32.const ,fixnum-mask)))
             (then
              (return_call ,core (local.get $v)
                           (i32.shr_s (local.get $idx/tag) (i32.const ,fixnum-shift))
                           ,@(if write? '((local.get $val)) '()))))))))

;; vector-index-core : symbol? boolean? symbol? [#:who (or/c #f symbol?)] -> datum?
;;   Restore the signed fixnum only on failure. Runtime entries supply a
;;   procedure name to /who. Loop cores call the public primitive directly.
(define (vector-index-core core write? fallback #:who [who #f])
  `(func ,core (param $v (ref eq)) (param $idx i32)
         ,@(if write? '((param $val (ref eq))) '())
         (result (ref eq))
         ,@(vector-access-fast-path write? #:unboxed? #t)
         (return_call ,fallback
                      ,@(if who `((global.get ,who)) '())
                      (local.get $v)
                      (ref.i31 (i32.shl (local.get $idx) (i32.const ,fixnum-shift)))
                      ,@(if write? '((local.get $val)) '()))))
