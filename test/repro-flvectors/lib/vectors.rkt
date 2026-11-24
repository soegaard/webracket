#lang racket/base

(require racket/flonum (for-syntax racket/base racket/flonum))
(provide make-samples change-first! samples-copy samples-sum literal-sample)

;; make-samples : -> flvector?
;;   Exercise the native macro's growth path and export an unboxed vector.
(define (make-samples)
  (for/flvector ([i (in-range 40)]) (exact->inexact i)))

;; change-first! : flvector? -> void?
;;   Mutate an array allocated in a different Wasm module.
(define (change-first! v) (flvector-set! v 0 10.0))

;; samples-copy : flvector? -> flvector?
;;   Use the native library's checked copy implementation.
(define (samples-copy v) (flvector-copy v 0 3))

;; samples-sum : flvector? -> flonum?
;;   Consume the native flvector sequence protocol.
(define (samples-sum v)
  (for/fold ([sum 0.0]) ([x (in-flvector v)]) (fl+ sum x)))

;; Racket permits flvector datums in compiled code, but not read-syntax literals.
(define-syntax (sample-literal stx)
  (datum->syntax stx (list 'quote (flvector 1.0 -0.0))))
(define literal-sample (sample-literal))
