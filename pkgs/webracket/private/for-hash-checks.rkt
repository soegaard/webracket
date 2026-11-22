#lang racket/base

;; Runtime checks shared by expanded native hash loops and the sequence adapter.
;; Keeping these independent avoids importing the full sequence implementation.

(provide check-in-hash
         check-in-hash-keys
         check-in-hash-values
         check-in-hash-pairs
         check-in-immutable-hash
         check-in-immutable-hash-keys
         check-in-immutable-hash-values
         check-in-immutable-hash-pairs
         check-in-mutable-hash
         check-in-mutable-hash-keys
         check-in-mutable-hash-values
         check-in-mutable-hash-pairs)

;; check-in-hash : any/c -> void?
;;   Validate generic hash sequences imported by installed providers.
(define (check-in-hash v)
  (unless (hash? v)
    (raise-argument-error 'in-hash "hash?" v)))

;; check-in-hash-keys : any/c -> void?
;;   Validate generic hash-key sequences imported by installed providers.
(define (check-in-hash-keys v)
  (unless (hash? v)
    (raise-argument-error 'in-hash-keys "hash?" v)))

;; check-in-hash-values : any/c -> void?
;;   Validate generic hash-value sequences imported by installed providers.
(define (check-in-hash-values v)
  (unless (hash? v)
    (raise-argument-error 'in-hash-values "hash?" v)))

;; check-in-hash-pairs : any/c -> void?
;;   Validate generic hash-pair sequences imported by installed providers.
(define (check-in-hash-pairs v)
  (unless (hash? v)
    (raise-argument-error 'in-hash-pairs "hash?" v)))

;; check-in-immutable-hash : any/c -> void?
;;   Validate immutable hash sequences imported by installed providers.
(define (check-in-immutable-hash v)
  (unless (and (hash? v) (immutable? v))
    (raise-argument-error 'in-immutable-hash "(and/c hash? immutable?)" v)))

;; check-in-immutable-hash-keys : any/c -> void?
;;   Validate immutable hash-key sequences imported by installed providers.
(define (check-in-immutable-hash-keys v)
  (unless (and (hash? v) (immutable? v))
    (raise-argument-error 'in-immutable-hash-keys "(and/c hash? immutable?)" v)))

;; check-in-immutable-hash-values : any/c -> void?
;;   Validate immutable hash-value sequences imported by installed providers.
(define (check-in-immutable-hash-values v)
  (unless (and (hash? v) (immutable? v))
    (raise-argument-error 'in-immutable-hash-values "(and/c hash? immutable?)" v)))

;; check-in-immutable-hash-pairs : any/c -> void?
;;   Validate immutable hash-pair sequences imported by installed providers.
(define (check-in-immutable-hash-pairs v)
  (unless (and (hash? v) (immutable? v))
    (raise-argument-error 'in-immutable-hash-pairs "(and/c hash? immutable?)" v)))

;; check-mutable-hash : symbol? any/c -> void?
;;   Validate mutable hash variants.
(define (check-mutable-hash who ht)
  (unless (and (hash? ht) (not (immutable? ht)))
    (raise-argument-error who "(and/c hash? (not/c immutable?))" ht)))

;; check-in-mutable-hash : any/c -> void?
;;   Validate mutable hash sequences imported by installed providers.
(define (check-in-mutable-hash ht)
  (check-mutable-hash 'in-mutable-hash ht))

;; check-in-mutable-hash-keys : any/c -> void?
;;   Validate mutable hash-key sequences imported by installed providers.
(define (check-in-mutable-hash-keys ht)
  (check-mutable-hash 'in-mutable-hash-keys ht))

;; check-in-mutable-hash-values : any/c -> void?
;;   Validate mutable hash-value sequences imported by installed providers.
(define (check-in-mutable-hash-values ht)
  (check-mutable-hash 'in-mutable-hash-values ht))

;; check-in-mutable-hash-pairs : any/c -> void?
;;   Validate mutable hash-pair sequences imported by installed providers.
(define (check-in-mutable-hash-pairs ht)
  (check-mutable-hash 'in-mutable-hash-pairs ht))
