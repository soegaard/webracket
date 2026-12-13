#lang racket/base

(require racket/list racket/match (only-in "immediates.rkt" fixnum-shift))
(provide group-vector-reads)

;; captured-read : datum? -> (or/c #f list?)
;;   Recognize a single already-checked helper call on a closure slot.
(define (captured-read stmt)
  (match stmt
    [`(block (local.set ,dst (call $loop-vector-ref
                                   (array.get $Free (local.get $free) (i32.const ,slot))
                                   (local.get ,index))))
     #:when (and (symbol? dst) (symbol? index) (exact-nonnegative-integer? slot))
     (list dst slot index)]
    [_ #f]))

;; group-vector-reads : list? -> list?
;;   Share index decoding for at most one triple at worker entry. Leave
;;   short-circuit reads and all writes at their original evaluation points.
(define (group-vector-reads f)
  (match (last f)
    [`(block (result (ref eq)) ,x ,y ,z ,rest ...)
     (define original (list x y z))
     (define reads (map captured-read original))
     (cond
       [(and (andmap values reads)
             (andmap (lambda (r) (eq? (caddr r) (caddar reads))) (cdr reads))
             (not (check-duplicates (list* '$free (caddar reads) (map car reads)))))
        (emit-group f (caddar reads) (map car reads) (map cadr reads) original rest)]
       [else f])]
    [_ f]))

;; emit-group : list? symbol? list? list? list? list? -> list?
;;   Guard every speculative slot and vector access before committing the
;;   results. The fallback retains the call that reports the first error.
(define (emit-group f index targets slots original rest)
  (define taken (make-hasheq))
  (let collect ([x f])
    (cond
      [(pair? x) (for-each collect x)]
      [(symbol? x) (hash-set! taken x #t)]))
  ;; fresh : symbol? -> symbol?
  ;;   Use deterministic Wasm names even if a previous pass used this stem.
  (define (fresh stem)
    (for/first ([i (in-naturals)]
                #:do [(define name (string->symbol (format "$group-~a.~a" stem i)))]
                #:unless (hash-has-key? taken name))
      (hash-set! taken name #t)
      name))
  (define idx (fresh 'index))
  (define arrays (for/list ([_ (in-list slots)]) (fresh 'array)))
  (define slow (fresh 'slow))
  (define done (fresh 'done))
  (define group
    `(block ,done
       (block ,slow
         (br_if ,slow (i32.eqz (ref.test (ref i31) (local.get ,index))))
         (local.set ,idx (i31.get_s (ref.cast (ref i31) (local.get ,index))))
         (br_if ,slow (i32.and (local.get ,idx) (i32.const 1)))
         (local.set ,idx (i32.shr_s (local.get ,idx) (i32.const ,fixnum-shift)))
         (br_if ,slow (i32.le_u (array.len (local.get $free)) (i32.const ,(apply max slots))))
         ,@(append*
            (for/list ([a (in-list arrays)] [slot (in-list slots)])
              (define v `(array.get $Free (local.get $free) (i32.const ,slot)))
              `((br_if ,slow (i32.eqz (ref.test (ref $Vector) ,v)))
                (local.set ,a (struct.get $Vector $arr (ref.cast (ref $Vector) ,v)))
                (br_if ,slow (i32.ge_u (local.get ,idx) (array.len (local.get ,a)))))))
         ,@(for/list ([a (in-list arrays)] [target (in-list targets)])
             `(local.set ,target (array.get $Array (local.get ,a) (local.get ,idx))))
         (br ,done))
       ,@original))
  (define-values (header body)
    (splitf-at (cddr f) (lambda (x) (memq (car x) '(param type local result export)))))
  `(func ,(cadr f) ,@header
     (local ,idx i32) ,@(for/list ([a (in-list arrays)]) `(local ,a (ref $Array)))
     ,@(drop-right body 1)
     (block (result (ref eq)) ,group ,@rest)))
