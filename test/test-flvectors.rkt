;; Bootstrap coverage: no modules, regexp, or provider formatting.

;; flvector-contract? : (-> any/c) string? ... -> boolean?
;;   Check the exception class and each diagnostic fragment using bootstrap strings.
(define (flvector-contract? thunk . fragments)
  (with-handlers ([exn:fail:contract?
                   (lambda (e)
                     (andmap (lambda (s) (string-contains? (exn-message e) s)) fragments))])
    (thunk)
    #f))

;; flvector-snapshot : flvector? -> (-> flonum?)
;;   Check that a load occurs before a mutation, even when the value escapes.
(define (flvector-snapshot v)
  (define old (unsafe-flvector-ref v 0))
  (define x (unsafe-flvector-ref v 1))
  (unsafe-flvector-set! v 0 17.0)
  (unsafe-flvector-set! v 1 (fl+ old (flsqrt (fl* x x))))
  (lambda () old))

;; flvector-swap-loop! : flvector? exact-nonnegative-integer? -> void?
;;   Exercise simultaneous loop transfers and the zero-iteration exit.
(define (flvector-swap-loop! v n)
  (let loop ([i n] [x (unsafe-flvector-ref v 0)] [y (unsafe-flvector-ref v 1)])
    (if (zero? i)
        (begin (unsafe-flvector-set! v 0 x) (unsafe-flvector-set! v 1 y))
        (loop (sub1 i) y x))))

;; flvector-scale! : flvector? any/c -> void?
;;   Exercise both argument positions and a failing captured operand.
(define (flvector-scale! v k)
  (define (work)
    (define x (unsafe-flvector-ref v 0))
    (define ratio (fl/ k x))
    (define diff (fl- ratio k))
    (unsafe-flvector-set! v 0 diff))
  (work))

;; flvector-subtract! : flvector? any/c -> void?
;;   Check the right operand before storing a new value.
(define (flvector-subtract! v k)
  (define x (unsafe-flvector-ref v 0))
  (define diff (fl- x k))
  (unsafe-flvector-set! v 0 diff))

;; flvector-root : flonum? -> flonum?
;;   Pass the square root through a private numeric local and a vector store.
(define (flvector-root x)
  (define v (flvector x))
  (define y (flsqrt (unsafe-flvector-ref v 0)))
  (unsafe-flvector-set! v 0 y)
  (flvector-ref v 0))

(list
 (list "failed right operand leaves the destination intact"
       (let ([v (flvector 3.0)])
         (and (flvector-contract? (lambda () (flvector-subtract! v 1)) "fl-" "flonum?")
              (eqv? (flvector-ref v 0) 3.0)
              (void? (flvector-subtract! v 5.0))
              (eqv? (flvector-ref v 0) -2.0))))
 (list "unboxed flsqrt"
       (eqv? (flvector-root -0.0) -0.0)
       (eqv? (flvector-root 0.0) 0.0)
       (eqv? (flvector-root +nan.0) +nan.0)
       (eqv? (flvector-root -1.0) +nan.0)
       (eqv? (flvector-root +inf.0) +inf.0)
       (eqv? (flvector-root 2.25) 1.5))
 (list "checked arithmetic with a boxed input"
       (let ([v (flvector 2.0)])
         (and (flvector-contract? (lambda () (flvector-scale! v 'bad)) "fl/" "flonum?")
              (eqv? (flvector-ref v 0) 2.0)
              (void? (flvector-scale! v 8.0))
              (eqv? (flvector-ref v 0) -4.0))))
 (list "parallel flonum loop updates"
       (let ([v (flvector -0.0 2.5)])
         (flvector-swap-loop! v 0)
         (and (eqv? (flvector-ref v 0) -0.0)
              (begin (flvector-swap-loop! v 3)
                     (and (eqv? (flvector-ref v 0) 2.5)
                          (eqv? (flvector-ref v 1) -0.0))))))
 (list "private arithmetic and escaping snapshot"
       (let* ([v (flvector -0.0 -3.0)] [saved (flvector-snapshot v)])
         (and (eqv? (saved) -0.0)
              (= (flvector-ref v 0) 17.0)
              (= (flvector-ref v 1) 3.0))))
 (list "unsafe scalar comparison repro"
       (unsafe-fl< -1.0 0.0) (unsafe-fl> 1.0 0.0)
       (not (unsafe-fl< -0.0 0.0)) (not (unsafe-fl> -0.0 0.0))
       (not (unsafe-fl< +nan.0 1.0)) (not (unsafe-fl> 1.0 +nan.0))
       (apply unsafe-fl< (list -inf.0 +inf.0))
       (apply unsafe-fl> (list +inf.0 -inf.0))
       (unsafe-fl< 1.0) (unsafe-fl> 1.0)
       (unsafe-fl< 1.0 2.0 3.0) (unsafe-fl> 3.0 2.0 1.0)
       (not (apply unsafe-fl< (list 1.0 3.0 2.0)))
       (equal? (procedure-arity unsafe-fl<) (arity-at-least 1))
       (equal? (procedure-arity unsafe-fl>) (arity-at-least 1)))
 (list "distinct mutable type"
       (flvector? (flvector))
       (not (flvector? '#()))
       (not (vector? (flvector 1.0)))
       (not (immutable? (flvector 1.0))))
 (list "constructors, defaults, first-class calls"
       (= (flvector-length (flvector)) 0)
       (equal? (make-flvector 3) (flvector 0.0 0.0 0.0))
       (equal? (make-flvector 2 -0.0) (flvector -0.0 -0.0))
       (equal? (apply flvector '(1.0 2.0)) (flvector 1.0 2.0))
       (equal? (apply make-flvector '(2 3.0)) (flvector 3.0 3.0))
       (equal? (apply make-flvector '(1)) (flvector 0.0))
       (= (apply flvector-length (list (flvector 1.0))) 1)
       (eqv? (apply flvector-ref (list (flvector 1.0 -0.0) 1)) -0.0))
 (list "mutation and unsafe access"
       (let ([v (flvector 1.0 2.0)])
         (and (void? (flvector-set! v 0 4.0))
              (eqv? (flvector-ref v 0) 4.0)
              (void? (apply flvector-set! (list v 0 5.0)))
              (eqv? (flvector-ref v 0) 5.0)
              (= (unsafe-flvector-length v) 2)
              (void? (unsafe-flvector-set! v 1 -0.0))
              (eqv? (unsafe-flvector-ref v 1) -0.0)
              (= (apply unsafe-flvector-length (list v)) 2)
              (void? (apply unsafe-flvector-set! (list v 0 9.0)))
              (eqv? (apply unsafe-flvector-ref (list v 0)) 9.0)))
       (let ([v (flvector 1.0)]) (flvector-set! v 0 8.0) (eqv? (flvector-ref v 0) 8.0)))
 (list "equality, NaNs, signed zero, and identity"
       (equal? (flvector ) (flvector))
       (equal? (flvector 1.0 +nan.0) (flvector 1.0 -nan.0))
       (not (equal? (flvector 0.0) (flvector -0.0)))
       (not (equal? (flvector 1.0) (flvector 2.0)))
       (not (equal? (flvector 1.0) (flvector 1.0 2.0)))
       (not (equal? (flvector 1.0) '#(1.0)))
       (not (equal-always? (flvector 1.0) (flvector 1.0)))
       (let ([v (flvector 1.0)]) (and (eq? v v) (eqv? v v) (equal-always? v v)))
       (= (equal-hash-code (flvector +nan.0)) (equal-hash-code (flvector -nan.0)))
       (= (equal-hash-code (flvector 1.0 -0.0)) (equal-hash-code (flvector 1.0 -0.0)))
       (let* ([v (flvector 1.0)] [identity (eq-hash-code v)])
         (equal-hash-code v)
         (flvector-set! v 0 3.0)
         (and (= identity (eq-hash-code v))
              (= (equal-hash-code v) (equal-hash-code (flvector 3.0)))
              (eq? (hash-ref (hash v 'found) (flvector 3.0)) 'found))))
 (list "bootstrap printer notation"
       (equal? (format "~s" (flvector 1.0 -0.0)) "#fl(1.0 -0.0)")
       (equal? (format "~a" (flvector)) "#fl()")
       (equal? (format "~v" (flvector 1.0 -0.0)) "(flvector 1.0 -0.0)")
       (parameterize ([print-as-expression #f])
         (equal? (format "~v" (flvector 1.0)) "#fl(1.0)")))
 (list "arity metadata"
       (equal? (procedure-arity flvector) (arity-at-least 0))
       (equal? (procedure-arity make-flvector) '(1 2))
       (= (procedure-arity flvector-length) 1)
       (= (procedure-arity flvector-ref) 2)
       (= (procedure-arity flvector-set!) 3)
       (= (procedure-arity unsafe-flvector-length) 1)
       (= (procedure-arity unsafe-flvector-ref) 2)
       (= (procedure-arity unsafe-flvector-set!) 3))
 (list "contracts and ranges"
       (flvector-contract? (lambda () (flvector 1)) "flvector:" "flonum?" "given: 1")
       (flvector-contract? (lambda () (make-flvector -1)) "make-flvector:" "exact-nonnegative-integer?")
       (flvector-contract? (lambda () (make-flvector 1.0)) "make-flvector:" "exact-nonnegative-integer?")
       (flvector-contract? (lambda () (make-flvector 0 1)) "make-flvector:" "flonum?")
       (flvector-contract? (lambda () (flvector-length '#())) "flvector-length:" "flvector?")
       (flvector-contract? (lambda () (flvector-ref #f 0)) "flvector-ref:" "flvector?")
       (flvector-contract? (lambda () (flvector-ref (flvector 1.0) -1)) "flvector-ref:" "exact-nonnegative-integer?")
       (flvector-contract? (lambda () (flvector-ref (flvector 1.0) 1.0)) "flvector-ref:" "exact-nonnegative-integer?")
       (flvector-contract? (lambda () (flvector-ref (flvector 1.0) 1)) "flvector-ref:" "index is out of range" "valid range: [0, 0]")
       (flvector-contract? (lambda () (flvector-ref (flvector ) 0)) "flvector-ref:" "empty flvector")
       (flvector-contract? (lambda () (flvector-ref (flvector ) 999999999999999999999)) "flvector-ref:" "999999999999999999999")
       (flvector-contract? (lambda () (flvector-set! #f 0 1.0)) "flvector-set!:" "flvector?")
       (flvector-contract? (lambda () (flvector-set! (flvector 1.0) 0 1)) "flvector-set!:" "flonum?")
       (flvector-contract? (lambda () (flvector-set! (flvector ) 0 1)) "flvector-set!:" "empty flvector")))
