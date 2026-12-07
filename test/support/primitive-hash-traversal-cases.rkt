#lang racket/base

(provide hash-traversal-arities hash-traversal-primitives hash-traversal-arity-checks
         hash-traversal-boolean-primitives hash-traversal-single-refinements
         hash-traversal-arguments hash-traversal-imports native-hash-traversal-imports
         hash-traversal-cases-for)

(define hash-traversal-arities
  '((eq? . 2) (eqv? . 2) (equal? . 2) (equal-always? . 2)
    (eq-hash-code . 1) (eqv-hash-code . 1) (equal-hash-code . 1) (equal-always-hash-code . 1)
    (hash-iterate-first . 1) (hash-iterate-next . 2)
    (hash-iterate-key . (2 3)) (hash-iterate-value . (2 3)) (hash-iterate-pair . (2 3))
    (hash-iterate-key+value . (2 3))
    (hash->list . (1 2)) (hash-keys . (1 2)) (hash-values . (1 2)) (hash-keys-subset? . 2)
    (hash-ref! . 3) (hash-update . (3 4)) (hash-update! . (3 4))
    (hash-for-each . (2 3)) (hash-map . (2 3))
    (hash-filter . 2) (hash-filter-keys . 2) (hash-filter-values . 2)))

(define hash-traversal-primitives (map car hash-traversal-arities))
(define hash-traversal-boolean-primitives '(eq? eqv? equal? equal-always? hash-keys-subset?))
(define hash-traversal-single-refinements
  (filter (lambda (name)
            (not (memq name '(eq? eqv? equal-hash-code equal-always-hash-code
                             hash-iterate-first hash-iterate-next hash-iterate-key+value))))
          hash-traversal-primitives))
(define hash-traversal-arity-checks
  (for/list ([spec (in-list hash-traversal-arities)])
    (define arity (cdr spec))
    (for/list ([count '(0 1 2 3 6)])
      (if (list? arity) (and (memv count arity) #t) (= count arity)))))

;; hash-traversal-arguments : symbol? -> (listof list?)
;;   Sample public call shapes. Iterator positions refer to the generated table argument arg0.
(define (hash-traversal-arguments name)
  (case name
    [(eq?) '((1 1) (1 2) ('a 'a) ('a 'b) ((box 1) (box 1)) (#f #f))]
    [(eqv?) '((1 1) (1 2) (1 1.0) (0.0 -0.0) ('a 'a) ((box 1) (box 1)))]
    [(equal? equal-always?)
     '(((list 1 2) (list 1 2)) ((list 1 2) (list 2 1))
       ((vector 1) (vector 1)) ((box 1) (box 1)) ((hash 'a 1) (hash 'a 1)) (#t #f))]
    [(eq-hash-code eqv-hash-code equal-hash-code equal-always-hash-code)
     '((1) (-0.0) ('a) (#f) ((list 1 2)) ((vector 1 2)) ((hash 'a 1)))]
    [(hash-iterate-first) '(((hash)) ((hash 'a 1)) ((make-hasheq '((a . 1)))) (#f))]
    [(hash-iterate-next)
     '(((hash 'a 1) (hash-iterate-first arg0)) ((make-hasheq '((a . 1))) (hash-iterate-first arg0))
       ((hash 'a 1 'b 2) (hash-iterate-first arg0)) (#f 0))]
    [(hash-iterate-key hash-iterate-value hash-iterate-pair hash-iterate-key+value)
     '(((hash 'a 1) (hash-iterate-first arg0)) ((make-hasheq '((a . 1))) (hash-iterate-first arg0))
       ((hash 'a 1) (hash-iterate-first arg0) 'absent)
       ((hash) 999 'absent) ((hash) 999) (#f 0))]
    [(hash->list hash-keys hash-values)
     '(((hash)) ((hash 'a 1)) ((make-hash '((a . 1))) #f) ((hash 'a 1) #t) (#f))]
    [(hash-keys-subset?)
     '(((hash 'a 1) (hash 'a 7 'b 8)) ((hash 'b 9) (hash 'a 1)) ((hasheq) (hasheq))
       ((make-hasheq '((a . 1))) (hasheq 'a 1)) ((hasheq 'a 1) (hash 'a 1)) (#f (hash)))]
    [(hash-ref!)
     '(((make-hash) 'a 7) ((make-hasheq) 'a (lambda () 7)) ((make-hashalw '((a . 1))) 'a (lambda () 7))
       ((hash 'a 1) 'a 7) (#f 'a 7))]
    [(hash-update)
     '(((hash 'a 1) 'a add1) ((hash) 'a add1 7) ((hash) 'a add1 (lambda () 7))
       ((hash) 'a add1) ((hash 'a 1) 'a #f) ((make-hash) 'a add1 7))]
    [(hash-update!)
     '(((make-hash '((a . 1))) 'a add1) ((make-hasheqv) 'a add1 7)
       ((make-hashalw) 'a add1 (lambda () 7)) ((make-hash) 'a add1)
       ((make-hash '((a . 1))) 'a #f) ((hash 'a 1) 'a add1))]
    [(hash-for-each hash-map)
     ;; Racket CS can forward the final callback's values when try-order? is true.
     ;; Use a void callback for this shared ordered-call observation.
     '(((hash 'a 1) (lambda (k v) (set! probe-events (cons k probe-events)) (+ v 1)))
       ((make-hasheq '((a . 1))) (lambda (k v) (set! probe-events (cons k probe-events))) #t)
       ((hash) (lambda (k v) v)) ((hash) (lambda () 7)) (#f (lambda (k v) v)))]
    [(hash-filter)
     '(((hash 'a 1) (lambda (k v) (and (= v 1) 'keep)))
       ((make-hash '((a . 1))) (lambda (k v) #f)) ((hash) (lambda (k v) #t)) (#f (lambda (k v) #t)))]
    [(hash-filter-keys)
     '(((hasheq 'a 1) symbol?) ((make-hash '((a . 1))) number?) ((hash) symbol?) (#f symbol?))]
    [(hash-filter-values)
     '(((hashalw 'a 1) add1) ((make-hasheqv '((a . 1))) negative?) ((hash) positive?) (#f positive?))]
    [else (error 'hash-traversal-arguments "missing sample inputs for ~s" name)]))

(define hash-traversal-imports
  `((require (only-in webracket/primitives ,@hash-traversal-primitives
                      [hash->list renamed-hash->list] [hash-iterate-key+value renamed-hash-iterate-key+value]
                      [hash-keys-subset? renamed-hash-keys-subset?]))))
(define native-hash-traversal-imports
  '((require (only-in racket/hash hash-filter hash-filter-keys hash-filter-values)
             (only-in racket/base [hash->list renamed-hash->list]
                      [hash-iterate-key+value renamed-hash-iterate-key+value]
                      [hash-keys-subset? renamed-hash-keys-subset?]))))

(define hash-traversal-cases
  '((hash->list-first-class-one (runtime-apply hash->list (list (hash 'a 1))) (returned ((a . 1))))
    (hash->list-first-class-two (runtime-apply hash->list (list (hash 'a 1) #f)) (returned ((a . 1))))
    (hash-map-two-values (car (hash-map (hash 'a 1) (lambda (k v) (values k v)))) arity)
    (hash-map-mutable-zero-values (car (hash-map (make-hasheq '((a . 1))) (lambda (k v) (values)))) arity)
    (hash-filter-values-zero-values (hash-count (hash-filter-values (hash 'a 1) (lambda (v) (values)))) arity)
    (hash-filter-keys-mutable-two-values
     (hash-count (hash-filter-keys (make-hash '((a . 1))) (lambda (k) (values #f #f)))) arity)
    (hash-filter-two-values (hash-count (hash-filter (hashalw 'a 1) (lambda (k v) (values k v)))) arity)
    (hash-update-two-values (hash-ref (hash-update (hash 'a 1) 'a (lambda (v) (values v (+ v 1)))) 'a) arity)
    (hash-update-fallback-two-values (hash-count (hash-update (hasheq) 'a add1 (lambda () (values 1 2)))) arity)
    (hash-update!-bad-result-keeps-entry
     (let ([h (make-hasheq '((a . 1)))])
       (define outcome (observe-single-result (lambda () (hash-update! h 'a (lambda (v) (values v (+ v 1)))))))
       (list outcome (observe-single-result (lambda () (hash-ref h 'a)))))
     (returned (arity (returned 1))))
    (hash-update!-bad-fallback-never-inserts
     (let ([h (make-hash)])
       (list (observe-single-result (lambda () (hash-update! h 'a add1 (lambda () (values 1 2)))))
             (hash-has-key? h 'a)))
     (returned (arity #f)))
    (hash-update!-bad-result-never-inserts
     (let ([h (make-hasheqv)])
       (list (observe-single-result (lambda () (hash-update! h 'a (lambda (v) (values)) 7)))
             (hash-has-key? h 'a)))
     (returned (arity #f)))
    (hash-ref!-bad-fallback-never-inserts
     (let ([h (make-hashalw)])
       (list (observe-single-result (lambda () (hash-ref! h 'a (lambda () (values 1 2)))))
             (hash-has-key? h 'a)))
     (returned (arity #f)))
    (hash-ref!-present-key-skips-fallback
     (let ([h (make-hash '((a . #f)))] [calls 0])
       (define (fallback) (set! calls (add1 calls)) 8)
       (list (hash-ref! h 'a fallback) (hash-ref! h 'b fallback) (hash-ref! h 'b fallback)
             (hash-count h) calls))
     (returned (#f 8 8 2 1)))
    (hash-for-each-ignores-result-count
     (let ([n 0])
       (define result (hash-for-each (hash 'a 1 'b 2)
                                     (lambda (k v) (set! n (+ n v)) (if (= v 1) (values) (values v v)))))
       (list (void? result) n))
     (returned (#t 3)))
    (equivalent-keys-have-consistent-hash-codes
     (let ([key (box 7)])
       (list (= (eq-hash-code key) (eq-hash-code key))
             (= (eqv-hash-code -0.0) (eqv-hash-code (- 0.0)))
             (= (equal-hash-code (vector 1 2)) (equal-hash-code (vector 1 2)))
             (= (equal-always-hash-code (vector-immutable 1 2)) (equal-always-hash-code (vector-immutable 1 2)))))
     (returned (#t #t #t #t)))
    (hash-iterator-accessors-agree
     (for/list ([h (in-list (list (hash 'a 7) (hasheq 'a 7) (hasheqv 'a 7) (hashalw 'a 7)
                                  (make-hash '((a . 7))) (make-hasheq '((a . 7)))
                                  (make-hasheqv '((a . 7))) (make-hashalw '((a . 7)))))])
       (define p (hash-iterate-first h))
       (list (hash-iterate-pair h p)
             (hash-iterate-key h p) (hash-iterate-value h p) (hash-iterate-next h p)))
     (returned (((a . 7) a 7 #f) ((a . 7) a 7 #f) ((a . 7) a 7 #f) ((a . 7) a 7 #f)
                ((a . 7) a 7 #f) ((a . 7) a 7 #f) ((a . 7) a 7 #f) ((a . 7) a 7 #f))))
    (hash-iterate-key+value-two-values
     (let ([h (hash 'a 7)])
       (call-with-values (lambda () (hash-iterate-key+value h (hash-iterate-first h))) list))
     (returned (a 7)))
    (hash-iterate-key+value-bad-position-two-values
     (list (call-with-values (lambda () (hash-iterate-key+value (hash) 999 'absent)) list)
           (call-with-values (lambda () (runtime-apply hash-iterate-key+value (list (hash) 999 'absent))) list))
     (returned ((absent absent) (absent absent))))
    (hash-iterator-positions-are-public
     (let* ([h (hash 'a 7)]
            [direct (hash-iterate-first h)]
            [indirect (runtime-apply hash-iterate-first (list h))])
       (list (exact-nonnegative-integer? direct) (exact-nonnegative-integer? indirect)
             (hash-iterate-key h indirect)
             (runtime-apply hash-iterate-value (list h direct))))
     (returned (#t #t a 7)))
    (hash-iterate-key+value-single-binder
     (let ([v (hash-iterate-key+value (hash) 999 'absent)]) v) arity)
    (hash-iterate-next-invalid-index
     (let ([next (hash-iterate-next (hash 'a 1) 999)])
       (or (not next) (exact-nonnegative-integer? next)))
     (returned #t))
    (hash-collection-contents
     (let ([h (make-hasheq '((a . 1) (b . 2) (c . 3)))])
       (define (same-members? expected actual)
         (and (= (length actual) (length expected))
              (andmap (lambda (v) (and (member v actual) #t)) expected)))
       (list (same-members? '(a b c) (hash-keys h))
             (same-members? '(1 2 3) (hash-values h #t))
             (same-members? '((a . 1) (b . 2) (c . 3)) (hash->list h))
             (hash-keys-subset? (hasheq 'b 0) h)))
     (returned (#t #t #t #t)))
    (hash-filter-preserves-comparison-and-mutability
     (for/list ([h (in-list (list (hashalw 'a 1 'b 2) (make-hasheq '((a . 1) (b . 2)))))])
       (define filtered (hash-filter h (lambda (k v) (and (= v 2) 'keep))))
       (list (immutable? filtered) (hash-eq? filtered) (hash-equal-always? filtered)
             (hash-ref filtered 'b) (hash-has-key? filtered 'a) (hash-count h)))
     (returned ((#t #f #t 2 #f 2) (#f #t #f 2 #f 2))))
    (hash-update-optional-failure
     (let ([h (hashalw 'a 1)] [m (make-hashalw)])
       (define updated (hash-update h 'b add1 (lambda () 7)))
       (define mutated (runtime-apply hash-update! (list m 'b add1 7)))
       (list (hash-ref updated 'b) (hash-has-key? h 'b) (hash-equal-always? updated)
             (hash-ref m 'b) (void? mutated)))
     (returned (8 #f #t 8 #t)))
    (hash-keys-subset-keeps-type-check
     (boolean=? (hash-keys-subset? #f (hash)) #t) contract)
    (mixed-hash-key-comparison-contract
     (boolean=? (hash-keys-subset? (hasheq 'a 1) (hash 'a 1)) #t) contract)
    (mixed-empty-hash-key-comparison-contract
     (runtime-apply hash-keys-subset? (list (make-hasheqv) (hashalw))) contract)
    (shadowed-hash-keys-subset?
     (let ([hash-keys-subset? (lambda (a b) 'truthy)])
       (boolean=? (hash-keys-subset? (hash) (hash)) #t))
     contract)
    (shadowed-hash-map
     (let ([hash-map (lambda (h p) (values h p))])
       (let ([value (hash-map (hash) #f)]) value))
     arity)))

(define module-hash-traversal-cases
  '((renamed-hash-traversal
     (list (runtime-apply renamed-hash->list (list (hash 'a 7)))
           (call-with-values (lambda () (renamed-hash-iterate-key+value (hash) 999 'absent)) list)
           (boolean=? (renamed-hash-keys-subset? (hasheq 'a 1) (hasheq 'a 9 'b 2)) #t))
     (returned (((a . 7)) (absent absent) #t)))
    (in-hash-iteration
     (for/list ([h (in-list (list (hash 'a 7 'b 8) (make-hash '((a . 7) (b . 8)))))])
       (for/sum ([(k v) (in-hash h)]) v))
     (returned (15 15)))))

;; hash-traversal-cases-for : boolean? -> list?
;;   Add the renamed import cases for module programs.
(define (hash-traversal-cases-for module?)
  (append hash-traversal-cases (if module? module-hash-traversal-cases '())))
