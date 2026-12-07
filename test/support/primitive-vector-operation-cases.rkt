#lang racket/base

(provide vector-operation-arities vector-operation-primitives vector-operation-arity-checks
         vector-operation-multiple-results vector-operation-single-refinements
         vector-operation-arguments vector-operation-imports native-vector-operation-imports
         vector-operation-cases-for)

(define vector-operation-arities
  `((vector*-length . 1) (vector*-ref . 2) (vector*-set! . 3)
    (vector->list . 1) (list->vector . 1) (vector->values . (1 2 3))
    (vector-append . ,(arity-at-least 0)) (vector-extend . (2 3)) (vector-set/copy . 3)
    (vector-take . 2) (vector-take-right . 2) (vector-drop . 2) (vector-drop-right . 2)
    (vector-split-at . 2) (vector-split-at-right . 2) (vector-memq . 2) (vector-memv . 2)
    (build-vector . 2) (vector-map . ,(arity-at-least 2)) (vector-map! . ,(arity-at-least 2))
    (vector-count . ,(arity-at-least 2)) (vector-argmin . 2) (vector-argmax . 2)
    (vector-filter . 2) (vector-filter-not . 2) (vector-member . (2 3))))

(define vector-operation-primitives (map car vector-operation-arities))
(define vector-operation-multiple-results '(vector->values vector-split-at vector-split-at-right))
(define vector-operation-single-refinements
  (filter (lambda (name)
            (not (or (memq name vector-operation-multiple-results)
                     (memq name '(vector*-length vector->list list->vector vector-set/copy)))))
          vector-operation-primitives))
(define vector-operation-arity-checks
  (for/list ([spec (in-list vector-operation-arities)])
    (define arity (cdr spec))
    (for/list ([count '(0 1 2 3 6)])
      (cond [(arity-at-least? arity) (<= (arity-at-least-value arity) count)]
            [(list? arity) (and (memv count arity) #t)]
            [else (= count arity)]))))

;; vector-operation-arguments : symbol? -> (listof list?)
;;   Sample each positional shape with values, boundary indices, and invalid arguments.
(define (vector-operation-arguments name)
  (case name
    [(vector*-length vector->list) '((#()) (#(1 2)) ((vector 1 2)) (#f))]
    [(vector*-ref) '((#(one two) 1) ((vector 'one) 0) (#(one) 1) (#(one) -1) (#f 0))]
    [(vector*-set!)
     '(((vector 1 2) 1 8) ((vector 1 2) 2 8) (#(1 2) 0 8) (#f 0 8))]
    [(list->vector) '(('()) ('(1 2)) ((cons 1 2)) (#f))]
    [(vector->values)
     '((#()) (#(1 2)) (#(1 2) 1) (#(1 2) 1 1) (#(1 2) 0 2) (#(1 2) 2 1) (#(1 2) -1) (#f))]
    [(vector-append) '(() (#()) (#(1) #() (vector 2 3)) (#(1) #f))]
    [(vector-extend) '((#(1) 3) (#(1) 3 'fill) (#(1) 1) (#(1) 0) (#(1) -1) (#f 1))]
    [(vector-set/copy) '((#(1 2) 1 8) ((vector 1 2) 0 8) (#(1) 1 8) (#f 0 8))]
    [(vector-take vector-take-right vector-drop vector-drop-right vector-split-at vector-split-at-right)
     '((#(1 2 3) 1) (#(1 2 3) 0) (#(1 2 3) 3) (#() 0) (#(1) -1) (#(1) 2) (#f 0))]
    [(vector-memq) '(('two #(one two three)) ('missing #(one two three)) ('one #()) ('one #f))]
    [(vector-memv) '((2 #(1 2 3)) (-0.0 #(0.0 -0.0)) (9 #(1 2 3)) (1 #()) (1 #f))]
    [(vector-member)
     '((2 #(1 2 3)) (9 #(1 2 3)) (2 #(1 2 3) <) (1 #() =)
       (1 #() add1) (1 #(1) #f) (1 #f))]
    [(build-vector) '((0 values) (3 add1) (-1 values) (0 (lambda () #t)) (1 #f))]
    [(vector-map vector-map! vector-count)
     '(((lambda (x) (set! probe-events (cons x probe-events)) (positive? x)) (vector -1 2 3))
       (< (vector 3 1) #(2 2)) (add1 (vector)) ((lambda () 7) (vector))
       (add1 (vector 1) #(1 2)) (add1 #f) (#f (vector 1)))]
    [(vector-argmin vector-argmax) '((abs #(-3 -2 2 1 3)) (values #(7)) (values #()) (values #f) (#f #(1)))]
    [(vector-filter vector-filter-not)
     '(((lambda (x) (set! probe-events (cons x probe-events)) (and (positive? x) 'keep)) #(-1 2 3))
       (positive? #()) ((lambda () 7) #()) (#f #(1)) (positive? #f))]
    [else (error 'vector-operation-arguments "missing sample inputs for ~s" name)]))

(define vector-operation-imports
  `((require (only-in webracket/primitives ,@vector-operation-primitives
                      [vector*-ref renamed-vector*-ref] [vector->values renamed-vector->values]
                      [vector-map renamed-vector-map] [unsafe-vector-copy imported-unsafe-vector-copy])
             (only-in racket/vector [vector-take provider-vector-take]))))

(define native-vector-operation-imports
  '((require (only-in racket/base
                      [vector*-ref renamed-vector*-ref] [vector->values renamed-vector->values])
             (only-in racket/vector vector-append vector-extend vector-set/copy
                      vector-take vector-take-right vector-drop vector-drop-right
                      vector-split-at vector-split-at-right vector-memq vector-memv
                      vector-map vector-map! vector-count vector-argmin vector-argmax
                      vector-filter vector-filter-not vector-member [vector-map renamed-vector-map]
                      [vector-take provider-vector-take])
             (only-in racket/unsafe/ops [unsafe-vector-copy imported-unsafe-vector-copy]))))

(define vector-operation-cases
  '((vector-map-empty-callback-arity (vector-map (lambda () #t) #()) contract)
    (vector-map!-empty-callback-arity
     (runtime-apply vector-map! (list (lambda (a b) a) (vector))) contract)
    (vector-count-empty-callback-arity (vector-count add1 #() #()) contract)
    (vector-member-empty-callback-arity (runtime-apply vector-member (list 7 #() add1)) contract)
    (build-vector-callback-two-values
     (vector*-ref (build-vector 1 (lambda (i) (values i i))) 0) arity)
    (vector-map-callback-zero-values
     (vector*-ref (vector-map (lambda (i) (values)) #(7)) 0) arity)
    (vector-map!-checks-result-before-write
     (let ([v (vector 1 2 3)] [visited '()])
       (define outcome
         (observe-single-result
          (lambda ()
            (vector-map! (lambda (x)
                           (set! visited (cons x visited))
                           (if (= x 2) (values x x) (+ x 10)))
                         v))))
       (list outcome (vector->list v) (reverse visited)))
     (returned (arity (11 2 3) (1 2))))
    (vector-count-callback-two-values
     (vector-count (lambda (i) (values #f #f)) #(7)) arity)
    (vector-filter-callback-two-values
     (vector-filter (lambda (i) (values #f #f)) #(7)) arity)
    (vector-filter-not-callback-zero-values
     (runtime-apply vector-filter-not (list (lambda (i) (values)) #(7))) arity)
    (vector-argmin-callback-two-values
     (vector-argmin (lambda (i) (values i i)) #(7)) arity)
    (vector-argmax-later-callback-zero-values
     (vector-argmax (lambda (i) (if (= i 7) i (values))) #(7 8)) arity)
    (vector-member-callback-zero-values
     (vector-member 7 #(7) (lambda (x y) (values))) arity)
    (vector-map-reads-live-input
     (let ([source (vector 1 2)])
       (define mapped (vector-map (lambda (x) (when (= x 1) (vector-set! source 1 9)) x) source))
       (list (vector->list mapped) (vector->list source) (eq? mapped source)))
     (returned ((1 9) (1 9) #f)))
    (vector-member-truthy-comparator
     (vector-member 7 #(7) (lambda (x y) 'match)) (returned 0))
    (vector-member-compares-left-to-right-and-stops
     (let ([calls '()])
       (define result
         (runtime-apply vector-member
                        (list 10 #(1 2 3)
                              (lambda (x y)
                                (set! calls (cons (list x y) calls))
                                (and (= y 2) 'found)))))
       (list result (reverse calls)))
     (returned (1 ((10 1) (10 2)))))
    (vector-map!-returns-destination
     (let ([v (vector 1 2 3)])
       (define result (let ([result (vector-map! + v #(10 20 30))]) result))
       (list (eq? v result) (vector->list result)))
     (returned (#t (11 22 33))))
    (vector-map-checks-lengths-before-callback
     (let ([calls 0])
       (define result
         (observe-single-result
          (lambda () (vector-map (lambda (x y) (set! calls (add1 calls)) x) #(1 2) #(3)))))
       (list result calls))
     (returned (contract 0)))
    (vector-extend-optional-fill
     (list (vector->list (vector-extend #(1) 3))
           (vector->list (runtime-apply vector-extend '(#(1) 3 fill))))
     (returned ((1 0 0) (1 fill fill))))
    (vector-slice-copies-input
     (let* ([source (vector 1 2)] [slice (vector-take source 2)] [copy (vector-set/copy source 0 7)])
       (vector-set! slice 1 8)
       (list (vector->list source) (vector->list slice) (vector->list copy)))
     (returned ((1 2) (1 8) (7 2))))
    (vector-split-at-two-values
     (let-values ([(prefix suffix) (vector-split-at #(1 2 3) 1)])
       (list (vector->list prefix) (vector->list suffix)))
     (returned ((1) (2 3))))
    (vector-split-at-right-two-values
     (let-values ([(prefix suffix) (runtime-apply vector-split-at-right '(#(1 2 3) 2))])
       (list (vector->list prefix) (vector->list suffix)))
     (returned ((1) (2 3))))
    (vector-split-at-single-binder (let ([v (vector-split-at #(1 2 3) 1)]) v) arity)
    (vector-split-at-right-single-binder (let ([v (vector-split-at-right #(1 2 3) 1)]) v) arity)
    (vector->values-zero-one-and-two
     (list (call-with-values (lambda () (vector->values #(1 2) 0 0)) list)
           (let ([value (vector->values #(1 2) 0 1)]) value)
           (call-with-values (lambda () (runtime-apply vector->values '(#(1 2)))) list))
     (returned (() 1 (1 2))))
    (vector->values-empty-single-binder (let ([v (vector->values #())]) v) arity)
    (vector->values-many-single-binder (let ([v (vector->values #(1 2))]) v) arity)
    (vector*-ref-keeps-operand-value-count
     (let ([value (vector*-ref (values #(1) #(2)) 0)]) value) arity)
    (vector*-ref-keeps-bounds-contract (let ([value (vector*-ref #(7) 1)]) value) contract)
    (shadowed-vector*-ref
     (let ([vector*-ref (lambda (v i) (values 1 2))]) (let ([value (vector*-ref #(7) 0)]) value))
     arity)))

(define module-vector-operation-cases
  '((native-provider-vector-take (vector->list (provider-vector-take #(1 2 3) 1)) (returned (1)))
    (imported-unsafe-vector-copy
     (list (vector->list (imported-unsafe-vector-copy #(1 2 3)))
           (vector->list (imported-unsafe-vector-copy #(1 2 3) 1))
           (vector->list (runtime-apply imported-unsafe-vector-copy '(#(1 2 3) 1 2))))
     (returned ((1 2 3) (2 3) (2))))
    (renamed-vector-operations
     (list (let ([x (renamed-vector*-ref #(7 8) 1)]) x)
           (call-with-values (lambda () (renamed-vector->values #(1 2))) list)
           (vector->list (renamed-vector-map add1 #(6 7))))
     (returned (8 (1 2) (7 8))))
    (vector-operation-applicable-struct
     (let ()
       (struct callable (procedure) #:property prop:procedure 0)
       (vector->list (vector-map (callable add1) #(6 7))))
     (returned (7 8)))))

;; vector-operation-cases-for : boolean? -> list?
;;   Add cases that require renamed imports or structure syntax in modules.
(define (vector-operation-cases-for module?)
  (append vector-operation-cases (if module? module-vector-operation-cases '())))
