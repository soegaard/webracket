#lang racket/base

(provide treelist-arities treelist-arity-checks treelist-primitives treelist-boolean-primitives
         treelist-arguments treelist-imports treelist-native-imports treelist-cases-for)

(define treelist-arities
  `((treelist? . 1) (treelist . ,(arity-at-least 0)) (make-treelist . (1 2))
    (treelist-empty? . 1) (treelist-length . 1) (treelist-ref . 2) (treelist-first . 1) (treelist-last . 1)
    (treelist-add . 2) (treelist-set . 3) (treelist-take . 2) (treelist-drop . 2)
    (treelist-split-at . 2) (treelist-append . ,(arity-at-least 0))
    (treelist-cons . 2) (treelist-insert . 3) (treelist-delete . 2)
    (treelist-take-right . 2) (treelist-drop-right . 2) (treelist-sublist . 3)
    (treelist-reverse . 1) (treelist-rest . 1) (treelist-append* . 1) (treelist-flatten . 1)
    (vector->treelist . 1) (treelist->vector . 1) (list->treelist . 1) (treelist->list . 1)
    (treelist-sort . 2) (treelist-map . 2) (treelist-for-each . 2) (treelist-filter . 2)
    (treelist-find . 2) (treelist-member? . (2 3)) (treelist-index-of . (2 3))))

(define treelist-primitives (map car treelist-arities))
(define treelist-arity-checks
  (for/list ([spec (in-list treelist-arities)])
    (define arity (cdr spec))
    (for/list ([count '(0 1 2 3 6)])
      (cond [(arity-at-least? arity) (>= count (arity-at-least-value arity))]
            [(list? arity) (and (memv count arity) #t)]
            [else (= count arity)]))))

(define treelist-boolean-primitives '(treelist? treelist-empty? treelist-member?))

;; treelist-arguments : symbol? -> (listof list?)
;;   Sample each positional shape, including boundary indices and callbacks.
(define (treelist-arguments name)
  (case name
    [(treelist?) '(((treelist)) ((treelist 1)) (#()) (#f))]
    [(treelist) '(() (7) (1 2 #f 4))]
    [(make-treelist) '((0) (2) (3 7) (-1) (#f 7))]
    [(treelist-empty? treelist-length) '(((treelist)) ((treelist 1 2 3)) (#f))]
    [(treelist-ref) '(((treelist 1 2 3) 2) ((treelist 1) -1) ((treelist 1) 1) ((treelist 1) #f))]
    [(treelist-first treelist-last treelist-rest)
     '(((treelist 1 2 3)) ((treelist 1)) ((treelist)) (#f))]
    [(treelist-add) '(((treelist 1 2) 3) ((treelist) 1) (#f 1))]
    [(treelist-cons) '((1 (treelist 2 3)) (1 (treelist)) (1 #f))]
    [(treelist-set treelist-insert)
     '(((treelist 1 2 3) 1 7) ((treelist 1) 1 7) ((treelist) 0 7)
       ((treelist 1) -1 7) (#f 0 7))]
    [(treelist-take treelist-drop treelist-split-at treelist-take-right treelist-drop-right)
     '(((treelist 1 2 3) 1) ((treelist 1 2 3) 0) ((treelist 1 2 3) 3) ((treelist) 0)
       ((treelist 1) -1) ((treelist 1) 2) (#f 0))]
    [(treelist-delete) '(((treelist 1 2 3) 1) ((treelist 1) 0) ((treelist) 0) (#f 0))]
    [(treelist-sublist)
     '(((treelist 1 2 3) 1 3) ((treelist 1 2 3) 1 1) ((treelist 1) 1 0) ((treelist 1) 0 2) (#f 0 1))]
    [(treelist-append) '(() ((treelist 1)) ((treelist 1) (treelist) (treelist 2 3)) ((treelist 1) #f))]
    [(treelist-reverse treelist->list treelist->vector) '(((treelist 1 2 3)) ((treelist)) (#f))]
    [(treelist-append*) '(((treelist (treelist 1) (treelist) (treelist 2 3))) ((treelist)) ((treelist 1)) (#f))]
    [(treelist-flatten) '(((treelist (treelist 1 (treelist 2)) 3 (treelist))) ((treelist)) (7))]
    [(vector->treelist) '(((vector 1 2 3)) (#(1 2)) (#()) (#f))]
    [(list->treelist) '(((quote (1 2 3))) ((quote ())) ((cons 1 2)) (#f))]
    [(treelist-sort) '(((treelist 3 1 2) <) ((treelist) <) ((treelist) add1) ((treelist 1) #f))]
    [(treelist-map treelist-for-each treelist-find)
     '(((treelist -1 2 3) (lambda (x) (set! probe-events (cons x probe-events)) (positive? x)))
       ((treelist) add1) ((treelist) (lambda () 7)) ((treelist 1) #f) (#f add1))]
    [(treelist-filter)
     '(((lambda (x) (set! probe-events (cons x probe-events)) (positive? x)) (treelist -1 2 3))
       (add1 (treelist)) ((lambda () 7) (treelist)) (#f (treelist 1)) (add1 #f))]
    [(treelist-member? treelist-index-of)
     '(((treelist 1 2 3) 2) ((treelist 1 2 3) 9) ((treelist 1 2 3) 3 <) ((treelist) 7 =)
       ((treelist) 1 add1) ((treelist 1) 1 #f) (#f 1))]
    [else (error 'treelist-arguments "missing sample inputs for ~s" name)]))

(define treelist-imports
  (list (list 'require
              (append '(only-in webracket/primitives) treelist-primitives
                      '([treelist-ref renamed-treelist-ref]
                        [treelist-empty? renamed-treelist-empty?])))))

;; The native oracle delegates to racket/treelist. The optional fill and
;; split-at are part of WebRacket's surface and have explicit reference forms.
(define treelist-native-imports
  '((require (except-in racket/treelist make-treelist)
             (only-in racket/treelist [make-treelist native-make-treelist]
                      [treelist-ref renamed-treelist-ref] [treelist-empty? renamed-treelist-empty?]))
    (define (make-treelist n [fill #f]) (native-make-treelist n fill))
    (define (treelist-split-at tl n) (values (treelist-take tl n) (treelist-drop tl n)))))

(define treelist-cases
  '((treelist-default-fill
     (list (treelist->list (make-treelist 2))
           (treelist->list (runtime-apply make-treelist '(2)))
           (treelist->list (runtime-apply make-treelist '(2 fill))))
     (returned ((#f #f) (#f #f) (fill fill))))
    (treelist-empty-map-validates-callback (treelist-map (treelist) (lambda () 7)) contract)
    (treelist-empty-for-each-validates-callback
     (runtime-apply treelist-for-each (list (treelist) (lambda (x y) x))) contract)
    (treelist-empty-filter-validates-callback (treelist-filter (lambda () 7) (treelist)) contract)
    (treelist-empty-find-validates-callback (treelist-find (treelist) (lambda () 7)) contract)
    (treelist-empty-member-validates-callback (runtime-apply treelist-member? (list (treelist) 7 add1)) contract)
    (treelist-empty-index-validates-callback (treelist-index-of (treelist) 7 add1) contract)
    (treelist-empty-sort-validates-callback (treelist-sort (treelist) add1) contract)
    (treelist-map-callback-zero-values
     (treelist-ref (treelist-map (treelist 7) (lambda (x) (values))) 0) arity)
    (treelist-map-callback-two-values
     (treelist-ref (runtime-apply treelist-map (list (treelist 7) (lambda (x) (values x x)))) 0) arity)
    (treelist-filter-callback-zero-values (treelist-filter (lambda (x) (values)) (treelist 7)) arity)
    (treelist-find-callback-two-values (treelist-find (treelist 7) (lambda (x) (values #f #f))) arity)
    (treelist-member-callback-two-values
     (boolean=? (treelist-member? (treelist 7) 7 (lambda (x y) (values #f #f))) #f) arity)
    (treelist-index-callback-zero-values
     (let ([x (runtime-apply treelist-index-of (list (treelist 7) 7 (lambda (x y) (values))))]) x) arity)
    (treelist-sort-callback-two-values (treelist-sort (treelist 2 1) (lambda (x y) (values #f #f))) arity)
    (treelist-for-each-ignores-callback-values
     (let ([calls '()])
       (define result
         (let ([x (treelist-for-each (treelist 1 2 3)
                                    (lambda (x)
                                      (set! calls (cons x calls))
                                      (if (= x 2) (values) (values x x))))])
           x))
       (list (void? result) (reverse calls)))
     (returned (#t (1 2 3))))
    (treelist-find-stops-at-first
     (let ([calls '()])
       (define result (treelist-find (treelist 1 2 3)
                                     (lambda (x) (set! calls (cons x calls)) (and (= x 2) 'keep))))
       (list result (reverse calls)))
     (returned (2 (1 2))))
    (treelist-member-returns-boolean
     (let ([calls '()])
       (define result (boolean=? (treelist-member? (treelist 2 3 4) 1
                                                   (lambda (x y)
                                                     (set! calls (cons (list x y) calls))
                                                     (and (= y 3) 'found)))
                                 #t))
       (list result (reverse calls)))
     (returned (#t ((1 2) (1 3)))))
    (treelist-ref-single-binder (let ([x (treelist-ref (treelist 17) 0)]) x) (returned 17))
    (treelist-ref-keeps-contract (let ([x (treelist-ref (treelist) 0)]) x) contract)
    (treelist-ref-requires-one-value-from-operand
     (let ([x (treelist-ref (values (treelist 7) (treelist 8)) 0)]) x) arity)
    (treelist-split-at-two-values
     (let-values ([(prefix suffix) (treelist-split-at (treelist 7 8 9) 1)])
       (list (treelist->list prefix) (treelist->list suffix)))
     (returned ((7) (8 9))))
    (treelist-split-at-single-binder (let ([x (treelist-split-at (treelist 7 8) 1)]) x) arity)
    (shadowed-treelist-ref
     (let ([treelist-ref (lambda (tl i) (values 1 2))]) (let ([x (treelist-ref (treelist) 0)]) x))
     arity)
    (shadowed-treelist-member?
     (let ([treelist-member? (lambda (tl v) 'truthy)]) (boolean=? (treelist-member? (treelist) 7) #t))
     contract)
    (treelist-vector-result-is-a-mutable-copy
     (let* ([t (vector->treelist #(7 8))] [result (treelist->vector t)])
       (vector-set! result 1 5)
       (list (immutable? result) (vector->list result) (treelist->list t)))
     (returned (#f (7 5) (7 8))))
    (treelist-branch-boundaries
     (for/list ([length (in-list '(31 32 33 1023 1024 1025))])
       (let* ([original (make-treelist length 7)]
              [extended (treelist-add original 8)]
              [changed (treelist-set extended (sub1 length) 9)])
         (let-values ([(prefix suffix) (treelist-split-at changed (sub1 length))])
           (list (treelist-last original) (treelist-length prefix) (treelist->list suffix)))))
     (returned ((7 30 (9 8)) (7 31 (9 8)) (7 32 (9 8))
                (7 1022 (9 8)) (7 1023 (9 8)) (7 1024 (9 8)))))))

(define treelist-module-cases
  '((renamed-treelist-calls
     (list (let ([x (renamed-treelist-ref (treelist 7 8) 1)]) x)
           (boolean=? (renamed-treelist-empty? (treelist)) #t))
     (returned (8 #t)))
    (treelist-applicable-struct
     (let ()
       (struct callable (procedure) #:property prop:procedure 0)
       (treelist->list (treelist-filter (callable positive?) (treelist -1 2 3))))
     (returned (2 3)))))

;; treelist-cases-for : boolean? -> list?
;;   Add cases that require renamed imports or structure syntax in modules.
(define (treelist-cases-for module?)
  (append treelist-cases (if module? treelist-module-cases '())))
