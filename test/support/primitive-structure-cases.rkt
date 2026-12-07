#lang racket/base

(require racket/list)

(provide structure-repros structure-cases-for structure-imports
         structure-arities structure-arity-checks structure-primitives structure-arguments
         structure-boolean-primitives structure-single-refinements structure-multiple-results
         structure-library-definitions structure-library-exports
         structure-consumer-check structure-consumer-expected)

(define structure-arities
  `((make-prefab-struct . ,(arity-at-least 1)) (prefab-key? . 1)
    (prefab-struct-key . 1) (prefab-struct-type-key+field-count . 1)
    (make-struct-type . (4 5 6 7 8 9 10 11))
    (make-struct-field-accessor . (2 3 4 5)) (make-struct-field-mutator . (2 3 4 5))
    (struct-type? . 1) (struct-type-authentic? . 1) (procedure-struct-type? . 1)
    (struct-constructor-procedure? . 1) (struct-predicate-procedure? . 1)
    (struct-accessor-procedure? . 1) (struct-mutator-procedure? . 1)
    (make-struct-type-property . (1 2 3 4 5 6 7))
    (struct-type-property? . 1) (struct-type-property-accessor-procedure? . 1)
    (struct-type-property-predicate-procedure? . (1 2))))

(define structure-primitives (map car structure-arities))
(define structure-boolean-primitives
  '(prefab-key? struct-type? struct-type-authentic? procedure-struct-type?
    struct-constructor-procedure? struct-predicate-procedure? struct-accessor-procedure? struct-mutator-procedure?
    struct-type-property? struct-type-property-accessor-procedure? struct-type-property-predicate-procedure?))
(define structure-single-refinements
  '(make-prefab-struct prefab-key? prefab-struct-key prefab-struct-type-key+field-count procedure-struct-type?))
(define structure-multiple-results '((make-struct-type . 5) (make-struct-type-property . 3)))
(define structure-arity-checks
  (for/list ([spec (in-list structure-arities)])
    (define arity (cdr spec))
    (for/list ([n '(0 1 2 3 6)])
      (cond [(arity-at-least? arity) (<= (arity-at-least-value arity) n)]
            [(list? arity) (and (memv n arity) #t)]
            [else (= n arity)]))))

;; prefixes : list? exact-nonnegative-integer? -> (listof list?)
;;   Exercise every valid positional width and both immediately invalid widths.
(define (prefixes arguments minimum)
  (append (for/list ([count (in-range (sub1 minimum) (add1 (length arguments)))])
            (take arguments count))
          (list (append arguments '(#f)))))

(define plain-type-expression
  '(let-values ([(type ctor pred ref put) (make-struct-type 'plain-observation #f 1 0)]) type))
(define read-field-expression
  '(let-values ([(type ctor pred ref put) (make-struct-type 'read-observation #f 1 0)]) ref))
(define write-field-expression
  '(let-values ([(type ctor pred ref put) (make-struct-type 'write-observation #f 1 0)]) put))
(define prefab-type-expression
  '(let-values ([(type ctor pred ref put) (make-struct-type 'prefab-observation #f 1 0 #f '() 'prefab #f '(0))]) type))
(define property-expression
  '(let-values ([(property pred ref) (make-struct-type-property 'property-observation)]) property))
(define property-predicate-expression
  '(let-values ([(property pred ref) (make-struct-type-property 'predicate-observation)]) pred))
(define property-accessor-expression
  '(let-values ([(property pred ref) (make-struct-type-property 'accessor-observation)]) ref))

;; structure-arguments : symbol? -> (listof list?)
;;   Provide independent valid, rejected, and boundary inputs for structure operations.
(define (structure-arguments name)
  (case name
    [(make-prefab-struct)
     '(() ('empty-struct) ('point-struct 17 23) ('(prefab-one 1 (0 #f) #()) 'word)
       ('(prefab-one 1 (1 unset) #()) 'word 'unset) (#f 23) (42))]
    [(prefab-key?) '((#f) ('point) ('(point 2 (0 #f) #())) ('(point 2 (0 #f) #(0 0))) (42))]
    [(prefab-struct-key) '(((make-prefab-struct 'point-struct 17 23)) (#f) (42))]
    [(prefab-struct-type-key+field-count)
     `((,plain-type-expression) (,prefab-type-expression) (#f) (42))]
    [(make-struct-type)
     (append (prefixes '('wide-observation #f 1 0 #f '() #f #f '() #f 'make-wide-observation) 4)
             '((42 #f 0 0) ('bad #f -1 0) ('bad #f 0 0 #f #f)))]
    [(make-struct-field-accessor make-struct-field-mutator)
     (define factory-input (if (eq? name 'make-struct-field-accessor) read-field-expression write-field-expression))
     (append (prefixes `(,factory-input 0 'field "field contract" 'test-realm) 2)
             `((,factory-input 1) (,factory-input -1) (42 0) (,factory-input 0 42)))]
    [(struct-type? struct-type-authentic? procedure-struct-type?)
     `((,plain-type-expression) (,prefab-type-expression) (#f) (42))]
    [(struct-constructor-procedure? struct-predicate-procedure? struct-accessor-procedure? struct-mutator-procedure?)
     (define member (case name
                      [(struct-constructor-procedure?) 'ctor]
                      [(struct-predicate-procedure?) 'pred]
                      [(struct-accessor-procedure?) 'ref]
                      [(struct-mutator-procedure?) 'put]))
     `(((let-values ([(type ctor pred ref put) (make-struct-type 'procedure-observation #f 1 0)]) ,member))
       ((lambda (x) x)) (#f))]
    [(make-struct-type-property)
     (append (prefixes '('wide-property #f '() #f 'field "field contract" 'test-realm) 1)
             '((42) ('bad #f #f) ('bad #f '() #f #f #f #f) ('bad (lambda (x) x))))]
    [(struct-type-property?) `((,property-expression) ((lambda (x) x)) (#f))]
    [(struct-type-property-accessor-procedure?)
     `((,property-accessor-expression) (,property-predicate-expression) (#f))]
    [(struct-type-property-predicate-procedure?)
     `((,property-predicate-expression) (,property-predicate-expression #f)
       (,property-predicate-expression ,property-expression) (,property-predicate-expression 42) (#f))]))

(define structure-repros
  '((indirect-structure-type
     (let-values ([(type new instance? ref mutator)
                   (runtime-apply make-struct-type '(indirect-type #f 1 0))])
       (define instance (new 17))
       (list (struct-type? type) (instance? instance) (ref instance 0)
             (struct-mutator-procedure? mutator)))
     (returned (#t #t 17 #t)))
    (indirect-structure-property
     (let-values ([(property predicate accessor)
                   (runtime-apply make-struct-type-property '(indirect-property))])
       (list (struct-type-property? property)
             (struct-type-property-predicate-procedure? predicate property)
             (struct-type-property-accessor-procedure? accessor)))
     (returned (#t #t #t)))
    (indirect-field-accessor
     (let-values ([(type new instance? ref mutator) (make-struct-type 'field-reader #f 1 0)])
       (define get (runtime-apply make-struct-field-accessor (list ref 0)))
       (list (struct-accessor-procedure? get) (get (new 23))))
     (returned (#t 23)))
    (indirect-field-mutator
     (let-values ([(type new instance? ref mutator) (make-struct-type 'field-writer #f 1 0)])
       (define put (runtime-apply make-struct-field-mutator (list mutator 0)))
       (define instance (new 29))
       (put instance 31)
       (list (struct-mutator-procedure? put) (ref instance 0)))
     (returned (#t 31)))
    (indirect-property-predicate-without-descriptor
     (let-values ([(property predicate accessor) (make-struct-type-property 'predicate)])
       (list (runtime-apply struct-type-property-predicate-procedure? (list predicate))
             (runtime-apply struct-type-property-predicate-procedure? (list predicate #f))
             (runtime-apply struct-type-property-predicate-procedure? (list predicate property))))
     (returned (#t #t #t)))
    (false-structure-property-list
     (begin (make-struct-type 'bad-property-list #f 0 0 #f #f) 'accepted)
     contract)
    (false-super-property-list
     (begin (make-struct-type-property 'bad-super-property #f #f) 'accepted)
     contract)
    (false-property-realm
     (begin (make-struct-type-property 'bad-realm #f '() #f #f #f #f) 'accepted)
     contract)))

(define structure-context-cases
  '((prefab-fields-and-type-identity
     (let-values ([(type new instance? ref put)
                   (make-struct-type 'known-prefab #f 1 1 'auto '() 'prefab #f '(0))])
       (define key (prefab-struct-key (new 11)))
       (define instance (runtime-apply make-prefab-struct (list key 11 'explicit)))
       (list (prefab-key? key) (equal? (prefab-struct-type-key+field-count type) (cons key 2))
             (instance? instance) (ref instance 0) (ref instance 1)))
     (returned (#t #t #t 11 explicit)))
    (structure-positional-arity
     (map (lambda (count) (procedure-arity-includes? make-struct-type count)) '(3 4 5 6 7 8 9 10 11 12))
     (returned (#f #t #t #t #t #t #t #t #t #f)))
    (property-positional-arity
     (map (lambda (count) (procedure-arity-includes? make-struct-type-property count)) '(0 1 2 3 4 5 6 7 8))
     (returned (#f #t #t #t #t #t #t #t #f)))
    (structure-type-results-require-five-bindings
     (let ([type (make-struct-type 'wrong-binder #f 0 0)]) type)
     arity)
    (structure-property-results-require-three-bindings
     (let ([property (make-struct-type-property 'wrong-binder)]) property)
     arity)
    (structure-constructor-and-predicate-procedure-types
     (let-values ([(type new instance? ref put) (make-struct-type 'classified #f 1 0)])
       (list (struct-constructor-procedure? new) (struct-predicate-procedure? instance?)
             (instance? (new 17))))
     (returned (#t #t #t)))
    (specialized-field-accessors-preserve-kind-and-realm
     (let-values ([(type new instance? ref put) (make-struct-type 'specific-field #f 1 0)])
       (define get (make-struct-field-accessor ref 0 'read "field contract" 'test-realm))
       (list (struct-accessor-procedure? get) (procedure-realm get) (get (new 37))))
     (returned (#t test-realm 37)))
    (specialized-field-accessors-cannot-be-specialized-again
     (let-values ([(type new instance? ref put) (make-struct-type 'specific-field #f 1 0)])
       (make-struct-field-accessor (make-struct-field-accessor ref 0) 0))
     contract)
    (structure-type-procedure-and-authentic-properties
     (let-values ([(type new instance? ref put)
                   (make-struct-type 'applicable #f 1 0 #f (list (cons prop:authentic #t)) #f #f '() #f)]
                  [(proc-type p-new p? p-ref p-put)
                   (make-struct-type 'applicable #f 1 0 #f '() #f 0 '(0))])
       (define instance (p-new (lambda (x) (+ x 2))))
       (list (struct-type-authentic? type) (procedure-struct-type? type) (procedure-struct-type? proc-type)
             (instance 7)))
     (returned (#t #f #t 9)))
    (structure-property-guard-and-inheritance
     (let ()
       (define calls '())
       (define-values (property supports? get)
         (make-struct-type-property 'inherited-guard
                                    (lambda (value info)
                                      (set! calls (cons value calls))
                                      (+ value 1))))
       (define-values (parent new parent? ref put)
         (make-struct-type 'guard-parent #f 0 0 #f (list (cons property 13)) #f))
       (define-values (child new-child child? child-ref child-put)
         (make-struct-type 'guard-child parent 0 0))
       (define instance (new-child))
       (list calls (supports? instance) (get child) (get instance)))
     (returned ((13) #t 14 14)))
    (structure-property-guard-failure-preserves-effects
     (let ()
       (define calls '())
       (define-values (property predicate ref)
         (make-struct-type-property 'reject
                                    (lambda (value info)
                                      (set! calls (list value))
                                      (raise-argument-error 'reject "accepted?" value))))
       (define outcome
         (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
           (make-struct-type 'rejected #f 0 0 #f (list (cons property 'bad)))
           'unreachable))
       (list outcome calls))
     (returned (contract (bad))))
    (structure-property-accessor-forwards-fallback-values
     (let-values ([(property predicate ref) (make-struct-type-property 'fallback)])
       (call-with-values (lambda () (ref 17 (lambda () (values 'first 'second)))) list))
     (returned (first second)))
    (structure-predicate-contract-survives-simplification
     (if (struct-type-authentic? #f) 'true 'false)
     contract)
    (structure-predicate-operand-evaluated-once
     (let ([calls 0])
       (define result (if (prefab-key? (begin (set! calls (add1 calls)) 'point)) 'yes 'no))
       (list result calls))
     (returned (yes 1)))
    (shadowed-structure-predicate-still-checks-value-count
     (let ([prefab-key? (lambda (v) (values v v))]) (let ([result (prefab-key? 'point)]) result))
     arity)))

(define structure-imports
  '((require (only-in racket/base [make-struct-type renamed-make-struct-type]
                      [make-struct-type-property renamed-make-struct-type-property]
                      [make-prefab-struct renamed-make-prefab-struct] [prefab-key? renamed-prefab-key?]
                      [struct-type? renamed-struct-type?]))))

(define structure-module-cases
  '((renamed-structure-primitives
     (let-values ([(type new instance? ref put) (runtime-apply renamed-make-struct-type '(renamed #f 1 0))]
                  [(property predicate accessor) (renamed-make-struct-type-property 'renamed-property)])
       (list (renamed-struct-type? type) (ref (new 43) 0)
             (struct-type-property? property)
             (renamed-prefab-key? (prefab-struct-key (renamed-make-prefab-struct 'renamed-prefab 17)))))
     (returned (#t 43 #t #t)))))

;; structure-cases-for : boolean? -> list?
;;   Include binding renames only in programs with modules.
(define (structure-cases-for module?)
  (append structure-repros structure-context-cases (if module? structure-module-cases '())))

(define structure-library-exports
  '(published-property published-supports? published-property-ref published-type
    make-published-instance published-field-ref published-field-set!))

(define structure-library-definitions
  '((define-values (published-property published-supports? published-property-ref)
      (make-struct-type-property 'published-property (lambda (value type-info) (+ value 1))))
    (define-values (published-type make-published-instance published-instance? published-field-ref published-field-set!)
      (make-struct-type 'published-instance #f 1 0 #f (list (cons published-property 40)) #f))))

(define structure-consumer-check
  '(let* ([get (apply make-struct-field-accessor (list published-field-ref 0))]
          [put (apply make-struct-field-mutator (list published-field-set! 0))]
          [instance (make-published-instance 'original)])
     (put instance 'changed)
     (list (struct-type? published-type) (struct-type-property? published-property)
           (struct-type-property-predicate-procedure? published-supports? published-property)
           (struct-accessor-procedure? get) (published-property-ref instance) (get instance)
           (prefab-struct-key (apply make-prefab-struct (list 'published-pair 'a 'b))))))

(define structure-consumer-expected '(#t #t #t #t 41 changed published-pair))
