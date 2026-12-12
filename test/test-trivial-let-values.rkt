;; Exercise binding arity and evaluation order using bootstrap primitives.

;; observe : (-> any) -> any/c
;;   Distinguish an arity exception from any number of successfully returned values.
(define (observe thunk)
  (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity)])
    (call-with-values thunk (lambda results (cons 'results results)))))

;; contains? : string? string? -> boolean?
;;   Check diagnostics using only bootstrap string primitives.
(define (contains? text part)
  (define n (string-length part))
  (let loop ([i 0])
    (cond
      [(> (+ i n) (string-length text)) #f]
      [(string=? (substring text i (+ i n)) part) #t]
      [else (loop (add1 i))])))

;; arity-details? : (-> any) string? string? -> boolean?
;;   Require the exception type and the expected and received value counts.
(define (arity-details? thunk expected received)
  (with-handlers ([exn:fail:contract:arity?
                   (lambda (e)
                     (define message (exn-message e))
                     (and (contains? message "result arity mismatch")
                          (contains? message expected)
                          (contains? message received)))])
    (call-with-values thunk (lambda results #f))))

;; with-trace : ((symbol? -> void?) -> any) -> list?
;;   Record effects before a result or exception, preserving their order.
(define (with-trace action)
  (define trace '())
  ;; note : symbol? -> void?
  ;;   Record one effect without producing multiple values.
  (define (note tag)
    (set! trace (cons tag trace)))
  (define result (observe (lambda () (action note))))
  (list result (reverse trace)))

;; zero-binder-trace : (-> any) -> list?
;;   Trace a zero-variable clause inside the initializer of a single binding.
(define (zero-binder-trace produce)
  (with-trace
   (lambda (note)
     (let ([x (let-values ([() (begin (note 'rhs) (produce))])
                (add1 6))])
       (note 'body)
       x))))

;; forwarding-trace : boolean? (-> any) -> list?
;;   Trace the retained inner call and the outer body around a forwarding binding.
(define (forwarding-trace selected? produce)
  (with-trace
   (lambda (note)
     ;; call-producer : -> any
     ;;   Record the inner invocation before returning the producer's values.
     (define (call-producer) (note 'call) (produce))
     (if selected?
         (let ([x (let ([v (call-producer)]) (values v))])
           (note 'body)
           x)
         'skipped))))

;; forward-to-two : (-> any) -> list?
;;   Forward one checked result into a two-variable binding.
(define (forward-to-two produce)
  (let-values ([(x y) (let ([v (produce)]) (values v))])
    (list x y)))

;; scoped-five : (symbol? -> void?) (-> any) (-> any) -> any
;;   Trace a checked zero-value clause and a five-value result from the same initializer.
(define (scoped-five note prepare finish)
  (let-values ([(a b c d e)
                (let-values ()
                  (let-values ([() (begin (note 'prepare) (prepare))])
                    (note 'finish)
                    (finish)))])
    (note 'body)
    (values e d c b a)))

;; scoped-forward-to-two : (any/c -> any) -> list?
;;   Forward the checked single result of a nested initializer to two outer targets.
(define (scoped-forward-to-two produce)
  (let-values ([(x y)
                (let ([v (let-values () (let ([t (add1 6)]) (produce t)))])
                  (values v))])
    (list x y)))

;; operand-trace : (-> any) (-> any) (any/c any/c -> any) -> list?
;;   Trace both operands and the final call of a two-value initializer.
(define (operand-trace first second finish)
  (with-trace
   (lambda (note)
     ;; combine : any/c any/c -> any
     ;;   Record when both operands have passed their one-value checks.
     (define (combine x y) (note 'combine) (finish x y))
     (let-values ([(a b) (combine (begin (note 'first) (first))
                                  (begin (note 'second) (second)))])
       (note 'received)
       (values a b)))))

;; handler-trace : boolean? (exn? -> any) -> list?
;;   Trace handler selection and delivery of the protected expression's values.
(define (handler-trace raise? handle)
  (with-trace
   (lambda (note)
     (let-values ([(a b)
                   (with-handlers ([(lambda (_) (note 'reject) #f)
                                    (lambda (_) (note 'wrong-handler) (values 0 0))]
                                   [(lambda (_) (note 'accept) #t)
                                    (lambda (exn) (note 'handle) (handle exn))])
                     (note 'protected)
                     (if raise? (error 'handler-trace "fixture") (values 1 2)))])
       (note 'received)
       (values a b)))))

;; callback-port : (symbol? -> void?) symbol? -> input-port?
;;   Return a port whose close callback captures this call's tag.
(define (callback-port note tag)
  (let ([p (make-input-port tag (lambda (_) eof) #f (lambda () (note tag)))])
    p))

;; named-loop-results : exact-nonnegative-integer? (integer? -> any) -> list?
;;   Return the named loop's two results in reverse order after its final call.
(define (named-loop-results n finish)
  (let-values ([(x y)
                (let loop ([i n] [acc 3])
                  (if (zero? i)
                      (finish acc)
                      (loop (sub1 i) (add1 acc))))])
    (list y x)))

;; nested-counts : (symbol? -> void?) boolean? boolean? -> any
;;   Check five inner values before computing the four values consumed by the body.
(define (nested-counts note inner-ok? outer-ok?)
  (let-values ([(a b c d)
                (let-values ([(a b c d e)
                              (begin (note 'produce)
                                     (if inner-ok? (values 1 2 3 4 5) (values 1 2 3 4)))])
                  (note 'adapt)
                  (if outer-ok? (values e a d c) (values e a)))])
    (note 'body)
    (values a b c d)))

;; sibling-trace : any/c symbol? -> list?
;;   Trace three simultaneous initializers, including a sibling's read of the outer x.
(define (sibling-trace x fail-at)
  (with-trace
   (lambda (note)
     ;; read-outer : any/c -> any/c
     ;;   Record the evaluation of the second initializer's operand.
     (define (read-outer v) (note 'operand) v)
     ;; step : symbol? any/c ... -> any
     ;;   Return the supplied values or introduce an arity mismatch in the selected clause.
     (define (step tag . results)
       (note tag)
       (if (eq? fail-at tag) (values 1 2 3) (apply values results)))
     (let-values ([(x) (step 'first 'inner)]
                  [(a b) (step 'second (read-outer x) 'tag)]
                  [() (step 'third)])
       (note 'body)
       (values x a b)))))

(displayln
 (list
  (list 'many (observe (lambda () (let ([x (values 1 2)]) x))))
  (list 'zero (observe (lambda () (let ([x (values)]) x))))
  (list 'late-many (observe (lambda () (let ([x (values 1 2)]) (if #t x #f)))))
  (list 'late-zero (observe (lambda () (let ([x (values)]) (if #t x #f)))))
  (list 'unknown-many
        (observe (lambda ()
                   (apply (lambda (produce) (let ([x (produce)]) x))
                          (list (lambda () (values 1 2)))))))
  (list 'unknown-zero
        (observe (lambda ()
                   (apply (lambda (produce) (let ([x (produce)]) (if #t x #f)))
                          (list (lambda () (values)))))))
  (list 'unknown-one
        (observe (lambda ()
                   (apply (lambda (produce) (let ([x (produce)]) x))
                          (list (lambda () (values 7)))))))
  (list 'nested-many
        (observe (lambda () (let ([outer (let ([inner (values 1 2)]) inner)]) outer))))
  (list 'nested-zero
        (observe (lambda () (let ([outer (let ([inner (values)]) (if #t inner #f))]) outer))))
  (list 'pure-multiple-values
        (observe (lambda () (let ([x (integer-sqrt/remainder 5)]) x))))
  (list 'wrapped-many
        (observe (lambda () (let ([x (values (values 1 2))]) x))))
  (list 'wrapped-late-many
        (observe (lambda () (let ([x (values (values 1 2))]) (if #t x #f)))))
  (list 'shadowed-car
        (observe (lambda ()
                   (apply (lambda (car) (let ([x (car #f)]) x))
                          (list (lambda (ignored) (values 1 2)))))))
  (list 'shadowed-values
        (observe (lambda ()
                   (apply (lambda (values) (let ([x (values 7)]) (if #t x #f)))
                          (list (lambda (ignored) (values)))))))
  (list 'constant (observe (lambda () (let ([x 7]) x))))
  (list 'variable
        (observe (lambda () (apply (lambda (y) (let ([x y]) x)) '(17)))))
  (list 'primitive
        (observe (lambda () (apply (lambda (y) (let ([x (add1 y)]) (if #t x #f))) '(7)))))
  (list 'false (observe (lambda () (let ([x (values #f)]) x))))
  (list 'empty-list (observe (lambda () (let ([x (values '())]) x))))
  (list 'one-value (observe (lambda () (let ([x (values 42)]) (if #t x #f)))))
  (list 'body-many (observe (lambda () (let ([x 7]) (values x 8)))))
  (list 'body-zero (observe (lambda () (let ([x 7]) (values)))))
  (list 'discarded-many
        (observe (lambda () (begin (let ([x (values 1 2)]) x) 'after))))
  (list 'discarded-zero
        (observe (lambda () (begin (let ([x (values)]) (if #t x #f)) 'after))))
  (list 'effects-many
        (with-trace (lambda (note)
                      (let ([x (begin (note 'rhs) (values 1 2))]) x)
                      (note 'after)
                      'done)))
  (list 'effects-late-zero
        (with-trace (lambda (note)
                      (let ([x (begin (note 'rhs) (values))]) (if #t x #f))
                      (note 'after)
                      'done)))
  (list 'effects-body-blocked
        (with-trace (lambda (note)
                      (let ([x (begin (note 'rhs) (values 1 2))])
                        (note 'body)
                        x))))
  (list 'effects-one
        (with-trace (lambda (note)
                      (let ([x (begin (note 'rhs) 7)])
                        (note 'body)
                        x))))
  (list 'effects-begin0
        (with-trace (lambda (note)
                      (let ([x (begin0 (values) (note 'tail))]) x))))
  (list 'parallel-effects
        (with-trace (lambda (note)
                      (let-values ([(x) (begin (note 'first) (values 1 2))]
                                   [(y) (+ (begin (note 'second) 2) 3)])
                        (list x y)))))
  (list 'parallel-scope
        (let ([x 'outer])
          (let-values ([(x) 'inner] [(y) x]) (list x y))))
  (list 'parallel-values
        (observe (lambda ()
                   (let-values ([() (values)] [(x y) (values 1 2)])
                     (values y x)))))
  (list 'empty-group-many
        (observe (lambda () (let ([x (let-values () (values 1 2))]) x))))
  (list 'zero-binder-zero (zero-binder-trace (lambda () (values))))
  (list 'zero-binder-one  (zero-binder-trace (lambda () 1)))
  (list 'zero-binder-many (zero-binder-trace (lambda () (values 1 2))))
  (list 'forward-shadow
        (let ([v 'outer] [seed 'inner])
          (let ([x (let ([v seed]) (values v))]) (list x v))))
  (list 'forward-different-variable
        (let ([left 'left] [right 'right])
          (let ([x (let ([v left]) right)]) x)))
  (list 'forward-shadowed-values
        (let ([values (lambda (v) (list 'called v))] [seed 7])
          (let ([x (let ([v seed]) (values v))]) x)))
  (list 'forward-skipped (forwarding-trace #f (lambda () 7)))
  (list 'forward-once (forwarding-trace #t (lambda () 7)))
  (list 'forward-fails-before-body (forwarding-trace #t (lambda () (values))))
  (list 'forward-inner-count
        (arity-details? (lambda () (forward-to-two (lambda () (values 1 2))))
                        "expected: 1" "received: 2"))
  (list 'forward-outer-count
        (arity-details? (lambda () (forward-to-two (lambda () 7)))
                        "expected: 2" "received: 1"))
  (list 'forward-outer-zero
        (arity-details? (lambda () (let ([seed 7])
                                     (let-values ([() (let ([v seed]) v)]) 'body)))
                        "expected: 0" "received: 1"))
  (list 'scoped-five
        (with-trace (lambda (note)
                      (scoped-five note (lambda () (values)) (lambda () (values 1 2 3 4 5))))))
  (list 'scoped-zero-clause
        (with-trace (lambda (note)
                      (arity-details? (lambda () (scoped-five note (lambda () 7) (lambda () 8)))
                                      "expected: 0" "received: 1"))))
  (list 'scoped-five-mismatch
        (with-trace (lambda (note)
                      (arity-details?
                       (lambda () (scoped-five note (lambda () (values)) (lambda () (values 1 2))))
                       "expected: 5" "received: 2"))))
  (list 'scoped-forward-inner-count
        (arity-details? (lambda () (scoped-forward-to-two (lambda (t) (values t t))))
                        "expected: 1" "received: 2"))
  (list 'scoped-forward-outer-count
        (arity-details? (lambda () (scoped-forward-to-two (lambda (t) t)))
                        "expected: 2" "received: 1"))
  (list 'operands-in-order (operand-trace (lambda () 3) (lambda () 7) values))
  (list 'first-operand-many (operand-trace (lambda () (values 3 4)) (lambda () 7) values))
  (list 'second-operand-zero (operand-trace (lambda () 3) (lambda () (values)) values))
  (list 'operand-result-count (operand-trace (lambda () 3) (lambda () 7) +))
  (list 'protected-result (handler-trace #f (lambda (_) (values 8 9))))
  (list 'handler-result (handler-trace #t (lambda (_) (values 8 9))))
  (list 'handler-result-count (handler-trace #t (lambda (_) 8)))
  (list 'escaping-callbacks
        (with-trace
         (lambda (note)
           (define first (callback-port note 'first))
           (define second (callback-port note 'second))
           (note 'returned)
           (close-input-port second)
           (close-input-port first)
           'done)))
  (list 'named-loop-tail
        (named-loop-results 25000 (lambda (acc) (values acc 'finished))))
  (list 'named-loop-zero
        (arity-details? (lambda () (named-loop-results 2 (lambda (_) (values))))
                        "expected: 2" "received: 0"))
  (list 'named-loop-one
        (arity-details? (lambda () (named-loop-results 2 values))
                        "expected: 2" "received: 1"))
  (list 'nested-five-to-four (with-trace (lambda (note) (nested-counts note #t #t))))
  (list 'nested-inner-mismatch
        (with-trace (lambda (note)
                      (arity-details? (lambda () (nested-counts note #f #t))
                                      "expected: 5" "received: 4"))))
  (list 'nested-outer-mismatch
        (with-trace (lambda (note)
                      (arity-details? (lambda () (nested-counts note #t #f))
                                      "expected: 4" "received: 2"))))
  (list 'scoped-sibling-order (sibling-trace 'outer 'none))
  (list 'scoped-first-mismatch (sibling-trace 'outer 'first))
  (list 'scoped-second-mismatch (sibling-trace 'outer 'second))
  (list 'scoped-third-mismatch (sibling-trace 'outer 'third))
  (list 'callback-result-count
        (arity-details?
         (lambda () (let ([x (splitf-at '(1 2 3) (lambda (i) (< i 2)))]) x))
         "expected: 1" "received: 2"))
  (list 'many-count
        (arity-details? (lambda () (let ([x (values 1 2)]) x)) "expected: 1" "received: 2"))
  (list 'zero-count
        (arity-details? (lambda () (let ([x (values)]) x)) "expected: 1" "received: 0"))))
