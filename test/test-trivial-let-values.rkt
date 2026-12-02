;; Both repros use only bootstrap primitives, in a multiple-value context.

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

;; arity-details? : (-> any) string? -> boolean?
;;   Require the exception type and the expected and received value counts.
(define (arity-details? thunk received)
  (with-handlers ([exn:fail:contract:arity?
                   (lambda (e)
                     (define message (exn-message e))
                     (and (contains? message "result arity mismatch")
                          (contains? message "expected: 1")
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
  (list 'many-count
        (arity-details? (lambda () (let ([x (values 1 2)]) x)) "received: 2"))
  (list 'zero-count
        (arity-details? (lambda () (let ([x (values)]) x)) "received: 0"))))
