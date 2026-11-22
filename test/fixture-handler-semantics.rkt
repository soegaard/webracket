#lang racket/base

(require (only-in racket/base [with-handlers guarded]))

;; User bindings with the helper/primitive spellings must keep their identities.
(define (call-handled-body value) value)
(define (select-handler/no-breaks value) value)
(define (catch* value) value)
(displayln (list (call-handled-body 'user-call) (select-handler/no-breaks 'user-select) (catch* 'user-catch)))

(define-syntax-rule (exercise handle)
  (begin
    (displayln (handle ([exn? (lambda (_) 'unexpected)]) 'normal))
    (displayln (handle ([exn:fail? (lambda (_) 'caught)]) (error 'probe "expected")))
    (displayln (handle ([(lambda (_) #f) (lambda (_) 'wrong)]
                        [(lambda (_) 'yes) (lambda (_) 'first)]
                        [(lambda (_) #t) (lambda (_) 'wrong)]) (raise 'boom)))
    (displayln (handle ([symbol? (lambda (value) (list 'outer value))])
                 (handle ([exn? (lambda (_) 'wrong)]) (raise 'unmatched))))
    (displayln (handle ([symbol? (lambda (value) (list 'predicate value))])
                 (handle ([(lambda (_) (raise 'predicate-error)) (lambda (_) 'wrong)]) (raise 'original))))
    (displayln (handle ([symbol? (lambda (value) (list 'handler value))])
                 (handle ([symbol? (lambda (_) (raise 'handler-error))]) (raise 'original))))
    (displayln (call-with-values (lambda () (handle ([symbol? values]) (values))) list))
    (displayln (call-with-values (lambda () (handle ([symbol? values]) (values 1 2))) list))
    (displayln (call-with-values
                (lambda () (handle ([symbol? (lambda (_) (values))]) (raise 'boom))) list))
    (displayln (call-with-values
                (lambda () (handle ([symbol? (lambda (_) (values 3 4))]) (raise 'boom))) list))
    (displayln (call-with-values (lambda () (handle () (values 5 6))) list))
    (displayln
     (let ([log '()])
       (define (note value result) (set! log (cons value log)) result)
       (define result
         (handle ([(note 'p1 (lambda (_) (note 'test1 #f))) (note 'h1 (lambda (_) 'wrong))]
                  [(note 'p2 (lambda (_) (note 'test2 #t))) (note 'h2 (lambda (_) (note 'handled 'ok)))])
           (note 'body #f) (raise 'boom)))
       (list result (reverse log))))))

(exercise guarded)
(exercise with-handlers*)
