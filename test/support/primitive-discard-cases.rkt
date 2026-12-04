#lang racket/base

(provide discard-cases module-discard-cases)

;; Rows contain a label, bootstrap expression and independent expected outcome.
;; The suite supplies runtime-apply and observe-single-result. Parameters keep
;; successful calls nonconstant so folding cannot substitute for deletion.
(define not-discard-cases
  (append
   '((discard-not-prefix (runtime-apply (lambda (x) (not x) 42) (list #f)) (returned 42))
     (discard-not-let (runtime-apply (lambda (x) (let ([unused (not x)]) 42)) (list #t)) (returned 42))
     (discard-not-begin0 (runtime-apply (lambda (x) (begin0 42 (not x))) (list 'truthy)) (returned 42))
     (discard-not-nested (runtime-apply (lambda (x) (not (not x)) 42) (list #f)) (returned 42))
     (discard-not-letrec (runtime-apply (lambda (x) (letrec ([unused (not x)]) 42)) (list #f)) (returned 42))
     (discard-not-initialized
      (runtime-apply (lambda (x) (letrec ([ready x] [unused (not ready)]) 42)) (list #f)) (returned 42))
     (discard-not-body-values (runtime-apply (lambda (x) (not x) (values 1 2)) (list #f)) (returned 1 2))
     (discard-not-body-zero (runtime-apply (lambda (x) (not x) (values)) (list #f)) (returned))
     (discard-not-side-effect
      (let ([events '()])
        (define result (begin (not (begin (set! events (cons 'argument events)) #f))
                              (set! events (cons 'body events)) 42))
        (list result (reverse events))) (returned (42 (argument body))))
     (discard-not-begin0-side-effect
      (let ([events '()])
        (define result (begin0 (begin (set! events (cons 'head events)) 42)
                              (not (begin (set! events (cons 'argument events)) #f))))
        (list result (reverse events))) (returned (42 (head argument))))
     (discard-not-port-output
      (let ([port (open-output-string)])
        (parameterize ([current-output-port port]) (not (display "argument")) (display "-body"))
        ;; The enclosing displayln transcript does not quote nested strings.
        (map char->integer (string->list (get-output-string port))))
      (returned (97 114 103 117 109 101 110 116 45 98 111 100 121)))
     (discard-not-unknown-procedure
      (let ([calls 0])
        (define result (runtime-apply (lambda (f) (not (f)) 42)
                                      (list (lambda () (set! calls (add1 calls)) #f))))
        (list result calls)) (returned (42 1)))
     (discard-not-shadow
      (let ([calls 0])
        (define (not x) (set! calls (add1 calls)) (values x x))
        (define result (begin (not #f) 42))
        (list result calls)) (returned (42 1)))
     (discard-not-shadow-arity
      (runtime-apply (lambda (not) (not #f) 42) (list (lambda () 'bad))) arity)
     (discard-not-shadow-many
      (let ([not (lambda (x) (values x x))]) (let ([unused (not #f)]) 42)) arity)
     (discard-not-shadow-error
      (let ([not (lambda (x) (car '()))]) (not #f) 42) contract)
     (discard-not-read-error (not (vector-ref (vector) 0)) contract)
     (discard-not-exception-order
      (let ([events '()])
        (define result
          (observe-single-result
           (lambda () (not (begin (set! events (cons 'argument events)) (car '())))
                      (set! events (cons 'body events)) 42)))
        (list result (reverse events))) (returned (contract (argument))))
     (discard-not-letrec-effects
      (let ([events '()])
        (define result (letrec ([unused (not (begin (set! events (cons 'initializer events)) #f))])
                         (set! events (cons 'body events)) 42))
        (list result (reverse events))) (returned (42 (initializer body))))
     (discard-not-letrec-forward (letrec ([unused (not later)] [later 7]) 42) contract)
     (discard-not-letrec-self (letrec ([unused (not unused)]) 42) contract)
     (discard-not-recursive-prefix (letrec ([unused (begin (not unused) 1)]) 42) contract)
     (discard-not-letrec-zero-binders
      (runtime-apply (lambda (x) (letrec-values ([() (not x)]) 42)) (list #f)) arity)
     (discard-not-letrec-many-binders
      (runtime-apply (lambda (x) (letrec-values ([(a b) (not x)]) 42)) (list #f)) arity))
   (for*/list ([arguments '(() (#f #t))] [context '(prefix unused-binding unused-recursive-binding)])
     (define call `(not (values ,@arguments)))
     (list (string->symbol (format "discard-not-~a-operand-values-~a" context (length arguments)))
           (case context
             [(prefix) `(begin ,call 42)]
             [(unused-binding) `(let ([unused ,call]) 42)]
             [else `(letrec ([unused ,call]) 42)]) 'arity))
   (for/list ([arguments '(() (#f #t))])
     (list (string->symbol (format "discard-not-call-arity-~a" (length arguments)))
           `(begin (runtime-apply not (list ,@arguments)) 42) 'arity))))

(define module-not-discard-cases
  '((discard-renamed-core (runtime-apply (lambda (x) (renamed-not x) 42) (list #f)) (returned 42))
    (discard-foreign-prefix
     (let ([before discard-provider:calls])
       (define result (begin (discard-provider:not #f) 42))
       (list result (- discard-provider:calls before))) (returned (42 1)))
    (discard-foreign-binding
     (let ([before discard-provider:calls])
       (define result (observe-single-result (lambda () (let ([unused (discard-provider:not #f)]) 42))))
       (list result (- discard-provider:calls before))) (returned (arity 1)))
    (discard-foreign-recursive-binding
     (let ([before discard-provider:calls])
       (define result (observe-single-result (lambda () (letrec ([unused (discard-provider:not #f)]) 42))))
       (list result (- discard-provider:calls before))) (returned (arity 1)))))

;; fixnum-discard-expression : datum? -> datum?
;;   Instantiate the same semantic obligations for the second unrestricted predicate.
;; This also renames lexical shadows, so those calls must retain their own behavior.
(define (fixnum-discard-expression datum)
  (cond
    [(pair? datum) (cons (fixnum-discard-expression (car datum))
                        (fixnum-discard-expression (cdr datum)))]
    [else (case datum
            [(not) 'fixnum?]
            [(renamed-not) 'renamed-fixnum?]
            [(discard-provider:not) 'discard-provider:fixnum?]
            [else datum])]))

;; fixnum-discard-row : list? -> list?
;;   Keep the independent expected effects/errors, since predicate results are unused.
(define (fixnum-discard-row row)
  (list (string->symbol (string-append "fixnum-" (symbol->string (car row))))
        (fixnum-discard-expression (cadr row)) (caddr row)))

(define discard-cases
  (append not-discard-cases (map fixnum-discard-row not-discard-cases)
          '((discard-fixnum-recursive-literal (letrec ([unused (fixnum? 17)]) 42) (returned 42)))
          ;; These arguments straddle the target range or are inexact. Deletion
          ;; must be safe regardless of the host and target classification.
          (for/list ([argument '(536870911 536870912 -536870912 -536870913 1.0 +nan.0)]
                     [index (in-naturals)])
            (list (string->symbol (format "discard-fixnum-boundary-~a" index))
                  `(runtime-apply (lambda (x) (let ([unused (fixnum? x)]) 42)) (list ,argument))
                  '(returned 42)))))

(define module-discard-cases
  (append module-not-discard-cases (map fixnum-discard-row module-not-discard-cases)))
