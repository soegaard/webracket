#lang racket/base

(provide boolean-parameter-reader-names boolean-parameter-printer-names
         boolean-parameter-other-names boolean-parameter-primitives
         boolean-parameter-single-refinements boolean-parameter-reader-provider-names
         boolean-parameter-core-names boolean-parameter-arity-checks
         boolean-parameter-arguments boolean-parameter-repros boolean-parameter-cases-for
         boolean-parameter-module-imports boolean-parameter-module-cases
         boolean-parameter-library-definition boolean-parameter-consumer-check boolean-parameter-consumer-expected)

(define boolean-parameter-reader-names
  '(read-square-bracket-as-paren read-curly-brace-as-paren
    read-square-bracket-with-tag read-curly-brace-with-tag
    read-accept-reader read-accept-lang read-accept-compiled read-accept-box
    read-accept-bar-quote read-accept-graph read-syntax-accept-graph
    read-accept-dot read-accept-infix-dot read-accept-quasiquote read-cdot
    read-single-flonum read-decimal-as-inexact read-case-sensitive))

(define boolean-parameter-printer-names
  '(print-pair-curly-braces print-mpair-curly-braces print-unreadable print-graph
    print-struct print-box print-vector-length print-hash-table print-boolean-long-form
    print-reader-abbreviations print-as-expression))

(define boolean-parameter-other-names
  '(error-print-source-location load-on-demand-enabled use-user-specific-search-paths))

(define boolean-parameter-primitives
  (append boolean-parameter-printer-names boolean-parameter-reader-names boolean-parameter-other-names))

(define boolean-parameter-single-refinements
  (append boolean-parameter-reader-names '(load-on-demand-enabled use-user-specific-search-paths)))

(define boolean-parameter-reader-provider-names
  '(read-square-bracket-as-paren read-curly-brace-as-paren
    read-square-bracket-with-tag read-curly-brace-with-tag
    read-accept-reader read-accept-lang read-accept-compiled read-accept-box read-accept-graph
    read-syntax-accept-graph read-accept-dot read-accept-infix-dot read-accept-quasiquote
    read-cdot read-single-flonum read-decimal-as-inexact))

;; boolean-parameter-core-names : boolean? -> (listof symbol?)
;;   In ordinary module fixtures, count the parameters owned by the core.
(define (boolean-parameter-core-names ordinary-module?)
  (if ordinary-module?
      (filter (lambda (name) (not (memq name boolean-parameter-reader-provider-names))) boolean-parameter-primitives)
      boolean-parameter-primitives))

;; boolean-parameter-arity-checks : boolean? -> (listof list?)
;;   Expect precisely zero and one argument at each core binding.
(define (boolean-parameter-arity-checks ordinary-module?)
  (map (lambda (_) '(#t #t #f #f #f)) (boolean-parameter-core-names ordinary-module?)))

(define boolean-parameter-arguments
  '(() (#f) (#t) (0) ("") ('on)))

(define boolean-parameter-repros
  '((setter-coerces-truthy-value
     (let ([original (read-case-sensitive)])
       (dynamic-wind
        void
        (lambda () (list (void? (read-case-sensitive 'on)) (read-case-sensitive)))
        (lambda () (read-case-sensitive original))))
     (returned (#t #t)))
    (parameterize-coerces-truthy-value
     (parameterize ([print-as-expression 'on]) (print-as-expression))
     (returned #t))
    (printer-flag-is-a-parameter
     (parameter? print-box)
     (returned #t))))

;; boolean-parameter-cases-for : boolean? -> (listof list?)
;;   Check first-class policy procedures for bindings supplied by the core.
(define (boolean-parameter-cases-for ordinary-module?)
  (append
   boolean-parameter-repros
   `((every-policy-recognizes-first-class-and-scoped-assignments
      (andmap
       (lambda (p)
         (let ([old (p)])
           (and (parameter? p)
                (parameterize ([p #f])
                  (and (eq? (p) #f)
                       (void? (runtime-apply p (list 0)))
                       (eq? (runtime-apply p '()) #t)
                       (void? (p #f))
                       (eq? (p) #f)))
                (eq? (p) old))))
       (list ,@(boolean-parameter-core-names ordinary-module?)))
      (returned #t))
     (parameterize-keeps-evaluation-order-and-restores-after-an-error
      (let ([events '()])
        (parameterize ([print-as-expression #f])
          (list
           (parameterize ([print-as-expression (begin (set! events (cons 'first events)) 0)])
             (let ([inner
                    (parameterize ([print-as-expression (begin (set! events (cons 'second events)) #f)])
                      (print-as-expression))])
               (list inner (print-as-expression))))
           (observe-single-result
            (lambda ()
              (parameterize ([print-as-expression 0])
                (when (print-as-expression) (set! events (cons 'inner events)))
                (car #f))))
           (print-as-expression)
           (reverse events))))
      (returned ((#f #t) contract #f (first second inner))))
     (parameter-setting-is-retained-in-a-single-result-context
      (parameterize ([read-case-sensitive #f])
        (list (void? (let ([result (read-case-sensitive 'on)]) result))
              (let ([result (read-case-sensitive)]) result)))
      (returned (#t #t)))
     (same-named-closure-keeps-the-single-result-check
      (let ([print-box (lambda () (values 'first 'second))])
        (let ([result (print-box)]) result))
      arity))))

(define boolean-parameter-module-imports
  '((require (only-in racket/base [print-box renamed-print-box] [read-case-sensitive renamed-read-case-sensitive]))))

(define boolean-parameter-module-cases
  '((scoped-policy-changes-actual-printing
     (let ([quoted (open-output-string)] [plain (open-output-string)])
       (parameterize ([print-as-expression 0]) (print 'sample quoted))
       (parameterize ([print-as-expression #f]) (print 'sample plain))
       (list (string=? (get-output-string quoted) "'sample")
             (string=? (get-output-string plain) "sample")))
     (returned (#t #t)))
    (core-renames-retain-parameter-identity
     (parameterize ([renamed-print-box 0] [renamed-read-case-sensitive #f])
       (list (eq? renamed-print-box print-box)
             (parameter? renamed-print-box)
             (renamed-print-box)
             (void? (renamed-read-case-sensitive 'on))
             (renamed-read-case-sensitive)))
     (returned (#t #t #t #t #t)))))

(define boolean-parameter-library-definition
  '(define (boolean-parameter-export initial)
     (parameterize ([print-as-expression initial] [read-case-sensitive #f])
       (let ([out (open-output-string)])
         ((port-print-handler out) 'sample out 0)
         (list (string=? (get-output-string out) "'sample")
               (let ([result (read-case-sensitive)]) result)
               (parameter? print-box)
               (void? (print-as-expression #f))
               (print-as-expression))))))

(define boolean-parameter-consumer-check '(boolean-parameter-export 'on))
(define boolean-parameter-consumer-expected '(#t #f #t #t #f))
