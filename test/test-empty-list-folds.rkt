;; The three audit repros use only bootstrap primitives.

;; observe : (-> any) -> any/c
;;   Distinguish contract errors from successfully returned values.
(define (observe thunk)
  (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity)]
                  [exn:fail:contract? (lambda (e) 'contract)])
    (call-with-values thunk (lambda results (cons 'results results)))))

;; result : syntax -> syntax
;;   Observe one inline expression while leaving calls visible to the simplifier.
(define-syntax-rule (result label expression)
  (list 'label (observe (lambda () expression))))

;; with-trace : ((symbol? any/c -> any/c) -> any) -> list?
;;   Record operand and predicate effects in their original order.
(define (with-trace action)
  (define trace '())
  ;; mark : symbol? any/c -> any/c
  ;;   Record one effect and return the supplied value.
  (define (mark tag value)
    (set! trace (cons tag trace))
    value)
  (define outcome (observe (lambda () (action mark))))
  (list outcome (reverse trace)))

;; contract-from? : (-> any) string? -> boolean?
;;   Require a non-arity contract error naming the original operation.
(define (contract-from? thunk prefix)
  (with-handlers ([exn:fail:contract:arity? (lambda (e) #f)]
                  [exn:fail:contract?
                   (lambda (e)
                     (define message (exn-message e))
                     (and (>= (string-length message) (string-length prefix))
                          (string=? (substring message 0 (string-length prefix)) prefix)))])
    (thunk)
    #f))

(displayln
 (list
  (list 'andmap-procedure (observe (lambda () (andmap 17 '()))))
  (list 'memf-procedure (observe (lambda () (memf 17 '()))))
  (list 'andmap-empty-procedure (observe (lambda () (andmap '() '(#t)))))
  (result ormap-procedure (ormap 17 '()))
  (result ormap-empty-procedure (ormap '() '(#t)))
  (result assf-procedure (assf 17 '()))
  (result findf-procedure (findf 17 '()))
  (result remf-procedure (remf 17 '()))
  (result filter-procedure (filter 17 '()))
  (result memf-empty-procedure (memf '() '()))
  (result assf-empty-procedure (assf '() '()))
  (result findf-empty-procedure (findf '() '()))
  (result remf-empty-procedure (remf '() '()))
  (result filter-empty-procedure (filter '() '()))
  (result memf-predicate-arity (memf (lambda () #t) '()))
  (result assf-predicate-arity (assf (lambda () #t) '()))
  (result findf-predicate-arity (findf (lambda () #t) '()))
  (result remf-predicate-arity (remf (lambda () #t) '()))
  (result filter-predicate-arity (filter (lambda () #t) '()))
  (result andmap-invalid-list (andmap + '() 17))
  (result ormap-invalid-list (ormap + '() 17))
  (result discarded-andmap (begin (andmap 17 '()) 'after))
  (result unused-memf (let ([unused (memf 17 '())]) 'after))
  (result zero-value-procedure (andmap (values) '()))
  (result multiple-value-procedure (memf (values values values) '()))
  (result zero-value-list (filter values (values)))
  (result multiple-value-list (ormap values '() (values '() '())))
  (list 'empty-memf
        (with-trace (lambda (mark) (memf (lambda (x) (mark 'predicate #t)) '()))))
  (list 'empty-assf
        (with-trace (lambda (mark) (assf (lambda (x) (mark 'predicate #t)) '()))))
  (list 'empty-findf
        (with-trace (lambda (mark) (findf (lambda (x) (mark 'predicate #t)) '()))))
  (list 'empty-remf
        (with-trace (lambda (mark) (remf (lambda (x) (mark 'predicate #t)) '()))))
  (list 'empty-filter
        (with-trace (lambda (mark) (filter (lambda (x) (mark 'predicate #t)) '()))))
  (list 'empty-andmap
        (with-trace (lambda (mark) (andmap (lambda (x) (mark 'predicate #t)) '()))))
  (list 'empty-ormap
        (with-trace (lambda (mark) (ormap (lambda (x) (mark 'predicate #t)) '()))))
  (list 'empty-andmap-lists
        (with-trace (lambda (mark) (andmap (lambda (x y) (mark 'predicate #t)) '() '()))))
  (list 'empty-ormap-lists
        (with-trace (lambda (mark) (ormap (lambda (x y) (mark 'predicate #t)) '() '()))))
  (result nonempty-memf (memf odd? '(2 3 4)))
  (result nonempty-assf (assf odd? '((2 . a) (3 . b))))
  (result nonempty-findf (findf odd? '(2 3 4)))
  (result nonempty-remf (remf odd? '(2 3 4 5)))
  (result nonempty-filter (filter odd? '(1 2 3 4)))
  (result nonempty-andmap (andmap values '(1 2 3)))
  (result nonempty-ormap (ormap values '(#f #f ok)))
  (result variadic-predicate (memf values '()))
  (result case-lambda-predicate (filter (case-lambda [() #f] [(x) #t]) '()))
  (list 'effects-invalid-procedure
        (with-trace (lambda (mark)
                      (andmap (mark 'procedure 17) '() (mark 'list '()))
                      (mark 'after 'done))))
  (list 'effects-valid
        (with-trace (lambda (mark)
                      (define answer
                        (andmap (mark 'procedure (lambda (x y) (mark 'predicate #t)))
                                (mark 'first-list '())
                                (mark 'second-list '())))
                      (mark 'after answer))))
  (list 'effects-argument-error
        (with-trace (lambda (mark)
                      (memf (begin (mark 'procedure 17) (car #f)) (mark 'list '())))))
  (list 'effects-argument-values
        (with-trace (lambda (mark)
                      (andmap (begin (mark 'procedure 17) (values)) (mark 'list '())))))
  (list 'effects-wrong-arity
        (with-trace (lambda (mark)
                      (filter (mark 'procedure (lambda () #t)) (mark 'list '()))
                      (mark 'after 'done))))
  (list 'effects-short-circuit
        (with-trace (lambda (mark)
                      (andmap (lambda (x) (mark 'predicate x)) '(#t #f #t)))))
  (result shadowed-andmap
          (apply (lambda (andmap) (andmap '() '(#t)))
                 (list (lambda (p xs) (list 'shadowed p xs)))))
  (result shadowed-memf
          (apply (lambda (memf) (memf 17 '()))
                 (list (lambda (p xs) (list 'shadowed p xs)))))
  (list 'safe-member-effects
        (with-trace (lambda (mark) (memq (begin (mark 'argument 17) 17) '()))))
  (list 'safe-remove-effects
        (with-trace (lambda (mark) (remq (begin (mark 'argument 17) 17) '()))))
  (list 'andmap-origin (contract-from? (lambda () (andmap 17 '())) "andmap:"))
  (list 'memf-origin (contract-from? (lambda () (memf 17 '())) "memf:"))
  (list 'filter-origin (contract-from? (lambda () (filter (lambda () #t) '())) "filter:"))))
