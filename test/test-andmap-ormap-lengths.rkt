;; Both audit repros use only bootstrap primitives.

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

;; with-trace : ((any/c any/c -> any/c) -> any) -> list?
;;   Record argument and predicate effects in their original order.
(define (with-trace action)
  (define trace '())
  ;; mark : any/c any/c -> any/c
  ;;   Record one effect and return the supplied value.
  (define (mark tag value)
    (set! trace (cons tag trace))
    value)
  (define outcome (observe (lambda () (action mark))))
  (list outcome (reverse trace)))

;; contains? : string? string? -> boolean?
;;   Check diagnostic fragments using only bootstrap string primitives.
(define (contains? text fragment)
  (define n (string-length fragment))
  (let loop ([i 0])
    (and (<= (+ i n) (string-length text))
         (or (string=? (substring text i (+ i n)) fragment)
             (loop (add1 i))))))

;; contract-message-has? : (-> any) (listof string?) -> boolean?
;;   Require a non-arity contract error containing all diagnostic fragments.
(define (contract-message-has? thunk fragments)
  (with-handlers ([exn:fail:contract:arity? (lambda (e) #f)]
                  [exn:fail:contract?
                   (lambda (e)
                     (let loop ([fragments fragments])
                       (or (null? fragments)
                           (and (contains? (exn-message e) (car fragments))
                                (loop (cdr fragments))))))])
    (thunk)
    #f))

(displayln
 (list
  (list 'andmap-lengths (observe (lambda () (andmap + '() '(1)))))
  (list 'ormap-lengths (observe (lambda () (ormap + '() '(1)))))
  (result andmap-reversed (andmap + '(1) '()))
  (result ormap-reversed (ormap + '(1) '()))
  (result andmap-short-first (andmap + '(1) '(2 3)))
  (result ormap-short-first (ormap + '(1) '(2 3)))
  (result andmap-short-second (andmap + '(1 2) '(3)))
  (result ormap-short-second (ormap + '(1 2) '(3)))
  (result andmap-short-third (andmap + '(1 2) '(3 4) '(5)))
  (result ormap-short-third (ormap + '(1 2) '(3 4) '(5)))
  (result andmap-short-middle (andmap + '(1 2) '(3) '(4 5)))
  (result ormap-short-middle (ormap + '(1 2) '(3) '(4 5)))
  (result andmap-empty-prefix (andmap + '() '() '(1)))
  (result ormap-empty-prefix (ormap + '() '() '(1)))
  (result andmap-improper (andmap (lambda (x) #f) '(1 . 2)))
  (result ormap-improper (ormap (lambda (x) #t) '(1 . 2)))
  (result andmap-improper-later (andmap + '(1) '(2 . 3)))
  (result ormap-improper-later (ormap + '(1) '(2 . 3)))
  (result andmap-nonlist (andmap + '() 17))
  (result ormap-nonlist (ormap + '() 17))
  (result andmap-nonprocedure (andmap 17 '() '(1)))
  (result ormap-nonprocedure (ormap '() '() '(1)))
  (result andmap-long-mismatch (andmap + (build-list 128 values) (build-list 127 values)))
  (result ormap-long-mismatch (ormap + (build-list 128 values) (build-list 127 values)))
  (result andmap-zero-values (andmap + (values) '(1)))
  (result ormap-multiple-values (ormap + '(1) (values '(2) '(3))))
  (result andmap-empty (andmap values '()))
  (result ormap-empty (ormap values '()))
  (result andmap-all-empty (andmap + '() '() '()))
  (result ormap-all-empty (ormap + '() '() '()))
  (result andmap-single (andmap values '(1 2 3)))
  (result ormap-single (ormap values '(#f #f ok)))
  (result andmap-one-element (andmap + '(3) '(4)))
  (result ormap-one-element (ormap + '(3) '(4)))
  (result andmap-equal (andmap + '(1 2) '(3 4)))
  (result ormap-equal (ormap + '(1 2) '(3 4)))
  (result andmap-false (andmap (lambda (a b) #f) '(1 2) '(3 4)))
  (result ormap-false (ormap (lambda (a b) #f) '(1 2) '(3 4)))
  (result andmap-three (andmap + '(1 2) '(3 4) '(5 6)))
  (result ormap-three (ormap + '(1 2) '(3 4) '(5 6)))
  (result andmap-long (andmap values (build-list 128 values)))
  (result ormap-long (ormap (lambda (x) (and (= x 127) x)) (build-list 128 values)))
  (list 'andmap-mismatch-no-calls
        (with-trace (lambda (mark)
                      (andmap (lambda (a b) (mark 'predicate #f)) '(1) '(2 3)))))
  (list 'ormap-mismatch-no-calls
        (with-trace (lambda (mark)
                      (ormap (lambda (a b) (mark 'predicate #t)) '(1) '(2 3)))))
  (list 'andmap-improper-no-calls
        (with-trace (lambda (mark)
                      (andmap (lambda (x) (mark 'predicate #f)) '(1 . 2)))))
  (list 'ormap-improper-no-calls
        (with-trace (lambda (mark)
                      (ormap (lambda (x) (mark 'predicate #t)) '(1 . 2)))))
  (list 'argument-order
        (with-trace (lambda (mark)
                      (andmap (mark 'procedure +) (mark 'first '(1)) (mark 'second '(2 3)))
                      (mark 'after 'done))))
  (list 'argument-error
        (with-trace (lambda (mark)
                      (ormap (mark 'procedure +)
                             (begin (mark 'first 1) (car #f))
                             (mark 'second '(2))))))
  (list 'andmap-call-order
        (with-trace (lambda (mark)
                      (andmap (lambda (a b) (mark (list a b) (+ a b))) '(1 2) '(3 4)))))
  (list 'andmap-short-circuit
        (with-trace (lambda (mark)
                      (andmap (lambda (a b) (mark (list a b) #f)) '(1 2) '(3 4)))))
  (list 'ormap-short-circuit
        (with-trace (lambda (mark)
                      (ormap (lambda (a b) (mark (list a b) 'yes)) '(1 2) '(3 4)))))
  (list 'ormap-call-order
        (with-trace (lambda (mark)
                      (ormap (lambda (a b) (mark (list a b) #f)) '(1 2) '(3 4)))))
  (list 'empty-no-calls
        (with-trace (lambda (mark)
                      (list (andmap (lambda (a b) (mark 'andmap #t)) '() '())
                            (ormap (lambda (a b) (mark 'ormap #t)) '() '())))))
  (list 'andmap-message
        (contract-message-has? (lambda () (andmap + '() '(1)))
                               '("andmap:" "all lists must have same size"
                                 "first list length: 0" "other list length: 1" "procedure:")))
  (list 'ormap-message
        (contract-message-has? (lambda () (ormap + '(1 2) '(3)))
                               '("ormap:" "all lists must have same size"
                                 "first list length: 2" "other list length: 1" "procedure:")))
  (list 'procedure-error-first
        (contract-message-has? (lambda () (andmap 17 '() '(1)))
                               '("andmap:" "procedure?")))
  (list 'improper-error-first
        (contract-message-has? (lambda () (ormap + '() '(1 . 2)))
                               '("ormap:" "list?")))))
