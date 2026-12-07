#lang racket/base

(provide list-call-primitives list-call-result-refinements list-call-fold-examples
         append-result-repro member-result-repro list-call-cases module-list-call-cases
         list-call-arity-checks)

(define searches '(member memq memv assoc assq assv))
(define removals '(remove remq remv))
(define list-call-primitives (cons 'append (append searches removals)))
(define list-call-result-refinements '(append member assoc assq assv remove remq remv))

;; Acceptance at argument counts 0, 1, 2, 3, and 6.
(define list-call-arity-checks
  (for/list ([name (in-list list-call-primitives)])
    (case name
      [(append) '(#t #t #t #t #t)]
      [(member assoc remove) '(#f #f #t #t #f)]
      [else '(#f #f #t #f #f)])))

;; The third element is the simplified body of (lambda (x) call).
(define list-call-fold-examples
  (append '((list (list) '())
            (append (append) '())
            (append (append x) x)
            (list* (list* x) x))
          (for/list ([name (in-list searches)])
            (list name `(,name x '()) '(begin x '() '#f)))
          (for/list ([name (in-list removals)])
            (list name `(,name x '()) '(begin x '() '())))))

(define append-result-repro
  '(lambda (xs) (let ([result (append xs '(end))]) result)))
(define member-result-repro
  '(lambda (needle xs) (let ([result (member needle xs)]) result)))

;; These cases use real operand contexts as well as result-count observations.
(define list-call-cases
  (append
   `((append-trivial-let (,append-result-repro '(start)) (returned (start end)))
     (member-trivial-let (,member-result-repro 'b '(a b c)) (returned (b c)))
     (zero-constructor-results (list (list) (append)) (returned (() ())))
     (unary-list-identity
      (let ([tail (cons 'head 'tail)] [events '()])
        (define a (append (begin (set! events (cons 'append events)) tail)))
        (define b (list* (begin (set! events (cons 'list* events)) tail)))
        (list (eq? a tail) (eq? b tail) (reverse events)))
      (returned (#t #t (append list*))))
     (append-shares-final-tail
      (let ([tail (box 7)])
        (eq? (cdr (append '(head) tail)) tail))
      (returned #t))
     (append-preserves-prefix-check
      (let ([r (append 'not-a-list '(tail))]) r)
      contract)
     (append-zero-argument-values ((lambda (produce) (append (produce))) (lambda () (values))) arity)
     (list*-multiple-argument-values ((lambda (produce) (list* (produce))) (lambda () (values 1 2))) arity)
     (member-multiple-argument-values ((lambda (produce) (member (produce) '())) (lambda () (values 1 2))) arity)
     (remove-zero-argument-values ((lambda (produce) (remove (produce) '())) (lambda () (values))) arity)
     (member-shadow-result-count
      (let ([member (lambda (x xs) (values x xs))])
        (let ([result (member 'needle '())]) result))
      arity)
     (append-shadow-result-count
      (let ([append (lambda (x) (values x x))])
        (let ([result (append 'tail)]) result))
      arity)
     (member-comparator-effects
      (let ([events '()])
        (define result
          (let ([r (member 'b '(a b c) (lambda (needle x)
                     (set! events (cons x events)) (eq? needle x)))])
            r))
        (list result (reverse events)))
      (returned ((b c) (a b))))
     (assoc-malformed-entry (let ([r (assoc 'needle '(bad))]) r) contract)
     (remove-comparator-exception
      (let ([r (remove 'needle '(a b) (lambda (needle x) (error 'comparison "probe")))])
        r)
      failure))
   (for/list ([name (in-list (append searches removals))])
     (define expected (if (memq name searches) #f '()))
     (list (string->symbol (format "~a-empty-evaluation" name))
           `(let ([count 0])
               (define r (,name (begin (set! count (add1 count)) 'needle) '()))
               (list r count))
           `(returned (,expected 1))))
   (for*/list ([name '(member assoc remove)]
               [comparator '(17 (lambda (only) #t))])
     (list (string->symbol
            (format "~a-empty-invalid-~a" name (if (number? comparator) 'comparator 'arity)))
           `(let ([r (,name 'needle '() ,comparator)]) r)
           'contract))))

(define module-list-call-cases
  (append
   '((renamed-append (let ([r (renamed-append '(first) '(last))]) r) (returned (first last)))
     (renamed-member (let ([r (renamed-member 'b '(a b c))]) r) (returned (b c)))
     (provider-member-valid-comparator
      (list (provider-member 'b '() eq?) (provider-member 'b '(a b c) eq?))
      (returned (#f (b c))))
     (provider-assoc-valid-comparator
      (list (provider-assoc 'b '() eq?) (provider-assoc 'b '((a . 1) (b . 2)) eq?))
      (returned (#f (b . 2))))
     (provider-remove-valid-comparator
      (list (provider-remove 'b '() eq?) (provider-remove 'b '(a b c) eq?))
      (returned (() (a c)))))
   (for*/list ([name '(provider-member provider-assoc provider-remove)]
               [comparator '(17 (lambda (only) #t))])
     (list (string->symbol
            (format "~a-empty-invalid-~a" name (if (number? comparator) 'comparator 'arity)))
           `(,name 'needle '() ,comparator)
           'contract))))
