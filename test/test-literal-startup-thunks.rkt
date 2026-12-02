#lang racket

;; A quoted list must not require compiling and calling one wrapper per pair
;; during startup. Check actual generated code, without fixed generated names
;; or machine-dependent timing assertions.
(require rackunit
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" comp)
         "../pkgs/webracket-lib/compiler/private/parameters.rkt")

;; count-forms : (datum? -> boolean?) datum? -> natural?
;;   Count matching folded instructions in a generated module or function.
(define (count-forms predicate form)
  (+ (if (predicate form) 1 0)
     (if (pair? form)
         (+ (count-forms predicate (car form)) (count-forms predicate (cdr form)))
         0)))

;; pair-call? : datum? -> boolean?
;;   Identify the pair constructor without relying on generated labels.
(define (pair-call? form)
  (match form [`(call $cons ,_ ,_) #t] [_ #f]))

(for* ([size '(8 512)] [allocations? '(#f #t)] [procedures? '(#f #t)])
  (test-case (format "~a quoted pairs; allocations ~a; procedures ~a" size allocations? procedures?)
    (define module
      (parameterize ([current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f]
                     [current-debug-allocations? allocations?]
                     [current-debug-procedures? procedures?])
        (comp (datum->syntax #f `(quote ,(build-list size values))))))
    (define functions
      (filter (lambda (form) (and (pair? form) (eq? (car form) 'func))) (cdr module)))
    (define wrappers
      (for/seteq ([form (in-list functions)]
                  #:when (match (last form) [`(return_call $cons ,_ ,_) #t] [_ #f]))
        (second form)))
    (define initializers
      (filter (lambda (form) (regexp-match? #rx"^\\$entry-initialize[0-9]+$" (~a (second form)))) functions))
    (check-equal? (set-count wrappers) size "original wrappers retain their exports and debug identities")
    (check-equal? (count-forms pair-call? initializers) size "construct pairs directly during startup")
    (check-equal?
     (count-forms (lambda (form)
                    (match form [`(call ,callee ,_ ...) (set-member? wrappers callee)] [_ #f]))
                  initializers)
     0 "literal initialization must not call the retained wrappers")
    (for ([initializer (in-list initializers)])
      (check-true (<= (count-forms pair-call? initializer) 128) "bounded initializer batches"))
    (when (= size 512) (check-true (>= (length initializers) 4)))
    (check-equal?
     (count-forms (lambda (form) (equal? form '(call $debug-invoke-tick))) initializers)
     (if procedures? size 0) "retain each original procedure event")
    (check-equal?
     (count-forms (lambda (form) (equal? form '(call $debug-allocation-tick (i32.const 5)))) initializers)
     (if allocations? size 0) "retain each logical argument-allocation event")))

(test-case "literal-like user binding names do not authorize bypasses"
  (define module
    (parameterize ([current-enable-simplify? #f] [current-frontend-cache-enabled? #f]
                   [current-debug-allocations? #f] [current-debug-procedures? #f])
      (comp #'(begin (define _quote0 (cons 'user 'pair)) '(literal tail)))))
  (define initializers
    (filter (lambda (form)
              (match form
                [`(func ,name ,_ ...) (regexp-match? #rx"^\\$entry-initialize[0-9]+$" (~a name))]
                [_ #f]))
            (cdr module)))
  (check-equal? (count-forms pair-call? initializers) 2)
  (define wrappers
    (for/seteq ([form (in-list (cdr module))]
                #:when (match form [`(func ,_ ,_ ... (return_call $cons ,_ ,_)) #t] [_ #f]))
      (second form)))
  (check-equal? (set-count wrappers) 3)
  (check-equal?
   (count-forms (lambda (form)
                  (match form [`(call ,callee ,_ ...) (set-member? wrappers callee)] [_ #f]))
                initializers)
   1))
