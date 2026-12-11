#lang racket

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  single-valued-primitive? single-valued-primitive?/legacy
                  reset-ffi-primitives
                  simplify-LFE parse unexpand unparse-all unparse-LFE)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide vector-ref-id)
  (define (vector-ref v i) (values v i))
  (define vector-ref-id #'vector-ref))
(require (submod "." foreign-provider)
         (only-in racket/base [vector-ref renamed-vector-ref]))

;; simplify/in-mode : syntax? symbol? -> datum?
;;   Observe simplified IR with one result-analysis policy and stable source bindings.
(define (simplify/in-mode stx mode)
  (parameterize ([current-primitive-single-result-mode mode])
    (unparse-all (unparse-LFE (simplify-LFE (parse (unexpand (topexpand stx))))))))

(test-case "repro: vector-ref's one result removes a redundant let, preserving the read"
  (define source #'(lambda (v i) (let ([x (vector-ref v i)]) x)))
  (define legacy (simplify/in-mode source 'legacy))
  (define candidate (simplify/in-mode source 'metadata))
  (printf "vector-ref legacy single-result proof: ~s\n" (single-valued-primitive?/legacy 'vector-ref))
  (printf "legacy IR: ~s\nmetadata IR: ~s\n" legacy candidate)
  (check-equal? (and (member 'let-values (flatten legacy)) #t)
                (not (single-valued-primitive?/legacy 'vector-ref)))
  (check-false (member 'let-values (flatten candidate)))
  (check-equal? (count (lambda (item) (eq? item 'vector-ref)) (flatten candidate)) 1))

(test-case "comparison permits only vector-ref's reviewed unknown-to-one refinement"
  (parameterize ([current-primitive-single-result-mode 'compare])
    (check-false (primitive-single-result-ref '(core vector-ref) (lambda () #f)))
    (check-true (primitive-single-result-ref '(core vector-ref) (lambda () #t)))
    (check-exn #rx"result disagreement.*core not"
               (lambda () (primitive-single-result-ref '(core not) (lambda () #f))))
    (check-exn #rx"result disagreement.*core vector-ref"
               (lambda () (primitive-single-result-ref '(core vector-ref) (lambda () #t)
                                                       #:results (hash '(core vector-ref) #f)))))
  (parameterize ([current-primitive-single-result-mode 'metadata])
    (check-true (primitive-single-result-ref '(core vector-ref) (lambda () (error 'legacy "unexpected reflection"))))
    (check-false (primitive-single-result-ref '(core vector-ref) (lambda () (error 'legacy "unexpected fallback"))
                                             #:results (hash '(core vector-ref) #f))))
  (define source #'(lambda (v i) (let ([x (vector-ref v i)]) x)))
  (check-equal? (simplify/in-mode source 'compare) (simplify/in-mode source 'legacy)))

(test-case "renamed vector-ref is adopted while shadows and foreign imports remain unknown"
  (check-true (single-valued-primitive? #'renamed-vector-ref))
  (check-true (single-valued-primitive? (variable #'renamed-vector-ref)))
  (define lexical (let ([vector-ref (lambda (v i) (values v i))]) (quote-syntax vector-ref #:local)))
  (for ([id (list lexical vector-ref-id (datum->syntax #f 'vector-ref))])
    (check-false (single-valued-primitive? id))
    (check-false (single-valued-primitive? (variable id))))
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'vector-ref)])
    (check-false (single-valued-primitive? 'vector-ref))
    (check-false (single-valued-primitive? #'renamed-vector-ref)))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'vector-ref "probe" "foreignRef" '(value value) '(value)))])
        (reset-ffi-primitives)
        (check-false (single-valued-primitive? 'vector-ref))
        (check-false (single-valued-primitive? #'renamed-vector-ref))))
    reset-ffi-primitives)
  (check-true (single-valued-primitive? 'vector-ref)))

(test-case "newly simplified conditionals and identity wrappers keep exactly one vector read"
  (for ([body '((if (vector-ref v i) 'same 'same)
                (if (if (vector-ref v i) #f #f) 1 2)
                (if (if (vector-ref v i) 'a 'b) 1 2)
                (values (vector-ref v i))
                (append (vector-ref v i))
                (list* (vector-ref v i)))])
    (define source (datum->syntax #'vector-ref `(lambda (v i) ,body)))
    (define flat (flatten (simplify/in-mode source 'metadata)))
    (check-equal? (count (lambda (item) (eq? item 'vector-ref)) flat) 1 (~s body))
    (check-false (member (car body) flat) (~s body))))

(test-case "result counts alone cannot remove reads, operand checks or numeric contracts"
  (for ([stx (list #'(lambda (v i) (begin (vector-ref v i) 'done))
                   #'(lambda (v i) (let ([x (vector-ref v i)]) 'done))
                   #'(lambda (v i) (+ (vector-ref v i) 0)))])
    (define flat (flatten (simplify/in-mode stx 'metadata)))
    (check-equal? (count (lambda (item) (eq? item 'vector-ref)) flat) 1 (~s (syntax->datum stx))))
  (check-not-false (member '+ (flatten (simplify/in-mode #'(lambda (v i) (+ (vector-ref v i) 0)) 'metadata))))
  (for ([stx (list #'(lambda (vector-ref) (let ([x (vector-ref #f 0)]) x))
                   #'(lambda (v) (let ([x (vector-ref v (values))]) x))
                   #'(lambda (v) (let ([x (vector-ref v (values 0 0))]) x)))])
    (check-not-false (member 'let-values (flatten (simplify/in-mode stx 'metadata))))))
