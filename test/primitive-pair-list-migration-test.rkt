#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require racket/list racket/match rackunit
         "support/primitive-pair-list-cases.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-debug-allocations? current-debug-procedures? current-ffi-foreigns)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
                  current-primitive-arity-mode)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
                  current-primitive-single-result-mode)
         "../pkgs/webracket-lib/compiler/private/primitive-list-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  parse unexpand simplify-LFE unparse-all unparse-LFE
                  primitive-arity single-valued-primitive? list-constructor-predicate/legacy
                  reset-ffi-primitives)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define pair-list-predicates '(pair? null? empty? list?))

(define proof-contexts
  (append
   (for*/list ([predicate (in-list pair-list-predicates)]
               [constructor '((cons x '()) (cons x 7) (cons x tail)
                              (list) (list x) (list x tail)
                              (list*) (list* x) (list* x '()) (list* x 7) (list* x tail))])
     `(lambda (x tail) (,predicate ,constructor)))
   (list unary-list*-repro multi-list*-repro known-improper-tail-repro
         unknown-tail-repro dotted-cdr-repro dotted-rest-repro)
   '((lambda (x) (list? (cons x (list* x (list x)))))
     (lambda (x) (list? (list* x (cons x 7))))
     (lambda (x tail) (list? (cons x (list* tail))))
     (lambda (x) (rest (list* x (list 7 9))))
     (lambda (x) (rest (list x)))
     (lambda (x) (list? (cons x (values))))
     (lambda (x) (pair? (list* x (values 7 9))))
     (lambda (f) (null? (list (f))))
     (lambda (f) (rest (cons (f) '())))
     (lambda (x) (let ([cons (lambda (a d) 'foreign)]) (pair? (cons x 7))))
     (lambda (x) (let ([pair? (lambda (v) 'foreign)]) (pair? (cons x 7))))
     (lambda (f) (car (cons 7 (f))))
     (lambda (f) (list-ref (list 1 (f) 3) 2))
     (lambda (f) (list-ref (list* (f) 7) 1)))
   (for/list ([entry (in-list pair-list-arities)])
     (define name (car entry))
     (define args (if (equal? (cdr entry) 1) '(a) '(a b)))
     `(lambda ,args (let ([x (,name ,@args)]) x)))))

;; simplify : datum? [positive-integer?] -> datum?
;;   Capture printable IR after one or two passes through the simplifier.
;; The pass count defaults to one.
(define (simplify expression [iterations 1])
  (define parsed (parse (unexpand (topexpand (datum->syntax #f expression)))))
  (unparse-all
   (unparse-LFE (for/fold ([tree parsed]) ([_ (in-range iterations)]) (simplify-LFE tree)))))

(test-case "the independent host lookups report the expected arities and one normal result"
  (for ([entry (in-list pair-list-arities)])
    (define name (car entry))
    (define arity (primitive-arity name))
    (define result (single-valued-primitive? name))
    (check-equal? arity (cdr entry) (symbol->string name))
    (check-true result (symbol->string name))
    (printf "pair/list lookup ~s: ~s ~s\n" name arity result)))

(test-case "the minimal constructor and dotted-tail repros exercise distinct proofs"
  (for ([source (in-list (list unary-list*-repro multi-list*-repro known-improper-tail-repro
                               unknown-tail-repro dotted-cdr-repro dotted-rest-repro))]
        [expected
         (in-list '((#%expression (λ (x) (pair? x)))
                    (#%expression (λ (x y) (let-values ([(pf0) x]) (let-values ([(pf1) y]) '#t))))
                    (#%expression (λ (x) (let-values ([(pf0) x]) (let-values ([(pf1) '7]) '#f))))
                    (#%expression (λ (x tail) (list? (cons x tail))))
                    (#%expression (λ (x) (let-values ([(pf0) x]) (let-values ([(pf1) '7]) pf1))))
                    (#%expression (λ (x) (rest (cons x '7))))))])
    (define actual (simplify source))
    (check-equal? actual expected (format "~s" source))
    (printf "pair/list repro ~s: ~s\n" source actual)))

;; with-pair-list-mode : symbol? (-> any) -> any
;;   Run one comparison using the selected lookup policy throughout.
(define (with-pair-list-mode mode thunk)
  (parameterize ([current-primitive-arity-mode mode]
                 [current-primitive-single-result-mode mode]
                 [current-primitive-list-result-mode mode])
    (thunk)))

(test-case "simplification agrees across the legacy and migrated lookups"
  (for* ([debug? '(#f #t)] [iterations '(1 2)]
         [(expression index) (in-indexed (in-list proof-contexts))])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      ;; output : symbol? -> datum?
      ;;   Get this context's simplified IR under the requested lookup policy.
      (define (output mode)
        (with-pair-list-mode mode (lambda () (simplify expression iterations))))
      (define baseline (output 'legacy))
      (for ([mode '(compare metadata)])
        (check-equal? (output mode) baseline (format "~s after ~a passes in ~a, debug ~s"
                                                    expression iterations mode debug?)))
      (unless debug?
        (printf "pair/list IR ~a ~a: ~s\n" iterations index baseline)))))

(test-case "the approved constructor predicate decisions agree with the independent legacy cases"
  (define results (make-primitive-list-result-table primitive-semantics-table))
  (define expected-keys
    (for*/list ([name '(cons list list*)]
                [predicate (in-list pair-list-predicates)])
      (list (list 'core name) predicate)))
  (check-equal? (hash-count results) (length expected-keys))
  (for ([query (in-list expected-keys)])
    (match-define (list key predicate) query)
    (define name (cadr key))
    (check-not-false (hash-ref results query #f))
    (for* ([argc '(0 1 2 3 6 1000)]
           [tail-answer '(#f (constant #t) (constant #f))])
      (define previous (list-constructor-predicate/legacy name predicate argc tail-answer))
      (parameterize ([current-primitive-list-result-mode 'compare])
        (check-equal? (primitive-list-result-ref key predicate argc (lambda () previous) #:tail-answer tail-answer)
                      previous))
      (parameterize ([current-primitive-list-result-mode 'metadata])
        (check-equal?
         (primitive-list-result-ref key predicate argc (lambda () (error 'legacy "unexpected proof lookup"))
                                    #:tail-answer tail-answer)
         previous)))
    (printf "pair/list predicate proof ~s ~s matches\n" name predicate)))

(test-case "the adapter declines mismatched owners, lowerings, and result shapes"
  (define key '(core cons))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (define signature (car (primitive-semantics-signatures entry)))
  (define changed
    (list (struct-copy primitive-semantics entry [binding '(provider alternate cons)])
          (struct-copy primitive-semantics entry [lowering 'list])
          (struct-copy primitive-semantics entry
            [signatures (list (struct-copy primitive-signature signature [results 'unknown]))])
          (struct-copy primitive-semantics entry
            [signatures (list (struct-copy primitive-signature signature
                                [arguments (list (primitive-argument 'head 'pair)
                                                 (primitive-argument 'tail 'any))]))])))
  (for ([mutant (in-list changed)])
    (define projection (make-primitive-list-result-table (hash-set primitive-semantics-table key mutant)))
    (parameterize ([current-primitive-list-result-mode 'compare])
      (check-exn #rx"primitive-list-result: predicate disagreement"
                 (lambda () (primitive-list-result-ref key 'pair? 2 (lambda () '(constant #t))
                                                        #:results projection))))
    (parameterize ([current-primitive-list-result-mode 'metadata])
      (check-false (primitive-list-result-ref key 'pair? 2 (lambda () '(constant #t))
                                              #:results projection)))))

(test-case "tail-dependent proofs require the reviewed rule and distinguish false from unknown"
  (for ([name '(cons list*)])
    (define key (list 'core name))
    (define entry (primitive-semantics-ref primitive-semantics-table key))
    (define projection
      (make-primitive-list-result-table
       (hash-set primitive-semantics-table key (struct-copy primitive-semantics entry [rewrites '()]))))
    (parameterize ([current-primitive-list-result-mode 'metadata])
      (check-equal? (primitive-list-result-ref key 'pair? 2 (lambda () #f) #:results projection)
                    '(constant #t))
      (for ([answer '((constant #t) (constant #f))])
        (check-equal? (primitive-list-result-ref key 'list? 2 (lambda () #f) #:tail-answer answer) answer)
        (check-false (primitive-list-result-ref key 'list? 2 (lambda () answer)
                                                #:tail-answer answer #:results projection)))
      (check-false (primitive-list-result-ref key 'list? 2 (lambda () '(constant #t)))))
    (parameterize ([current-primitive-list-result-mode 'compare])
      (check-exn #rx"primitive-list-result: predicate disagreement"
                 (lambda () (primitive-list-result-ref key 'list? 2 (lambda () '(constant #t))
                                                        #:tail-answer '(constant #t) #:results projection))))))

(test-case "nested constructor tails agree without repeating comparison analysis"
  (define tail
    (for/fold ([tail '(list x)]) ([i (in-range 48)])
      `(,(if (even? i) 'cons 'list*) x ,tail)))
  (define expression `(lambda (x) (list? ,tail)))
  (define baseline (with-pair-list-mode 'legacy (lambda () (simplify expression))))
  (check-not-false (memv #t (flatten baseline)))
  (for ([mode '(compare metadata)])
    (check-equal? (with-pair-list-mode mode (lambda () (simplify expression))) baseline)))

(test-case "FFI replacements do not inherit constructor predicate proofs"
  (define source '(lambda (x) (pair? (cons x 7))))
  (define expected '(#%expression (λ (x) (pair? (cons x '7)))))
  (dynamic-wind
    void
    (lambda ()
      (for* ([mode '(legacy compare metadata)]
             [name '(cons pair?)])
        (define args (if (eq? name 'cons) '(value value) '(value)))
        (parameterize ([current-ffi-foreigns (list (foreign name "probe" "foreign" args '(value)))])
          (define actual (with-pair-list-mode mode (lambda () (simplify source))))
          (check-equal? actual expected (format "~a in ~a mode" name mode)))))
    reset-ffi-primitives))
