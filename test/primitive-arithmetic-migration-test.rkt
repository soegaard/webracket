#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require racket/list racket/set rackunit
         "support/primitive-arithmetic-cases.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt" current-primitive-arity-mode)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt" current-primitive-single-result-mode)
         "../pkgs/webracket-lib/compiler/private/primitive-arithmetic-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  parse unexpand simplify-LFE unparse-all unparse-LFE
                  primitive-arity single-valued-primitive? reset-ffi-primitives
                  primitive-arithmetic-result? primitive-arithmetic-result?/legacy)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define integer-branch '(if b 6 9))
(define numeric-results
  `((+ ,integer-branch 2) (- ,integer-branch 2)
    (* ,integer-branch 2) (/ ,integer-branch 2)
    (add1 ,integer-branch) (sub1 ,integer-branch) (abs ,integer-branch)))

(define exact-integer-results
  `((bitwise-and ,integer-branch 2) (bitwise-ior ,integer-branch 2)
    (bitwise-xor ,integer-branch 2) (add1 ,integer-branch)
    (sub1 ,integer-branch)))

(define proof-contexts
  (append
   (for/list ([rhs (in-list numeric-results)]) `(lambda (b) (+ ,rhs 0)))
   (for/list ([rhs (in-list exact-integer-results)]) `(lambda (b) (bitwise-ior ,rhs)))
   (list exact-integer-repro inexact-integer-repro)
   '((lambda (b) (bitwise-xor (sub1 (if b 1.0 2.0))))
     (lambda (b) (bitwise-ior (/ (if b 1 2) 3)))
     (lambda (b) (+ (bitwise-and (if b 1 2) 3)))
     (lambda (b) (* 0 (abs (if b 1 2+3i))))
     (lambda (b) (+ (if b (/ 3 0) 4) 0))
     (lambda (p) (bitwise-ior (add1 (p))))
     (lambda (p) (+ (add1 (p)) 0))
     (lambda (b) (let ([add1 (lambda (x) 5.0)]) (bitwise-ior (add1 (if b 1 2)))))
     (lambda (b) (let ([add1 (lambda (x) 'foreign)]) (+ (add1 (if b 1 2)) 0)))
     (lambda (b) (/ (+ (if b 1/2 2/3) 2/3) 1))
     (lambda (a b) (- 1 2 (if a 3 4) 5 6 (if b 7 8)))
     (lambda (a b) (bitwise-ior 0 (if a 1 2) 4 (if b 8 16) 0)))
   (for/list ([entry (in-list arithmetic-arities)])
     (define name (car entry))
     (define args (if (equal? (cdr entry) 1) '(a) '(a b)))
     `(lambda ,args (let ([x (,name ,@args)]) x)))))

;; simplify : datum? positive-integer? -> datum?
;;   Capture printable IR after one or two passes through the simplifier.
(define (simplify expression [iterations 1])
  (define parsed (parse (unexpand (topexpand (datum->syntax #f expression)))))
  (unparse-all
   (unparse-LFE (for/fold ([tree parsed]) ([_ (in-range iterations)]) (simplify-LFE tree)))))

(test-case "the independent host lookups report the expected arities and one normal result"
  (for ([entry (in-list arithmetic-arities)])
    (define name (car entry))
    (define arity (primitive-arity name))
    (define result (single-valued-primitive? name))
    (check-equal? arity (cdr entry) (symbol->string name))
    (check-true result (symbol->string name))
    (printf "arithmetic lookup ~s: ~s ~s\n" name arity result)))

(test-case "the exact and inexact repros preserve the distinction in simplified IR"
  (define exact (simplify exact-integer-repro))
  (define inexact (simplify inexact-integer-repro))
  (check-equal? exact '(#%expression (λ (b) (add1 (if b '1 '2)))))
  (check-equal? inexact '(#%expression (λ (b) (bitwise-ior (add1 (if b '1.0 '2.0))))))
  (printf "exact repro IR: ~s\ninexact repro IR: ~s\n" exact inexact))

;; with-arithmetic-mode : symbol? (-> any) -> any
;;   Run one comparison using the selected lookup policy throughout.
(define (with-arithmetic-mode mode thunk)
  (parameterize ([current-primitive-arity-mode mode]
                 [current-primitive-single-result-mode mode]
                 [current-primitive-arithmetic-result-mode mode])
    (thunk)))

(test-case "arithmetic simplification agrees across the legacy and migrated lookups"
  (for* ([iterations '(1 2)] [(expression index) (in-indexed (in-list proof-contexts))])
    (define baseline (with-arithmetic-mode 'legacy (lambda () (simplify expression iterations))))
    (for ([mode '(compare metadata)])
      (define actual (with-arithmetic-mode mode (lambda () (simplify expression iterations))))
      (check-equal? actual baseline (format "~s after ~a passes in ~a" expression iterations mode)))
    (printf "arithmetic IR ~a ~a: ~s\n" iterations index baseline)))

(test-case "reviewed arithmetic result proofs match the independent legacy lists"
  (define proofs (make-primitive-arithmetic-result-table primitive-semantics-table))
  (define expected
    (for*/hash ([kind '(number exact-integer)]
                [name (in-list (map car (if (eq? kind 'number) numeric-results exact-integer-results)))])
      (values (list (list 'core name) kind) #t)))
  (check-equal? proofs expected)
  (for ([query (in-hash-keys expected)])
    (define key (car query))
    (define kind (cadr query))
    (define name (cadr key))
    (define old (primitive-arithmetic-result?/legacy name kind))
    (check-true old)
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arithmetic-result-mode mode])
        (check-equal? (primitive-arithmetic-result? name kind) old)))
    (parameterize ([current-primitive-arithmetic-result-mode 'metadata])
      (check-true (primitive-arithmetic-result-ref key kind (lambda () (error 'legacy "unexpected proof lookup")))))
    (printf "arithmetic result proof ~s ~s: legacy #t, metadata #t\n" name kind)))

(test-case "the adapter declines wrong bindings, lowerings, and unknown returns"
  (define key '(core /))
  (define entry (primitive-semantics-ref primitive-semantics-table key))
  (define signature (car (primitive-semantics-signatures entry)))
  (define changed
    (list (struct-copy primitive-semantics entry [binding '(provider alternate /)])
          (struct-copy primitive-semantics entry [lowering '+])
          (struct-copy primitive-semantics entry
            [signatures (list (struct-copy primitive-signature signature [results 'unknown]))])))
  (for ([mutant (in-list changed)])
    (define proofs (make-primitive-arithmetic-result-table (hash-set primitive-semantics-table key mutant)))
    (parameterize ([current-primitive-arithmetic-result-mode 'compare])
      (check-exn #rx"arithmetic-result: result proof disagreement"
                 (lambda () (primitive-arithmetic-result-ref key 'number (lambda () #t) #:proofs proofs))))
    (parameterize ([current-primitive-arithmetic-result-mode 'metadata])
      (check-false (primitive-arithmetic-result-ref key 'number (lambda () #t) #:proofs proofs))))
  (check-false (primitive-arithmetic-result-ref '(provider alternate /) 'number (lambda () #f)))
  (check-false (primitive-arithmetic-result? '/ 'exact-integer))
  (check-false (primitive-arithmetic-result? 'bitwise-and 'number)))

(test-case "conditional exact-integer results require the reviewed unary signature and rule"
  (for ([name '(add1 sub1)])
    (define key (list 'core name))
    (define entry (primitive-semantics-ref primitive-semantics-table key))
    (define signature (car (primitive-semantics-signatures entry)))
    (define mutants
      (list (struct-copy primitive-semantics entry [rewrites '()])
            (struct-copy primitive-semantics entry
              [signatures (list (struct-copy primitive-signature signature
                                  [rest (primitive-argument 'rest 'number)]))])))
    (for ([mutant (in-list mutants)])
      (define proofs (make-primitive-arithmetic-result-table (hash-set primitive-semantics-table key mutant)))
      (parameterize ([current-primitive-arithmetic-result-mode 'metadata])
        (check-true (primitive-arithmetic-result-ref key 'number (lambda () #f) #:proofs proofs))
        (check-false (primitive-arithmetic-result-ref key 'exact-integer (lambda () #t) #:proofs proofs)))
      (parameterize ([current-primitive-arithmetic-result-mode 'compare])
        (check-exn #rx"arithmetic-result: result proof disagreement"
                   (lambda () (primitive-arithmetic-result-ref key 'exact-integer (lambda () #t) #:proofs proofs)))))))

(test-case "provider-owned and FFI replacements cannot inherit arithmetic proofs"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-arithmetic-result-mode mode])
      (check-true (primitive-arithmetic-result? 'add1 'exact-integer))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'add1)])
        (check-false (primitive-arithmetic-result? 'add1 'number))
        (check-false (primitive-arithmetic-result? 'add1 'exact-integer)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign 'add1 "probe" "foreignAdd1" '(value) '(value)))])
            (reset-ffi-primitives)
            (check-false (primitive-arithmetic-result? 'add1 'number))
            (check-false (primitive-arithmetic-result? 'add1 'exact-integer))))
        reset-ffi-primitives))))
