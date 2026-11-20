#lang racket/base

(require rackunit
         "../pkgs/webracket-lib/compiler/webify/known.rkt"
         "../pkgs/webracket-lib/compiler/webify/wrap.rkt"
         "../pkgs/webracket-lib/compiler/webify/webify.rkt")

;; test-prim-knowns : hash?
;;   Minimal primitive facts for focused webify-linklet tests.
(define test-prim-knowns
  (hasheq '+ (known-procedure/folding (procedure-arity-mask +))
          'list (known-procedure (procedure-arity-mask list))))

;; test-primitives : hash?
;;   Runtime values used by primitive constant folding.
(define test-primitives
  (hasheq '+ +
          'list list))

;; run-webify : any/c -> values
;;   Webify a hand-written linklet with stable test defaults.
(define (run-webify lk)
  (webify-linklet lk
                  #:serializable?-box     #f
                  #:datum-intern?         #f
                  #:target                #f
                  #:allow-set!-undefined? #f
                  #:unsafe-mode?          #f
                  #:enforce-constant?     #t
                  #:allow-inline?         #t
                  #:no-prompt?            #f
                  #:prim-knowns           test-prim-knowns
                  #:primitives            test-primitives
                  #:compiler-query        (lambda (v) #f)
                  #:get-import-knowns     (lambda (key) (values #f #f #f))
                  #:import-keys           #f))

;; normalize-symbols : any/c -> any/c
;;   Make deterministic gensyms comparable as ordinary strings.
(define (normalize-symbols v)
  (let ([v (unwrap v)])
    (cond
      [(symbol? v) (symbol->string v)]
      [(pair? v)   (cons (normalize-symbols (car v))
                         (normalize-symbols (cdr v)))]
      [(vector? v) (list->vector (map normalize-symbols (vector->list v)))]
      [else        v])))

;; contains-symbol? : any/c symbol? -> boolean?
;;   Check whether a normalized term contains symbol spelling s.
(define (contains-symbol? v s)
  (define needle (symbol->string s))
  (let loop ([v (normalize-symbols v)])
    (cond
      [(string? v) (equal? v needle)]
      [(pair? v)   (or (loop (car v)) (loop (cdr v)))]
      [(vector? v) (for/or ([e (in-vector v)]) (loop e))]
      [else        #f])))

(test-case "constant export"
  (define-values (webified importss exports import-keys imports-abis exports-info)
    (run-webify '(linklet () (x)
                   (define-values (x) 1))))
  (check-equal? (normalize-symbols webified)
                '("lambda" ("instance-variable-reference" "x1")
                   ("define" "x" 1)
                   ("variable-set!/define" "x1" "x" ("quote" "consistent"))))
  (check-equal? importss '())
  (check-equal? exports '(x))
  (check-false import-keys)
  (check-equal? imports-abis '())
  (check-equal? (known-literal-value (hash-ref exports-info 'x)) 1))

(test-case "folding primitive rhs"
  (define-values (webified importss exports import-keys imports-abis exports-info)
    (run-webify '(linklet () (x)
                   (define-values (x) (+ 1 2)))))
  (check-equal? (normalize-symbols webified)
                '("lambda" ("instance-variable-reference" "x1")
                   ("define" "x" 3)
                   ("variable-set!/define" "x1" "x" ("quote" "consistent"))))
  (check-equal? importss '())
  (check-equal? exports '(x))
  (check-false import-keys)
  (check-equal? imports-abis '())
  (check-equal? (known-literal-value (hash-ref exports-info 'x)) 3))

(test-case "imported value copied to export"
  (define-values (webified importss exports import-keys imports-abis exports-info)
    (run-webify '(linklet (([a ext-a])) (x)
                   (define-values (x) a))))
  (check-equal? (normalize-symbols webified)
                '("lambda" ("instance-variable-reference" "a1" "x2")
                   ("define" "effect3"
                     ("begin"
                      ("call-with-module-prompt"
                       ("lambda" () ("variable-ref/no-check" "a1"))
                       ("quote" ("x"))
                       ("quote" ("constant"))
                       "x2")
                      ("void")))
                   ("define" "x" ("variable-ref/no-check" "x2"))
                   ("void")))
  (check-equal? importss '((a)))
  (check-equal? exports '(x))
  (check-false import-keys)
  (check-equal? imports-abis '((#f)))
  (check-true (known-constant? (hash-ref exports-info 'x))))

(test-case "imported set! updates import cell"
  (define-values (webified importss exports import-keys imports-abis exports-info)
    (run-webify '(linklet (([x ext-x])) (y)
                   (set! x (+ x 1))
                   (define-values (y) x))))
  (check-equal? (normalize-symbols webified)
                '("lambda" ("instance-variable-reference" "x1" "y2")
                   ("define" "effect3"
                     ("begin"
                      ("call-with-module-prompt"
                       ("lambda"
                        ()
                        ("variable-set!" "x1" ("+" ("variable-ref/no-check" "x1") 1))))
                      ("void")))
                   ("define" "effect4"
                     ("begin"
                      ("call-with-module-prompt"
                       ("lambda" () ("variable-ref/no-check" "x1"))
                       ("quote" ("y"))
                       ("quote" ("constant"))
                       "y2")
                      ("void")))
                   ("define" "y" ("variable-ref/no-check" "y2"))
                   ("void")))
  (check-equal? importss '((x)))
  (check-equal? exports '(y))
  (check-false import-keys)
  (check-equal? imports-abis '((#f)))
  (check-true (known-constant? (hash-ref exports-info 'y))))

(test-case "lambda export preserves inlineable procedure shape"
  (define-values (webified importss exports import-keys imports-abis exports-info)
    (run-webify '(linklet () (f)
                   (define-values (f) (lambda (x) x)))))
  (check-equal? (normalize-symbols webified)
                '("lambda" ("instance-variable-reference" "f1")
                   ("define" "f" ("lambda" ("x") "x"))
                   ("variable-set!/define" "f1" "f" ("quote" "consistent"))))
  (check-equal? importss '())
  (check-equal? exports '(f))
  (check-false import-keys)
  (check-equal? imports-abis '())
  (define f-info (hash-ref exports-info 'f))
  (check-true (known-procedure/can-inline? f-info))
  (check-equal? (normalize-symbols (known-procedure/can-inline-expr f-info))
                '("lambda" ("x") "x")))

(test-case "mutated export uses variable cell"
  (define-values (webified importss exports import-keys imports-abis exports-info)
    (run-webify '(linklet () (x)
                   (define-values (x) 1)
                   (set! x 2))))
  (check-equal? (normalize-symbols webified)
                '("lambda" ("instance-variable-reference" "x1")
                   ("define" "x" 1)
                   ("variable-set!/define" "x1" "x" ("quote" #f))
                   ("call-with-module-prompt"
                    ("lambda" () ("variable-set!" "x1" 2)))))
  (check-equal? importss '())
  (check-equal? exports '(x))
  (check-false import-keys)
  (check-equal? imports-abis '())
  (check-false (hash-ref exports-info 'x #f)))

(test-case "simple struct primitive flow is preserved"
  (define-values (webified importss exports import-keys imports-abis exports-info)
    (run-webify '(linklet () (struct:posn make-posn posn? posn-x posn-y set-posn-y!)
                   (define-values (struct:posn make-posn posn? posn-ref posn-set!)
                     (make-struct-type 'posn #f 2 0 #f))
                   (define-values (posn-x)
                     (make-struct-field-accessor posn-ref 0 'x))
                   (define-values (posn-y)
                     (make-struct-field-accessor posn-ref 1 'y))
                   (define-values (set-posn-y!)
                     (make-struct-field-mutator posn-set! 1 'y)))))
  (check-true (contains-symbol? webified 'make-struct-type))
  (check-true (contains-symbol? webified 'make-struct-field-accessor))
  (check-true (contains-symbol? webified 'make-struct-field-mutator))
  (check-false (contains-symbol? webified 'make-record-type-descriptor))
  (check-false (contains-symbol? webified 'make-record-constructor-descriptor))
  (check-false (contains-symbol? webified 'record-constructor))
  (check-false (contains-symbol? webified 'unsafe-struct*))
  (check-false (contains-symbol? webified 'unsafe-struct*-ref))
  (check-false (contains-symbol? webified 'unsafe-struct*-set!))
  (check-equal? importss '())
  (check-equal? exports '(make-posn posn-x posn-y posn? set-posn-y! struct:posn))
  (check-false import-keys)
  (check-equal? imports-abis '())
  (check-true (known-constant? (hash-ref exports-info 'posn-x)))
  (check-true (known-constant? (hash-ref exports-info 'set-posn-y!))))
