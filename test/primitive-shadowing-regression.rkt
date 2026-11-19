#lang racket/base

;; Host-side checks: WebRacket fixtures have no exception handlers.
;; Run with: racket -S pkgs -l raco -- test test/primitive-shadowing-regression.rkt

(require racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/set
         racket/string
         racket/system
         rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  parse unexpand simplify-LFE unparse-all unparse-LFE)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-provider-owned-primitive-aliases))

(module other-provider racket/base
  (provide plus-id)
  (define (+ a b) (- a b))
  (define plus-id #'+))
(require (submod "." other-provider))

(define-runtime-path repo-root "..")
(define-runtime-path repro-path "repro-primitive-shadowing.rkt")
(define repro-forms (call-with-input-file repro-path (lambda (in) (port->list read in))))

;; Each entry contains a label, an expression, and its expected value.
(define successes
  (append
   (for/list ([form (in-list repro-forms)]
              [label (in-list '(original-plus original-not))]
              [expected (in-list '(4 yes))])
     (list label (second form) expected))
   '((lambda-parameter
      ((lambda (+) (+ 7 3)) (lambda (a b) (- a b))) 4)
     (case-lambda-parameter
      ((case-lambda [(+) (+ 7 3)] [(+ x) (+ x 3)])
       (lambda (a b) (- a b))) 4)
     (recursive-binding
      (letrec ([+ (lambda (a b)
                    (if (zero? b) a (+ (sub1 a) (sub1 b))))])
        (+ 7 3)) 4)
     (internal-definition
      (let () (define (+ a b) (- a b)) (+ 7 3)) 4)
     (let-values-binding
      (let-values ([(+) (lambda (a b) (- a b))]) (+ 7 3)) 4)
     (nested-bindings
      (let ([+ (lambda (a b) (- a b))])
        (list (+ 7 3)
              (let ([+ (lambda (a b) (* a b))]) (+ 7 3))
              (+ 7 3))) (4 21 4))
     (outer-binding-in-initializer
      (let ([+ (lambda (a b) (- a b))] [sum (+ 7 3)])
        (list (+ 7 3) sum)) (4 10))
     (outer-binding-after-scope
      (list (let ([+ (lambda (a b) (- a b))]) (+ 7 3)) (+ 7 3)) (4 10))
     (captured-primitive
      (let ([sum +])
        (let ([+ (lambda (a b) (- a b))]) (list (sum 7 3) (+ 7 3)))) (10 4))
     (hygienic-primitive
      (let ()
        (define-syntax-rule (sum a b) (+ a b))
        (let ([+ (lambda (a b) (- a b))]) (list (sum 7 3) (+ 7 3)))) (10 4))
     (assigned-binding
      (let ([+ (lambda (a b) (- a b))])
        (set! + (lambda (a b) (* a b)))
        (+ 7 3)) 21)
     (nonprocedure-binding
      (apply (lambda (+) (procedure? +)) '(17)) #f)
     (shadowed-constructor
      (let ([cons (lambda (a b) (list b a))]) (car (cons 1 2))) 2)
     (shadowed-list
      (let ([list (lambda xs (vector 9))]) (list? (list 1 2))) #f)
     (shadowed-accessor
      (let ([car (lambda (x) (cdr x))]) (car '(1 2))) (2))
     (shadowed-values
      (let ([values (lambda (x) (list x x))])
        (let ([x (values 7)]) (list x x))) ((7 7) (7 7)))
     (discarded-call
      (let ([hits 0])
        (let ([+ (lambda (a b) (set! hits (add1 hits)) (- a b))])
          (+ 7 3)
          hits)) 1)
     (unused-initializer
      (let ([hits 0])
        (let ([+ (lambda (a b) (set! hits (add1 hits)) (- a b))])
          (let ([unused (+ 7 3)]) hits))) 1)
     (not-effects
      (let ([hits 0])
        (let ([not (lambda (x) (set! hits (add1 hits)) #t)])
          (define chosen (if (not 1) 'yes 'no))
          (list chosen hits))) (yes 1))
     (argument-and-call-order
      (let ([events '()])
        (define (mark tag value) (set! events (cons tag events)) value)
        (let ([+ (lambda (a b) (mark 'call (- a b)))])
          (define result (+ (mark 'left 7) (mark 'right 3)))
          (list result (reverse events)))) (4 (left right call)))
     (generated-rest-list
      (let ([list (lambda xs 'shadowed)])
        (cons (list 9) ((lambda (first . rest) rest) 1 2 3))) (shadowed 2 3))
     (builtin-controls
      (list (+ 7 3) (if (not 1) 'yes 'no) (car (cons 7 3))
            (let ([x (values 7)]) (+ x 3))) (10 no 7 10)))))

;; Each failure contains its label, expression, exception class, and prior output.
;; js-log exposes order even when an exception prevents buffered output flushing.
(define failures
  '((discarded-failing-call
     (let ([car (lambda (x) (js-log "call") (+ #f x))])
       (car '(1))
       (js-log "after"))
     contract "call\n")
    (numeric-result-assumption
     (let ([add1 (lambda (x) (js-log "call") 'bad)])
       (+ (add1 (begin (js-log "argument") 7)) 0))
     contract "argument\ncall\n")
    (integer-result-assumption
     (let ([bitwise-ior (lambda (x) (js-log "call") 'bad)])
       (bitwise-and (bitwise-ior (begin (js-log "argument") 7)) -1))
     contract "argument\ncall\n")
    (char-result-assumption
     (let ([integer->char (lambda (x) (js-log "call") 7)])
       (char=? (integer->char (begin (js-log "argument") 65))))
     contract "argument\ncall\n")
    (string-result-assumption
     (let ([string-copy (lambda (x) (js-log "call") 7)])
       (string=? (string-copy (begin (js-log "argument") "x"))))
     contract "argument\ncall\n")
    (symbol-result-assumption
     (let ([string->symbol (lambda (x) (js-log "call") 7)])
       (symbol=? (string->symbol (begin (js-log "argument") "x"))
                 (string->symbol (begin (js-log "argument") "x"))))
     contract "argument\ncall\nargument\ncall\n")
    (multiple-values-from-not
     (let ([not (lambda (x) (js-log "call") (values #t #f))])
       (if (not 1) 'yes 'no))
     arity "call\n")
    (multiple-values-from-numeric-name
     (let ([abs (lambda (x) (js-log "call") (values 1 2))])
       (+ (abs (begin (js-log "argument") 7)) 0))
     arity "argument\ncall\n")))

;; native-eval : any/c -> any/c
;;   Evaluate an independent native control with js-log mapped to displayln.
(define (native-eval expression)
  (parameterize ([current-namespace (make-base-namespace)])
    (namespace-require 'racket/bool)
    (namespace-set-variable-value! 'js-log displayln #t)
    (eval expression)))

;; write-program : path? any/c -> void?
;;   Write a plain WebRacket fixture under local/.
(define (write-program path expression)
  (call-with-output-file path
    (lambda (out) (write expression out) (newline out))
    #:exists 'truncate/replace))

;; compile-and-run : path? boolean? path? -> (values exact-integer? string? string?)
;;   Compile in the requested simplify mode and capture the Node execution.
(define (compile-and-run source simplify? destination)
  (define transcript (open-output-string))
  (define compile-status
    (with-handlers ([exn:fail? (lambda (ex)
                                (display (get-output-string transcript) (current-error-port))
                                (raise ex))])
      (parameterize ([current-directory repo-root]
                     [current-output-port transcript]
                     [current-error-port transcript])
        (run-webracket-cli-command
         (parse-webracket-cli
          (list->vector
           (append (list "--no-stdlib" "--no-io-format-provider" "--no-split-runtime"
                         "--letrec-waddell" "--dest" (path->string destination))
                   (if simplify? '("--enable-simplify") '())
                   (list (path->string source)))))))))
  (check-equal? compile-status 0 (get-output-string transcript))
  (check-false (string-contains? (get-output-string transcript) "WARNING")
               (get-output-string transcript))
  (define host (build-path destination
                           (path-replace-extension (file-name-from-path source) ".js")))
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-directory repo-root]
                   [current-output-port stdout]
                   [current-error-port stderr])
      (system*/exit-code (find-executable-path "node") host)))
  (values status (get-output-string stdout) (get-output-string stderr)))

;; simplify-datum : any/c -> any/c
;;   Expand and simplify an expression, returning the readable pass output.
(define (simplify-datum expression)
  (unparse-all
   (unparse-LFE
    (simplify-LFE (parse (unexpand (topexpand (datum->syntax #f expression))))))))

;; simplify-operator : identifier? -> any/c
;;   Simplify an application while retaining the supplied operator's binding.
(define (simplify-operator id)
  (unparse-all
   (unparse-LFE
    (simplify-LFE (parse #`(#%plain-app #,id (quote 7) (quote 3)))))))

;; native-exception-predicate : symbol? -> (any/c -> boolean?)
;;   Select the native exception category expected by a fixture.
(define (native-exception-predicate category)
  (case category
    [(arity) exn:fail:contract:arity?]
    [else    exn:fail:contract?]))

;; wasm-exception-name : symbol? -> string?
;;   Select the emitted exception structure name expected by a fixture.
(define (wasm-exception-name category)
  (case category
    [(arity) "exn:fail:contract:arity"]
    [else    "exn:fail:contract"]))

(module+ test
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "primitive-shadowing-~a" 'directory local-root))
  (printf "Primitive shadowing artifacts: ~a\n" work)
  (define success-source (build-path work "successes.rkt"))
  (write-program success-source `(list ,@(map second successes)))
  (define failure-sources
    (for/list ([failure (in-list failures)])
      (define source (build-path work (format "~a.rkt" (first failure))))
      (write-program source (second failure))
      source))

  (for ([entry (in-list successes)])
    (test-case (format "native ~a" (first entry))
      (check-equal? (native-eval (second entry)) (third entry))))
  (for ([failure (in-list failures)])
    (test-case (format "native ~a" (first failure))
      (define stdout (open-output-string))
      (parameterize ([current-output-port stdout])
        (check-exn (native-exception-predicate (third failure))
                   (lambda () (native-eval (second failure)))))
      (check-equal? (get-output-string stdout) (fourth failure))))

  (test-case "genuine primitive optimizations remain active"
    (check-equal? (simplify-datum '(+ 7 3)) '(quote 10))
    (check-equal? (simplify-datum '(lambda (x) (if (not x) 'yes 'no)))
                  '(#%expression (λ (x) (if x (quote no) (quote yes)))))
    (define constructor-result (simplify-datum '(car (cons 7 3))))
    (check-equal? (native-eval constructor-result) 7)
    (check-false (member 'car (flatten constructor-result)))
    (check-false (member 'cons (flatten constructor-result))))
  (test-case "unbound primitive spelling is not proof of a primitive"
    (check-equal? (simplify-operator (datum->syntax #f '+)) '(+ (quote 7) (quote 3))))
  (test-case "same name from another module is not a primitive"
    (check-equal? (simplify-operator plus-id) '(+ (quote 7) (quote 3))))
  (test-case "top-level replacement is not folded"
    (check-equal?
     (simplify-datum '(begin (define (+ a b) (- a b)) (+ 7 3)))
     '(topbegin (define-values (+) (λ (a b) (- a b))) (+ (quote 7) (quote 3)))))
  (test-case "provider overrides do not inherit primitive behavior"
    (parameterize ([current-provider-owned-primitive-aliases (seteq '+)])
      (check-equal? (simplify-datum '(+ 7 3)) '(+ (quote 7) (quote 3))))
    (check-equal? (simplify-datum '(+ 7 3)) '(quote 10)))

  (for ([simplify? (in-list '(#f #t))])
    (define mode (if simplify? "simplified" "unsimplified"))
    (define destination (build-path work mode))
    (printf "Checking primitive shadowing: ~a\n" mode)
    (flush-output)
    (test-case (format "~a original repro" mode)
      (define-values (status stdout stderr) (compile-and-run repro-path simplify? destination))
      (check-equal? status 0 (string-append stdout stderr))
      (define in (open-input-string stdout))
      (check-equal? (list (read in) (read in)) '(4 yes)))
    (define-values (status stdout stderr) (compile-and-run success-source simplify? destination))
    (check-equal? status 0 (string-append stdout stderr))
    (define results (read (open-input-string stdout)))
    (check-equal? (length results) (length successes))
    (for ([entry (in-list successes)] [result (in-list results)])
      (test-case (format "~a ~a" mode (first entry))
        (check-equal? result (third entry))))
    (for ([failure (in-list failures)] [source (in-list failure-sources)])
      (test-case (format "~a ~a" mode (first failure))
        (define-values (status stdout stderr) (compile-and-run source simplify? destination))
        (define diagnostic (string-append stdout stderr))
        (check-not-equal? status 0 diagnostic)
        (define marker
          (regexp-match-positions
           (regexp (string-append "#\\(struct " (wasm-exception-name (third failure)) " "))
           stdout))
        (check-not-false marker diagnostic)
        (check-equal? (substring stdout 0 (caar marker)) (fourth failure))))))
