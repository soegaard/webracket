#lang racket/base

;; Host-side checks: WebRacket fixtures have no exception handlers.
;; Run with: racket -S pkgs -l raco -- test test/if-test-values-regression.rkt

(require racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  parse unexpand simplify-LFE unparse-all unparse-LFE)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define-runtime-path repo-root "..")
(define-runtime-path repro-path "repro-if-test-values.rkt")
(define repro (call-with-input-file repro-path read))

;; conditional-shapes : (listof (list symbol? (any/c -> any/c)))
;;   Exercise each rewrite that moves an if test into a discarded-value context.
(define conditional-shapes
  (list (list 'identical (lambda (test) `(if ,test 42 42)))
        (list 'nested-false (lambda (test) `(if (if ,test #f #f) 17 42)))
        (list 'nested-truthy (lambda (test) `(if (if ,test 'yes 17) 42 19)))))

;; Each failure contains a label, expression, expected value count (or car error),
;; and output preceding the exception. js-log exposes effects immediately.
(define failures
  (append
   (list (list 'original-repro (second repro) 2 ""))
   (for*/list ([shape (in-list conditional-shapes)]
               [producer (in-list '((literal-zero (values) 0)
                                    (literal-many (values 1 2) 2)
                                    (function-zero (apply (lambda () (values)) '()) 0)
                                    (function-many (apply (lambda () (values 1 2)) '()) 2)))]
               #:unless (and (eq? (first shape) 'identical)
                             (eq? (first producer) 'literal-many)))
     (list (string->symbol (format "~a-~a" (first shape) (first producer)))
           ((second shape) (second producer)) (third producer) ""))
   '((nested-mixed-many
      (if (if (values 1 2) #t #f) 42 19) 2 "")
     (nested-mixed-zero
      (if (if (values) #f #t) 42 19) 0 "")
     (named-function-zero
      (let ([produce (lambda () (values))]) (if (produce) 42 42)) 0 "")
     (named-function-many
      (let ([produce (lambda () (values 1 2))]) (if (produce) 42 42)) 2 "")
     (primitive-callback-result
      (if (call-with-immediate-continuation-mark 'key (lambda (v) (values 1 2))) 42 42)
      2 "")
     (primitive-two-results
      (if (integer-sqrt/remainder 5) 42 42) 2 "")
     (call-with-values-result
      (if (call-with-values (lambda () (values 1 2)) (lambda (a b) (values))) 42 42)
      0 "")
     (nested-booleanized-branch
      (if (if #t (if (values 1 2) #t #f) #f) 42 19) 2 "")
     (test-begin-effects
      (if (begin (js-log "test") (values 1 2))
          (begin (js-log "branch") 42)
          (begin (js-log "branch") 42))
      2 "test\n")
     (test-begin0-effects
      (if (begin0 (values) (js-log "tail"))
          (begin (js-log "branch") 42)
          (begin (js-log "branch") 42))
      0 "tail\n")
     (nested-test-effects
      (if (if (begin (js-log "test") (values 1 2)) 'yes 17)
          (begin (js-log "branch") 42)
          19)
      2 "test\n")
     (discarded-conditional
      (begin (if (values 1 2) 42 42) (js-log "after")) 2 "")
     (unused-conditional-initializer
      (let ([unused (if (values) 42 42)]) (js-log "after")) 0 "")
     (shadowed-single-valued-primitive
      (apply (lambda (car) (if (car #f) 42 42))
             (list (lambda (x) (js-log "call") (values 1 2))))
      2 "call\n")
     (shadowed-primitive-nested-false
      (apply (lambda (number?) (if (if (number? 1) #f #f) 17 42))
             (list (lambda (x) (values))))
      0 "")
     (shadowed-primitive-nested-truthy
      (apply (lambda (pair?) (if (if (pair? 1) 'yes 17) 42 19))
             (list (lambda (x) (values 1 2))))
      2 "")
     (test-error-before-branch
      (if (car #f) (begin (js-log "branch") 42) (begin (js-log "branch") 42))
      car "")
     (nested-test-error-before-branch
      (if (if (car #f) #f #f) 17 (begin (js-log "branch") 42))
      car ""))))

;; Successful cases also check that only the test, not a branch, needs one value.
(define successes
  '((one-value-true (if (values #t) 42 42) 42)
    (one-value-false (if (values #f) 42 42) 42)
    (function-one-value (if (apply (lambda () (values #f)) '()) 42 42) 42)
    (nested-truthiness
     (apply (lambda (x)
              (list (if (if x #f #f) 17 42)
                    (if (if x 'yes 17) 42 19)
                    (if (if x #t #f) 17 42)
                    (if (if x #f #t) 17 42)))
            '(#f))
     (42 42 42 17))
    (discarded-begin-prefix-values
     (if (begin (values) (values 1 2) #f) 42 42) 42)
    (discarded-begin0-tail-values
     (if (begin0 #f (values) (values 1 2)) 42 42) 42)
    (zero-valued-branches
     (apply (lambda (flag)
              (call-with-values (lambda () (if flag (values) (values))) list))
            '(#t))
     ())
    (multiple-valued-branches
     (apply (lambda (flag)
              (call-with-values (lambda () (if flag (values 1 2) (values 1 2))) list))
            '(#f))
     (1 2))
    (nested-zero-valued-branch
     (call-with-values
      (lambda () (if (if (apply (lambda () #t) '()) #f #f) 17 (values)))
      list)
     ())
    (nested-multiple-valued-branch
     (call-with-values
      (lambda () (if (if (apply (lambda () #f) '()) 'yes 17) (values 1 2) 19))
      list)
     (1 2))
    (identical-branch-effects-once
     (let ([events '()])
       (define (mark tag value) (set! events (cons tag events)) value)
       (define result (if (mark 'test #f) (mark 'branch 42) (mark 'branch 42)))
       (list result (reverse events)))
     (42 (test branch)))
    (nested-branch-effects-once
     (let ([events '()])
       (define (mark tag value) (set! events (cons tag events)) value)
       (define result (if (if (mark 'test #t) #f #f)
                          (mark 'wrong 17)
                          (mark 'branch 42)))
       (list result (reverse events)))
     (42 (test branch)))
    (known-single-valued-effect
     (let ([box (box #f)])
       (define result (if (set-box! box #t) 42 42))
       (list result (unbox box)))
     (42 #t))
    (shadowed-values-single-result
     (let ([values (lambda () #f)]) (if (values) 42 42))
     42)))

;; native-eval : any/c -> any/c
;;   Evaluate an independent native control with js-log mapped to displayln.
(define (native-eval expression)
  (parameterize ([current-namespace (make-base-namespace)])
    (namespace-set-variable-value! 'js-log displayln #t)
    (eval expression)))

;; expected-error? : (or/c exact-nonnegative-integer? 'car) string? -> boolean?
;;   Match the value-count diagnostic or the original failing primitive.
(define (expected-error? expected message)
  (cond
    [(eq? expected 'car) (string-contains? message "car: contract violation")]
    [else
     (and (string-contains? message "result arity mismatch")
          (regexp-match? #rx"expected: +1" message)
          (regexp-match? (regexp (format "received: +~a" expected)) message))]))

;; check-native-failure : list? any/c -> void?
;;   Check the exception and all effects before it for a native expression.
(define (check-native-failure failure expression)
  (define stdout (open-output-string))
  (parameterize ([current-output-port stdout])
    (check-exn
     (lambda (ex)
       (and ((if (eq? (third failure) 'car) exn:fail:contract? exn:fail:contract:arity?) ex)
            (expected-error? (third failure) (exn-message ex))))
     (lambda () (native-eval expression))))
  (check-equal? (get-output-string stdout) (fourth failure)))

;; write-program : path? any/c -> void?
;;   Write a plain WebRacket fixture under local/.
(define (write-program path expression)
  (call-with-output-file path
    (lambda (out) (write expression out) (newline out))
    #:exists 'truncate/replace))

;; compile-and-run : path? boolean? path? -> (values integer? string? string?)
;;   Compile a fixture and capture its Node execution separately from diagnostics.
(define (compile-and-run source simplify? destination)
  (define transcript (open-output-string))
  (define compiled
    (parameterize ([current-directory repo-root]
                   [current-output-port transcript]
                   [current-error-port transcript])
      (run-webracket-cli-command
       (parse-webracket-cli
        (list->vector
         (append (list "--no-stdlib" "--no-io-format-provider" "--no-split-runtime"
                       "--letrec-waddell" "--dest" (path->string destination))
                 (if simplify? '("--enable-simplify") '())
                 (list (path->string source))))))))
  (check-equal? compiled 0 (get-output-string transcript))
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

;; simplify-datum : any/c positive-integer? -> any/c
;;   Return readable output after the requested number of simplifier runs.
(define (simplify-datum expression iterations)
  ;; Keep begin inside an expression, rather than producing an LFE topbegin.
  (define parsed (parse (unexpand (topexpand (datum->syntax #f `(let () ,expression))))))
  (define simplified
    (for/fold ([ast parsed]) ([_ (in-range iterations)]) (simplify-LFE ast)))
  (unparse-all (unparse-LFE simplified)))

(module+ test
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "if-test-values-~a" 'directory local-root))
  (printf "If test value-count artifacts: ~a\n" work)
  (define success-source (build-path work "successes.rkt"))
  (write-program success-source `(list ,@(map second successes)))
  (define failure-sources
    (for/list ([failure (in-list failures)])
      (cond
        [(eq? (first failure) 'original-repro) repro-path]
        [else
         (define source (build-path work (format "~a.rkt" (first failure))))
         (write-program source `(displayln ,(second failure)))
         source])))

  (for ([failure (in-list failures)])
    (test-case (format "native ~a" (first failure))
      (check-native-failure failure (second failure))))
  (for ([entry (in-list successes)])
    (test-case (format "native ~a" (first entry))
      (check-equal? (native-eval (second entry)) (third entry))))
  (for* ([iterations (in-list '(1 2))]
         [failure (in-list failures)])
    (test-case (format "~a simplifier passes: ~a" iterations (first failure))
      (check-native-failure failure (simplify-datum (second failure) iterations))))
  (for* ([iterations (in-list '(1 2))]
         [entry (in-list successes)])
    (test-case (format "~a simplifier passes: ~a" iterations (first entry))
      (check-equal? (native-eval (simplify-datum (second entry) iterations)) (third entry))))

  (for ([shape (in-list conditional-shapes)])
    (test-case (format "~a still simplifies a known single-valued test" (first shape))
      (define simplified (simplify-datum `(lambda (x) ,((second shape) '(number? x))) 1))
      (check-false (member 'if (flatten simplified)))
      (check-equal? ((native-eval simplified) #f) 42)))

  (for ([simplify? (in-list '(#f #t))])
    (define mode (if simplify? "simplified" "unsimplified"))
    (define destination (build-path work mode))
    (printf "Checking if test value counts: ~a\n" mode)
    (flush-output)
    (for ([failure (in-list failures)] [source (in-list failure-sources)])
      (test-case (format "~a ~a" mode (first failure))
        (define-values (status stdout stderr) (compile-and-run source simplify? destination))
        (define diagnostic (string-append stdout stderr))
        (check-not-equal? status 0 diagnostic)
        (define marker
          (regexp-match-positions
           (if (eq? (third failure) 'car)
               #rx"#\\(struct exn:fail:contract "
               #rx"#\\(struct exn:fail:contract:arity ")
           stdout))
        (check-not-false marker diagnostic)
        (check-equal? (substring stdout 0 (caar marker)) (fourth failure))
        (check-true (expected-error? (third failure) stdout) diagnostic)))
    (define-values (status stdout stderr) (compile-and-run success-source simplify? destination))
    (check-equal? status 0 (string-append stdout stderr))
    (define results (read (open-input-string stdout)))
    (check-equal? (length results) (length successes))
    (for ([entry (in-list successes)] [result (in-list results)])
      (test-case (format "~a ~a" mode (first entry))
        (check-equal? result (third entry))))))
