#lang racket/base

;; Host-side checks: WebRacket fixtures have no exception handlers.
;; Run with: racket -S pkgs -l raco -- test test/discarded-error-regression.rkt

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
(define-runtime-path repro-path "repro-discarded-error.rkt")
(define repro (call-with-input-file repro-path read))

;; Each failure contains a label, expression, exception category, error source,
;; and output that must precede the exception. js-log exposes output immediately.
(define failures
  (cons
   (list 'original-repro (second repro) 'contract "car" "")
   '((begin-prefix
      (begin (js-log "before") (car #f) (js-log "after"))
      contract "car" "before\n")
     (begin0-tail
      (begin0 (begin (js-log "head") 42) (car #f) (js-log "after"))
      contract "car" "head\n")
     (discarded-begin0-head
      (begin (begin0 (car #f) (js-log "after")) 42)
      contract "car" "")
     (discarded-begin0-tail
      (begin (begin0 17 (car #f)) 42)
      contract "car" "")
     (unused-initializer
      (let ([unused (car #f)]) (js-log "after"))
      contract "car" "")
     (unused-initializer-among-bindings
      (let ([first (begin (js-log "before") 1)]
            [unused (car #f)]
            [last (js-log "after")])
        42)
      contract "car" "before\n")
     (nested-predicate
      (begin (pair? (car #f)) 42)
      contract "car" "")
     (discarded-conditional-branch
      (let ([flag (begin (js-log "test") #t)])
        (if flag (car #f) (cdr #f))
        42)
      contract "car" "test\n")
     (discarded-conditional-test
      (begin (if (car #f) 17 19) 42)
      contract "car" "")
     (function-body
      (apply (lambda (x) (list (begin (car x) 42))) '(#f))
      contract "car" "")
     (nonrestricted-add1
      (begin (add1 #f) 42)
      contract "add1" "")
     (nonrestricted-addition
      (begin (+ #f 1) 42)
      contract "+" "")
     (division-by-zero
      (let ([denominator (begin (js-log "before") 0)])
        (/ 1 denominator)
        (js-log "after"))
      divide-by-zero "/" "before\n")
     (invalid-cdr
      (begin (cdr #f) 42)
      contract "cdr" "")
     (invalid-length
      (begin (length 1) 42)
      contract "length" "")
     (invalid-vector
      (begin (vector-ref #f 0) 42)
      contract "vector-ref" "")
     (vector-bounds
      (begin (vector-ref '#(7) 1) 42)
      contract "vector-ref" "")
     (string-bounds
      (begin (string-ref "" 0) 42)
      contract "string-ref" "")
     (bytes-bounds
      (begin (bytes-ref #"" 0) 42)
      contract "bytes-ref" "")
     (list-bounds
      (begin (list-ref '(1) 1) 42)
      contract "list-ref" "")
     (constructor-predicate-operands
      (begin (pair? (cons (car #f) '())) 42)
      contract "car" "")
     (constructor-accessor-operands
      (begin (car (cons 17 (car #f))) 42)
      contract "car" "")
     (arithmetic-rewrite-operands
      (begin (* 0 (add1 #f)) 42)
      contract "add1" "")
     (multiple-valued-predicate-argument
      (begin (number? (values 1 2)) 42)
      arity #f "")
     (zero-valued-predicate-argument
      (begin (pair? (values)) 42)
      arity #f "")
     (multiple-valued-void-argument
      (begin (void (values 1 2)) 42)
      arity #f "")
     (multiple-valued-conditional-test
      (begin (if (values 1 2) 17 19) 42)
      arity #f "")
     (multiple-valued-initializer
      (let ([unused (values 1 2)]) 42)
      arity #f "")
     (zero-valued-initializer
      (let ([unused (values)]) 42)
      arity #f "")
     (undefined-predicate-argument
      (begin (number? missing-discarded) 42)
      variable "missing-discarded" "")
     (recursive-predicate-argument
      (letrec ([first (begin (number? later) 1)] [later 2]) first)
      variable "later" "")
     (recursive-discarded-read
      (letrec ([first (begin later 1)] [later 2]) first)
      variable "later" "")
     (recursive-read-in-called-function
      (letrec ([probe (lambda () (list (begin (number? later) 42)))]
               [first (probe)]
               [later 2])
        first)
      variable "later" "")
     (missing-predicate-argument
      (begin (number?) 42)
      arity "number?" "")
     (extra-predicate-argument
      (begin (pair? 1 2) 42)
      arity "pair?" "")
     (missing-equality-argument
      (begin (eq? 1) 42)
      arity "eq?" ""))))

;; Each successful expression has an explicit expected result.
(define successes
  '((valid-selectors
     (begin (car '(1)) (cdr '(1)) (length '(1))
            (vector-ref '#(2) 0) (string-ref "x" 0) (bytes-ref #"x" 0)
            (list-ref '(1) 0) 42)
     42)
    (valid-arithmetic (begin (add1 1) (+ 1 2) 42) 42)
    (predicates-on-parameters
     (apply (lambda (x) (number? x) (pair? x) (not x) (eq? x x) (eqv? x x) 42)
            '(#f))
     42)
    (discarded-values (begin (values 1 2) (values) 42) 42)
    (begin0-values-tail (begin0 42 (values 1 2) (values)) 42)
    (discarded-begin0-values (begin (begin0 (values 1 2) (values)) 42) 42)
    (preserved-begin0-values
     (call-with-values (lambda () (begin0 (values 1 2) (pair? #f))) list)
     (1 2))
    (valid-void (void? (void 1 #f)) #t)
    (predicate-argument-effects
     (let ([events '()])
       (define (mark tag value) (set! events (cons tag events)) value)
       (define result (begin (number? (mark 'argument 1)) (mark 'after 42)))
       (list result (reverse events)))
     (42 (argument after)))
    (begin0-effects
     (let ([events '()])
       (define (mark tag value) (set! events (cons tag events)) value)
       (define result (begin0 (mark 'head 42) (pair? (mark 'tail #f))))
       (list result (reverse events)))
     (42 (head tail)))
    (initialized-recursive-read
     (letrec ([later 2] [first (begin (number? later) 42)]) first)
     42)
    (shadowed-recursive-name
     (letrec ([first (let ([later #f]) (number? later) 42)] [later 2]) first)
     42)
    (primitive-reference (begin (procedure? +) 42) 42)
    (shadowed-predicate-arity
     (let ([number? (lambda () 11)]) (list (number?) 42))
     (11 42))))

;; native-eval : any/c -> any/c
;;   Evaluate an independent native control with js-log mapped to displayln.
(define (native-eval expression)
  (parameterize ([current-namespace (make-base-namespace)])
    (namespace-set-variable-value! 'js-log displayln #t)
    (eval expression)))

;; write-program : path? any/c -> void?
;;   Write a plain WebRacket fixture under local/.
(define (write-program path expression)
  (call-with-output-file path
    (lambda (out) (write expression out) (newline out))
    #:exists 'truncate/replace))

;; compile-program : path? boolean? path? -> (values (or/c integer? exn:fail?) string?)
;;   Capture compilation status or an exception together with diagnostics.
(define (compile-program source simplify? destination)
  (define transcript (open-output-string))
  (define result
    (with-handlers ([exn:fail? values])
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
  (values result (get-output-string transcript)))

;; compile-and-run : path? boolean? path? -> (values integer? string? string?)
;;   Compile a valid fixture and capture its Node execution.
(define (compile-and-run source simplify? destination)
  (define-values (compiled transcript) (compile-program source simplify? destination))
  (when (exn:fail? compiled)
    (display transcript (current-error-port))
    (raise compiled))
  (check-equal? compiled 0 transcript)
  (check-false (string-contains? transcript "WARNING") transcript)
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

;; native-exception-predicate : symbol? -> (any/c -> boolean?)
;;   Select the native exception category expected by a fixture.
(define (native-exception-predicate category)
  (case category
    [(arity)          exn:fail:contract:arity?]
    [(variable)       exn:fail:contract:variable?]
    [(divide-by-zero) exn:fail:contract:divide-by-zero?]
    [else             exn:fail:contract?]))

;; wasm-exception-name : symbol? -> string?
;;   Select the emitted exception structure name expected by a fixture.
(define (wasm-exception-name category)
  (case category
    [(arity)          "exn:fail:contract:arity"]
    [(variable)       "exn:fail:contract:variable"]
    [(divide-by-zero) "exn:fail:contract:divide-by-zero"]
    [else             "exn:fail:contract"]))

;; simplify-datum : any/c positive-integer? -> any/c
;;   Return readable output after the requested number of simplifier runs.
(define (simplify-datum expression iterations)
  (define parsed (parse (unexpand (topexpand (datum->syntax #f expression)))))
  (define simplified
    (for/fold ([ast parsed]) ([_ (in-range iterations)]) (simplify-LFE ast)))
  (unparse-all (unparse-LFE simplified)))

(module+ test
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "discarded-error-~a" 'directory local-root))
  (printf "Discarded error artifacts: ~a\n" work)
  (define success-source (build-path work "successes.rkt"))
  (write-program success-source `(list ,@(map second successes)))
  (define failure-sources
    (for/list ([failure (in-list failures)])
      (cond
        [(eq? (first failure) 'original-repro) repro-path]
        [else
         (define source (build-path work (format "~a.rkt" (first failure))))
         ;; A value context keeps begin expressions inside the simplifier's Expr.
         (write-program source `(displayln ,(second failure)))
         source])))
  (for ([failure (in-list failures)])
    (test-case (format "native ~a" (first failure))
      (define stdout (open-output-string))
      (parameterize ([current-output-port stdout])
        (check-exn
         (lambda (ex)
           (and ((native-exception-predicate (third failure)) ex)
                (or (not (fourth failure))
                    (string-prefix? (exn-message ex) (string-append (fourth failure) ":")))))
         (lambda () (native-eval (second failure)))))
      (check-equal? (get-output-string stdout) (fifth failure))))
  (for ([entry (in-list successes)])
    (test-case (format "native ~a" (first entry))
      (check-equal? (native-eval (second entry)) (third entry))))

  (for* ([iterations (in-list '(1 2))]
         [expression (in-list '((car #f)
                                (pair? (cons (car #f) '()))
                                (car (cons 17 (car #f)))))])
    (test-case (format "generated sequences preserve errors after ~a passes: ~s" iterations expression)
      (define simplified (simplify-datum `((lambda () ,expression 42)) iterations))
      (check-exn exn:fail:contract? (lambda () (native-eval simplified)))))
  (test-case "harmless expressions still disappear"
    (check-equal? (simplify-datum '((lambda () (+ 1 2) 42)) 1) '(quote 42))
    (define simplified (simplify-datum '(lambda (x) (list (begin (number? x) 42))) 1))
    (check-false (member 'number? (flatten simplified)))
    (check-equal? ((native-eval simplified) #f) '(42))
    (check-equal? (simplify-datum '(lambda (x) (let ([unused (pair? x)]) 42)) 1)
                  '(#%expression (λ (x) (quote 42))))
    (check-equal? (simplify-datum '((lambda () (values 1 2) (values) 42)) 1) '(quote 42)))
  (test-case "unproven equality calls are retained"
    (define simplified (simplify-datum '(lambda (x y) (list (begin (equal? x y) 42))) 1))
    (check-not-false (member 'equal? (flatten simplified))))

  (for ([simplify? (in-list '(#f #t))])
    (define mode (if simplify? "simplified" "unsimplified"))
    (define destination (build-path work mode))
    (printf "Checking discarded errors: ~a\n" mode)
    (flush-output)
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
        (check-equal? (substring stdout 0 (caar marker)) (fifth failure))
        (when (fourth failure)
          (check-true (string-contains? stdout
                                       (if (eq? (third failure) 'variable)
                                           (string-append " " (fourth failure) ")")
                                           (string-append (fourth failure) ":")))
                      diagnostic))))
    (define-values (status stdout stderr) (compile-and-run success-source simplify? destination))
    (check-equal? status 0 (string-append stdout stderr))
    (define results (read (open-input-string stdout)))
    (check-equal? (length results) (length successes))
    (for ([entry (in-list successes)] [result (in-list results)])
      (test-case (format "~a ~a" mode (first entry))
        (check-equal? result (third entry))))))
