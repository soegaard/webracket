#lang racket/base

;; Host-side checks: WebRacket fixtures have no exception handlers.
;; Run with: racket -S pkgs -l raco -- test test/scc-pruning-regression.rkt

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
                  parse unexpand simplify-LFE flatten-topbegin infer-names
                  convert-quotations explicit-begin explicit-case-lambda
                  α-rename/prepare α-rename/finish uncover-assigned!
                  lower-letrec-values unparse-all unparse-LFE2+ current-assigned-analysis)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-letrec-strategy))

(define-runtime-path repo-root "..")
(define-runtime-path arity-repro-path "repro-scc-binding-arity.rkt")
(define-runtime-path error-repro-path "repro-scc-initializer-error.rkt")

;; Each failure contains its label, expression, exception category, error source,
;; and output preceding the exception. js-log exposes effects immediately.
(define failures
  (append
   (list (list 'original-arity (second (call-with-input-file arity-repro-path read)) 'arity #f "")
         (list 'original-error (second (call-with-input-file error-repro-path read)) 'contract '+ ""))
   '((zero-bindings-one-value (letrec-values ([() 1]) 42) arity #f "")
     (zero-bindings-many-values (letrec-values ([() (values 1 2)]) 42) arity #f "")
     (one-binding-zero-values (letrec-values ([(x) (values)]) 42) arity #f "")
     (one-binding-many-values (letrec-values ([(x) (values 1 2)]) 42) arity #f "")
     (many-bindings-zero-values (letrec-values ([(x y) (values)]) 42) arity #f "")
     (many-bindings-too-many-values (letrec-values ([(x y) (values 1 2 3)]) 42) arity #f "")
     (many-bindings-one-lambda (letrec-values ([(f g) (lambda () 1)]) 42) arity #f "")
     (zero-bindings-one-case-lambda
      (letrec-values ([() (case-lambda [() 1] [(x) x])]) 42) arity #f "")
     (begin-wrong-count
      (letrec-values ([(x y) (begin (values 1 2) 1)]) 42) arity #f "")
     (begin0-wrong-count
      (letrec-values ([(x y) (begin0 1 (values 1 2))]) 42) arity #f "")
     (conditional-wrong-count
      (letrec-values ([(x y) (if #t (values 1) (values 2 3))]) 42) arity #f "")
     (conditional-test-many-values
      (letrec ([unused (if (values 1 2) 7 7)]) 42) arity #f "")
     (conditional-test-zero-values
      (letrec ([unused (if (values) 7 7)]) 42) arity #f "")
     (predicate-argument-many-values
      (letrec ([unused (number? (values 1 2))]) 42) arity #f "")
     (void-argument-zero-values
      (letrec ([unused (void (values))]) 42) arity #f "")
     (values-argument-many-values
      (letrec ([unused (values (values 1 2))]) 42) arity #f "")
     (primitive-argument-count
      (letrec ([unused (number? 1 2)]) 42) arity number? "")
     (selector-error (letrec ([unused (car #f)]) 42) contract car "")
     (arithmetic-error (letrec ([unused (add1 #f)]) 42) contract add1 "")
     (bounds-error (letrec ([unused (vector-ref '#(1) 2)]) 42) contract vector-ref "")
     (nested-primitive-error
      (letrec ([unused (number? (+ #f 1))]) 42) contract + "")
     (unknown-call
      (letrec ([unused (apply (lambda () (js-log "call") (+ #f 1)) '())]) 42)
      contract + "call\n")
     (undefined-namespace-read
      (letrec ([unused missing-scc-pruning]) 42) variable missing-scc-pruning "")
     (forward-read (letrec ([unused later] [later 1]) 42) variable later "")
     (nested-forward-read
      (letrec ([first (letrec ([unused later]) 1)] [later 2]) 42) variable later "")
     (mutual-dependency-read
      (letrec ([first (number? later)] [later (lambda () first)]) 42) variable later "")
     (mutual-closure-prefix-error
      (letrec ([f (begin (number? (values 1 2)) (lambda () g))]
               [g (lambda () f)])
        42)
      arity #f "")
     (initializer-order
      (letrec ([first (begin (js-log "before") 1)]
               [unused (+ #f 1)]
               [last (begin (js-log "after") 2)])
        (js-log "body"))
      contract + "before\n")
     (arity-stops-later-initializers
      (letrec-values ([(before) (begin (js-log "before") 1)]
                     [(x y) 1]
                     [(after) (js-log "after")])
        (js-log "body"))
      arity #f "before\n")
     (begin0-tail-before-arity
      (letrec-values ([(x y) (begin0 1 (js-log "tail"))]) (js-log "body"))
      arity #f "tail\n")
     (shadowed-predicate
      (let ([number? (lambda (x) (js-log "call") (+ #f 1))])
        (letrec ([unused (number? 1)]) 42))
      contract + "call\n")
     (shadowed-values
      (let ([values (lambda (x) (js-log "call") (car #f))])
        (letrec ([unused (values 1)]) 42))
      contract car "call\n"))))

;; These harmless, correctly sized bindings should disappear under SCC lowering.
(define removable
  '((literal (letrec ([unused 1]) 42))
    (zero-values (letrec-values ([() (values)]) 42))
    (many-values (letrec-values ([(x y) (values 1 2)]) 42))
    (predicate (letrec ([unused (number? #f)]) 42))
    (void (letrec ([unused (void 1 #f)]) 42))
    (predicate-values-argument (letrec ([unused (pair? (values #f))]) 42))
    (begin-prefix-values
     (letrec-values ([(x y) (begin (values) (values 1 2 3) (values 4 5))]) 42))
    (begin0-tail-values
     (letrec-values ([(x y) (begin0 (values 1 2) (values) (values 3 4 5))]) 42))
    (conditional-values
     (letrec-values ([(x y) (if #t (values 1 2) (values 3 4))]) 42))
    (unused-lambda (letrec ([f (lambda () (car #f))]) 42))
    (unused-case-lambda (letrec ([f (case-lambda [() (f)] [(x) (car x)])]) 42))
    (unused-mutual-closures (letrec ([f (lambda () (g))] [g (lambda () (f))]) 42))
    (unused-multiple-closures
     (letrec-values ([(f g) (values (lambda () (g)) (lambda () (f)))]) 42))))

;; Each successful expression has an explicit expected result.
(define successes
  (append
   (for/list ([entry (in-list removable)]) (append entry '(42)))
   '((conditional-matching-branch
      (letrec-values ([(x y) (if #f (values 1) (values 2 3))]) 42) 42)
     (live-dependency
      (letrec ([x 7] [f (lambda () x)] [unused 3]) (f)) 7)
     (initialized-read (letrec ([x 7] [unused (number? x)]) x) 7)
     (mutual-closures-used
      (letrec ([f (lambda (n) (if (zero? n) 7 (g (sub1 n))))]
               [g (lambda (n) (f n))])
        (f 3)) 7)
     (effects-in-unused-initializers
      (let ([events '()])
        (define (mark tag value) (set! events (cons tag events)) value)
        (define result
          (letrec ([first (mark 'first 1)] [second (mark 'second 2)]) (mark 'body 42)))
        (list result (reverse events)))
      (42 (first second body)))
     (begin0-initializer-effects
      (let ([events '()])
        (define (mark tag value) (set! events (cons tag events)) value)
        (define result
          (letrec-values ([(x y) (begin0 (values 1 2) (mark 'tail 3))]) (mark 'body 42)))
        (list result (reverse events)))
      (42 (tail body)))
     (shadowed-predicate-effects
      (let ([hits 0])
        (let ([number? (lambda (x) (set! hits (add1 hits)) #t)])
          (letrec ([unused (number? 1)]) hits))) 1)
     (assigned-binding-read
      (letrec ([x 1] [update (lambda () (set! x 2))]) (update) x) 2))))

;; Assignment targets must retain bindings even when there are no value reads.
(define assignment-successes
  '((assignment-only (letrec ([x 1]) (set! x 2) 42) 42)
    (multiple-assignment-only
     (letrec-values ([(x y) (values 1 2)]) (set! x 3) (set! y 4) 42) 42)
    (assignment-through-closure
     (letrec ([x 1] [update (lambda () (set! x 2))]) (update) 42) 42)))

;; native-eval : any/c -> any/c
;;   Evaluate an independent native control with js-log mapped to displayln.
(define (native-eval expression)
  (parameterize ([current-namespace (make-base-namespace)])
    (namespace-set-variable-value! 'js-log displayln #t)
    (eval expression)))

;; check-native-failure : list? -> void?
;;   Check an exception's category, source, and preceding effects.
(define (check-native-failure failure)
  (define stdout (open-output-string))
  (parameterize ([current-output-port stdout])
    (check-exn
     (lambda (ex)
       (and ((case (third failure)
               [(arity) exn:fail:contract:arity?]
               [(variable) exn:fail:contract:variable?]
               [else exn:fail:contract?])
             ex)
            (or (not (fourth failure))
                (string-contains? (exn-message ex) (format "~a" (fourth failure))))
            (or (not (eq? (first failure) 'original-arity))
                (and (regexp-match? #rx"expected: +2" (exn-message ex))
                     (regexp-match? #rx"received: +1" (exn-message ex))))))
     (lambda () (native-eval (second failure)))))
  (check-equal? (get-output-string stdout) (fifth failure)))

;; write-program : path? any/c -> void?
;;   Write a plain WebRacket fixture under local/.
(define (write-program path expression)
  (call-with-output-file path
    (lambda (out) (write expression out) (newline out))
    #:exists 'truncate/replace))

;; compile-and-run : path? symbol? boolean? path? -> (values integer? string? string?)
;;   Compile a fixture with the selected lowering and capture its Node execution.
(define (compile-and-run source strategy simplify? destination)
  (define transcript (open-output-string))
  (define compiled
    (parameterize ([current-directory repo-root]
                   [current-output-port transcript]
                   [current-error-port transcript])
      (run-webracket-cli-command
       (parse-webracket-cli
        (list->vector
         (append (list "--no-stdlib" "--no-io-format-provider" "--no-split-runtime"
                       (format "--letrec-~a" strategy) "--dest" (path->string destination))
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

;; lower-datum : any/c boolean? -> any/c
;;   Inspect SCC lowering after the normal prerequisite passes.
(define (lower-datum expression simplify?)
  (define parsed (parse (unexpand (topexpand (datum->syntax #f expression)))))
  (define input  (if simplify? (simplify-LFE parsed) parsed))
  (define named (infer-names (flatten-topbegin input)))
  (define ecl   (explicit-case-lambda (explicit-begin (convert-quotations named))))
  (define-values (prepared environment) (α-rename/prepare ecl))
  (define renamed (α-rename/finish prepared environment))
  (define lowered
    (parameterize ([current-letrec-strategy 'scc]
                   [current-assigned-analysis (uncover-assigned! renamed)])
      (lower-letrec-values renamed)))
  (unparse-all (unparse-LFE2+ lowered)))

(module+ test
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "scc-pruning-~a" 'directory local-root))
  (printf "SCC pruning artifacts: ~a\n" work)
  (define success-source (build-path work "successes.rkt"))
  (write-program success-source `(list ,@(map second successes)))
  (define assignment-sources
    (for/list ([entry (in-list assignment-successes)])
      (define source (build-path work (format "~a.rkt" (first entry))))
      (write-program source (second entry))
      source))
  (define failure-sources
    (for/list ([failure (in-list failures)])
      (case (first failure)
        [(original-arity) arity-repro-path]
        [(original-error) error-repro-path]
        [else
         (define source (build-path work (format "~a.rkt" (first failure))))
         (write-program source `(displayln ,(second failure)))
         source])))
  (for ([entry (in-list (append successes assignment-successes))])
    (test-case (format "native ~a" (first entry))
      (check-equal? (native-eval (second entry)) (third entry))))
  (for ([failure (in-list failures)])
    (test-case (format "native ~a" (first failure))
      (check-native-failure failure)))

  (for* ([simplify? (in-list '(#f #t))] [entry (in-list removable)])
    (test-case (format "SCC removes ~a, simplify ~a" (first entry) simplify?)
      (check-equal? (lower-datum (second entry) simplify?) '(topbegin (quote 42)))))

  (for* ([strategy (in-list '(basic waddell scc))] [simplify? (in-list '(#f #t))])
    (define mode (format "~a-~a" strategy (if simplify? "simplified" "unsimplified")))
    (define destination (build-path work mode))
    (printf "Checking SCC pruning: ~a\n" mode)
    (flush-output)
    (test-case (format "~a successful initializers" mode)
      (define-values (status stdout stderr)
        (compile-and-run success-source strategy simplify? destination))
      (check-equal? status 0 (string-append stdout stderr))
      (define results (read (open-input-string stdout)))
      (check-equal? (length results) (length successes))
      (for ([entry (in-list successes)] [result (in-list results)])
        (check-equal? result (third entry) (format "~a" (first entry)))))
    (for ([entry (in-list assignment-successes)] [source (in-list assignment-sources)])
      (test-case (format "~a ~a" mode (first entry))
        (define-values (status stdout stderr)
          (compile-and-run source strategy simplify? destination))
        (check-equal? status 0 (string-append stdout stderr))
        (check-equal? (read (open-input-string stdout)) (third entry))))
    (for ([failure (in-list failures)] [source (in-list failure-sources)])
      (test-case (format "~a ~a" mode (first failure))
        (define-values (status stdout stderr)
          (compile-and-run source strategy simplify? destination))
        (define diagnostic (string-append stdout stderr))
        (check-not-equal? status 0 diagnostic)
        (define marker
          (regexp-match-positions
           (case (third failure)
             [(arity) #rx"#\\(struct exn:fail:contract:arity "]
             [(variable) #rx"#\\(struct exn:fail:contract:variable "]
             [else #rx"#\\(struct exn:fail:contract "])
           stdout))
        (check-not-false marker diagnostic)
        (check-equal? (substring stdout 0 (caar marker)) (fifth failure))
        (when (fourth failure)
          (check-true (string-contains? stdout (format "~a" (fourth failure))) diagnostic))
        (when (eq? (first failure) 'original-arity)
          (check-regexp-match #rx"expected: +2" stdout)
          (check-regexp-match #rx"received: +1" stdout))))))
