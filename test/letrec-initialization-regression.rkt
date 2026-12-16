#lang racket/base

;; Host-side regression runner. Failing WebRacket programs have no handlers;
;; their exit status, diagnostic, and side effects are checked here.
;; Run with: racket -S pkgs -l raco -- test test/letrec-initialization-regression.rkt

(require racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo-root "..")
(define-runtime-path repro-path "repro-letrec-forward-read.rkt")

;; Each failure has a label, expression, expected variable, operation, and stdout.
;; js-log makes side effects visible even when an uncaught exception prevents
;; the Node host from returning the program's buffered current-output-port.
(define failures
  (list
   (list 'forward-repro (call-with-input-file repro-path read) 'y 'read "")
   (list 'self-read '(letrec ([x x]) x) 'x 'read "")
   (list 'readiness-resets-on-loop-entry
         '(let loop ([first? #t])
            (letrec ([x (if first? 42 x)])
              (if first? (loop #f) x)))
         'x 'read "")
   (list 'unused-forward-read '(letrec ([x y] [y 1]) y) 'y 'read "")
   ;; A sequential initializer reaches a later binding through two lambdas.
   (list 'transitive-forward-read
         '(letrec ([first (lambda () (second))]
                   [second (lambda () later)]
                   [unused (first)]
                   [later 42])
            later)
         'later 'read "")
   (list 'closure-read
         '(letrec ([get (lambda () y)] [x (get)] [y 1]) x)
         'y 'read "")
   (list 'nested-closure-read
         '(letrec ([get (lambda () (lambda () y))] [x ((get))] [y 1]) x)
         'y 'read "")
   (list 'case-lambda-read
         '(letrec ([get (case-lambda [() y] [(ignored) y])] [x (get)] [y 1]) x)
         'y 'read "")
   (list 'multiple-value-read
         '(letrec-values ([(x y) (values 1 z)] [(z) 2]) (list x y z))
         'z 'read "")
   (list 'multiple-value-self-read
         '(letrec-values ([(x y) (values 1 x)]) (list x y))
         'x 'read "")
   (list 'read-stops-initializers
         '(letrec ([x (begin (js-log "before") y)]
                   [y (begin (js-log "after") 1)])
            x)
         'y 'read "before\n")
   (list 'assignment-before-initialization
         '(letrec ([x (begin (set! x 1) 2)]) x)
         'x 'assign "")
   (list 'assignment-evaluates-rhs-first
         '(letrec ([x (begin (set! x (begin (js-log "rhs") 1)) 2)]) x)
         'x 'assign "rhs\n")
   (list 'assignment-rhs-read-first
         '(letrec ([x (begin (set! x y) 2)] [y 1]) x)
         'y 'read "")
   (list 'shadowed-error-name
         '(let ([y 9]) (letrec ([x y] [y 1]) x))
         'y 'read "")
   (list 'name-containing-dot
         '(letrec ([x x.1] [x.1 1]) x)
         'x.1 'read "")
   (list 'multiple-value-arity
         '(letrec-values ([(x y) (values 1)] [(z) x]) z)
         #f 'arity "")
   (list 'mutable-initializer-zero-values
         '(let ([x (values)]) (set! x 3) x)
         #f 'arity "")
   (list 'mutable-initializer-many-values
         '(let ([x (values 1 2)]) (set! x 3) x)
         #f 'arity "")
   (list 'assignment-arity-before-readiness
         '(letrec ([x (begin (set! x (values 1 2)) 3)]) x)
         #f 'arity "")))

;; Successful cases return booleans, including initialized unsafe-undefined.
(define successes
  (list
   ;; The outer binding is already live after the body. Assimilation must
   ;; still see the nested binders, including the shadowing initializer.
   '(equal? (let ([x 40])
              (letrec ([get (let-values ([(x) (+ x 1)] [(inc) (lambda (n) (+ 1 n))])
                              (lambda () (inc x)))])
                (list (get) x)))
            '(42 40))
   ;; Neither the empty group nor a write alone should count as a read.
   '(equal? (let ([events '()])
              (letrec-values ([() (begin (set! events (cons 1 events)) (values))]
                              [(x) 0]
                              [(save) (lambda () (set! x 42))])
                (save)
                (set! events (cons 2 events))
                events))
            '(2 1))
   '(equal? (letrec ([get (letrec ([even (lambda (n) (if (= n 0) #t (odd (- n 1))))]
                                   [odd (lambda (n) (if (= n 0) #f (even (- n 1))))])
                            even)])
              (list (get 3) (get 4)))
            '(#f #t))
   ;; Repeated reads must not stop collection before a later case or RHS.
   '(equal? (letrec ([read (case-lambda [() (+ x x)] [(x) (+ x y)])]
                     [copy (lambda () (begin0 z (set! z (+ z y))))]
                     [x 20] [y 2] [z 40])
              (list (read) (read 40) (copy) (copy)))
            '(40 42 40 42))
   ;; The outer binding is referenced only by an assignment's RHS. A nested
   ;; binding with the same spelling must not hide that dependency.
   '(equal? (let ([result 0])
              (letrec ([x 41]
                       [save (lambda ()
                               (set! result (let ([x (+ x 1)]) x)))])
                (save)
                result))
            42)
   '(equal? (letrec ([x 1] [y (+ x 1)]) y) 2)
   '(equal? (letrec ([get (lambda () x)] [x 42]) (get)) 42)
   '(equal? (letrec ([get (lambda () (lambda () x))] [x 42]) ((get))) 42)
   '(equal? (letrec ([get (case-lambda [() x] [(n) (+ x n)])] [x 42])
              (list (get) (get 1)))
            '(42 43))
   '(equal? (letrec ([even? (lambda (n) (if (= n 0) #t (odd? (- n 1))))]
                    [odd? (lambda (n) (if (= n 0) #f (even? (- n 1))))])
              (list (even? 4) (odd? 5)))
            '(#t #t))
   '(equal? (letrec ([get (lambda () x)] [x 1]) (set! x 2) (get)) 2)
   '(equal? (let-values ([(x y) (values 10 20)])
              (define (read-both) (list x y))
              (define (assign! rhs)
                (with-handlers ([exn:fail:contract:arity? (lambda (_) (read-both))])
                  (set! x (rhs))
                  (read-both)))
              (list (assign! (lambda () (set! y (add1 y)) (values)))
                    (assign! (lambda () (set! y (add1 y)) (values 1 2)))
                    (assign! (lambda () (+ x y)))))
            '((10 21) (10 22) (32 22)))
   '(equal? (letrec-values ([(get x) (values (lambda () x) 42)]) (get)) 42)
   '(equal? (letrec ([get (lambda () x)]
                    [x (let ([x 3]) (set! x 4) x)])
              (list ((lambda (x) x) 9) (get)))
            '(9 4))
   '(eq? (let ([x unsafe-undefined]) (set! x unsafe-undefined) x) unsafe-undefined)
   '(eq? (letrec ([x unsafe-undefined]) x) unsafe-undefined)
   '(equal? (letrec ([x unsafe-undefined]
                     [y (begin (set! x 42) x)])
              (list x y))
            '(42 42))
   '(eq? (letrec ([get (lambda () x)] [x unsafe-undefined]) (get)) unsafe-undefined)
   '(eq? (letrec ([get (lambda () x)] [x 1]) (set! x unsafe-undefined) (get))
         unsafe-undefined)
   '(eq? (letrec-values ([(get x) (values (lambda () x) unsafe-undefined)]) (get))
         unsafe-undefined)
   '(equal? (let ([events '()])
              (letrec-values ([(get x) (begin (set! events (cons 'first events))
                                              (values (lambda () x) 1))]
                              [(y) (begin (set! events (cons 'second events)) (+ x 1))])
                (list (get) y (reverse events))))
            '(1 2 (first second)))))

;; native-eval : any/c -> any/c
;;   Evaluate a case in an independent Racket namespace with the unsafe constant.
(define (native-eval expression)
  (parameterize ([current-namespace (make-base-namespace)])
    (namespace-require 'racket/unsafe/undefined)
    (namespace-set-variable-value! 'js-log displayln #t)
    (eval expression)))

;; write-program : path? any/c -> void?
;;   Write one expression as a plain WebRacket input program.
(define (write-program path expression)
  (call-with-output-file path
    (lambda (out) (write expression out) (newline out))
    #:exists 'truncate/replace))

;; compile-case : path? symbol? path? -> path?
;;   Compile a fixture with one lowering strategy and return its Node host path.
(define (compile-case source strategy destination)
  (define transcript (open-output-string))
  (define status
    (parameterize ([current-directory repo-root]
                   [current-output-port transcript]
                   [current-error-port transcript])
      (run-webracket-cli-command
       (parse-webracket-cli
        (vector "--no-stdlib" "--no-io-format-provider" "--no-split-runtime"
                (format "--letrec-~a" strategy)
                "--dest" (path->string destination) (path->string source))))))
  (check-equal? status 0 (get-output-string transcript))
  (build-path destination (path-replace-extension (file-name-from-path source) ".js")))

;; run-node : path? -> (values exact-integer? string? string?)
;;   Capture a compiled program's exit status and separate output streams.
(define (run-node host)
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-directory repo-root]
                   [current-output-port stdout]
                   [current-error-port stderr])
      (system*/exit-code (find-executable-path "node") host)))
  (values status (get-output-string stdout) (get-output-string stderr)))

(module+ test
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "letrec-initialization-~a" 'directory local-root))
  (printf "Letrec initialization artifacts: ~a\n" work)
  (define success-source (build-path work "successes.rkt"))
  (write-program success-source `(list ,@successes))

  (test-case "native successful initialization cases"
    (for ([expression (in-list successes)] [index (in-naturals)])
      (check-true (native-eval expression) (format "success case ~a" index))))

  (for ([failure (in-list failures)])
    (define label      (first failure))
    (define expression (second failure))
    (define name       (third failure))
    (define operation  (fourth failure))
    (define expected   (fifth failure))
    (test-case (format "native ~a" label)
      (define stdout (open-output-string))
      (parameterize ([current-output-port stdout])
        (check-exn (lambda (ex)
                     (if (eq? operation 'arity)
                         (exn:fail:contract:arity? ex)
                         (and (exn:fail:contract:variable? ex)
                              (eq? (exn:fail:contract:variable-id ex) name))))
                   (lambda () (native-eval expression))))
      (check-equal? (get-output-string stdout) expected))
    (write-program (build-path work (format "~a.rkt" label)) expression))

  (for ([strategy (in-list '(basic waddell scc))])
    (printf "Checking letrec initialization with ~a lowering\n" strategy)
    (flush-output)
    (define destination (build-path work (symbol->string strategy)))
    (test-case (format "~a successful initialization cases" strategy)
      (define host (compile-case success-source strategy destination))
      (define-values (status stdout stderr) (run-node host))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (make-list (length successes) #t)))
    (for ([failure (in-list failures)])
      (define label     (first failure))
      (define name      (third failure))
      (define operation (fourth failure))
      (define expected  (fifth failure))
      (test-case (format "~a ~a" strategy label)
        (define source (build-path work (format "~a.rkt" label)))
        (define host (compile-case source strategy destination))
        (define-values (status stdout stderr) (run-node host))
        (define diagnostic (string-append stdout stderr))
        (check-not-equal? status 0 diagnostic)
        ;; The uncaught-exception handler logs the exception on stdout.
        (define marker
          (regexp-match-positions
           (if (eq? operation 'arity)
               #rx"#\\(struct exn:fail:contract:arity "
               #rx"#\\(struct exn:fail:contract:variable ")
           stdout))
        (check-not-false marker diagnostic)
        (check-equal? (substring stdout 0 (caar marker)) expected)
        (when name
          (check-true (string-contains? diagnostic (format "~a:" name)) diagnostic))
        (check-true (string-contains? diagnostic
                                      (case operation
                                        [(assign) "cannot assign before initialization"]
                                        [(arity) "arity mismatch"]
                                        [else "cannot use before initialization"]))
                    diagnostic)))))
