#lang racket/base

;; Host-side checks: WebRacket fixtures have no exception handlers.
;; Run with: racket -S pkgs -l raco -- test test/cc-use-context-regression.rkt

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
                  parse unexpand flatten-topbegin infer-names convert-quotations
                  explicit-begin explicit-case-lambda α-rename uncover-assigned!
                  lower-letrec-values assignment-conversion categorize-applications
                  anormalize closure-conversion-analysis variable-error-name
                  reset-counter! current-assigned-analysis)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-enable-cc-analysis? current-letrec-strategy))

(define-runtime-path repo-root "..")
(define-runtime-path repro-path "repro-case-lambda-escape.rkt")
(define repro (call-with-input-file repro-path read))

;; Each case contains a label, an expression, and its expected native result.
(define cases
  (cons
   (list 'original-repro (second repro) #t)
   '((call-returned-function
      (let ([f (lambda () 42)])
        (let ([g ((case-lambda [() f] [(x) f]))]) (g)))
      42)
     (returned-identity
      (let ([f (lambda () 42)])
        (eq? f ((case-lambda [() f] [(x) f]))))
      #t)
     (captured-value
      (apply (lambda (captured)
               (let ([f (lambda (x) (+ captured x))])
                 (let ([g ((case-lambda [() f] [(x) f]))]) (g 2))))
             '(40))
      42)
     (captured-mutation
      (let ([n 40])
        (let ([f (lambda () (set! n (add1 n)) n)])
          (let ([g ((case-lambda [() f] [(x) f]))]) (list (g) (g)))))
      (41 42))
     (returned-case-lambda
      (let ([f (case-lambda [() 42] [(x) (+ 40 x)])])
        (let ([g ((case-lambda [() f] [(x) f]))])
          (list (procedure? g) (g) (g 2))))
      (#t 42 42))
     (fixed-one-arm
      (let ([f (lambda () 42)])
        (let ([g ((case-lambda [() f] [(x) f]) 7)]) (g)))
      42)
     (fixed-two-arm
      (let ([f (lambda () 42)])
        (let ([g ((case-lambda [() f] [(x y) f]) 7 8)]) (g)))
      42)
     (rest-arm
      (let ([f (lambda () 42)])
        (let ([g ((case-lambda [() f] [xs f]) 7 8 9)]) (g)))
      42)
     (dotted-arm
      (let ([f (lambda () 42)])
        (let ([g ((case-lambda [() f] [(x . xs) f]) 7 8 9)]) (g)))
      42)
     (primitive-argument
      (let ([f (lambda () 42)])
        ((case-lambda [() (procedure? f)] [(x) (procedure? f)])))
      #t)
     (function-argument
      (let ([f (lambda () 42)] [accept (lambda (p) (procedure? p))])
        ((case-lambda [() (accept f)] [(x) (accept f)])))
      #t)
     (stored-in-list
      (let ([f (lambda () 42)])
        (procedure? (car ((case-lambda [() (list f)] [(x) (list f)])))))
      #t)
     (stored-in-box
      (let ([f (lambda () 42)])
        (let ([saved ((case-lambda [() (box f)] [(x) (box f)]))])
          ((unbox saved))))
      42)
     (assignment-value
      (let ([saved #f] [f (lambda () 42)])
        ((case-lambda [() (set! saved f)] [(x) (set! saved f)]))
        (saved))
      42)
     (conditional-value
      (let ([f (lambda () 42)])
        (procedure? ((case-lambda [() (if #t f #f)] [(x) f]))))
      #t)
     (begin-value
      (let ([f (lambda () 42)])
        (procedure? ((case-lambda [() (begin (void) f)] [(x) f]))))
      #t)
     (begin0-value
      (let ([f (lambda () 42)])
        (procedure? ((case-lambda [() (begin0 f (void))] [(x) f]))))
      #t)
     (multiple-values
      (let ([f (lambda () 42)])
        (let-values ([(g h) ((case-lambda [() (values f f)] [(x) (values f f)]))])
          (list (procedure? g) (eq? g h) (g))))
      (#t #t 42))
     (nested-lambda
      (let ([f (lambda () 42)])
        (let ([get ((case-lambda [() (lambda () f)] [(x) (lambda () f)]))])
          (let ([g (get)]) (g))))
      42)
     (nested-case-lambda
      (let ([f (lambda () 42)])
        (procedure? ((case-lambda
                       [() ((case-lambda [() f] [(x) f]))]
                       [(x) f]))))
      #t)
     (mixed-call-and-return
      (let ([f (lambda () 42)])
        (let ([g ((case-lambda [() f] [(x) (f)]))]) (g)))
      42)
     (direct-calls-only
      (let ([f (lambda () 42)])
        ((case-lambda [() (f)] [(x) (f)])))
      42)
     (fixed-arity-mismatch
      (with-handlers ([exn:fail:contract:arity? (lambda (e) (exn-message e))])
        (let ([f (lambda (x) x)]) (f)))
      "f: arity mismatch;\n the expected number of arguments does not match the given number\n  expected: 1\n  given: 0")
     (rest-arity-mismatch
      (with-handlers ([exn:fail:contract:arity? (lambda (e) (exn-message e))])
        (let ([f (lambda (x y . rest) rest)]) (f 1)))
      "f: arity mismatch;\n the expected number of arguments does not match the given number\n  expected: at least 2\n  given: 1")
     (rest-arity-match
      (let ([f (lambda (x y . rest) rest)]) (list (f 1 2) (f 1 2 3)))
      (() (3)))
     (operator-argument-boundary
      (let ([f (lambda () 42)])
        ((case-lambda [(p) (p)] [(p q) (p)]) f))
      42)
     (shadowed-formals
      (let ([f (lambda () 42)])
        (list (f) ((case-lambda [(f) (f)] [(f x) (f)]) (lambda () 7))))
      (42 7))
     (nested-direct-calls
      (let ([f (lambda () 42)])
        ((case-lambda
           [() ((lambda () (f)))]
           [(x) ((case-lambda [() (f)] [(y) (f)]))])))
      42))))

;; native-eval : any/c -> any/c
;;   Evaluate a fixture independently with native Racket.
(define (native-eval expression)
  (parameterize ([current-namespace (make-base-namespace)])
    (eval expression)))

;; binding-facts : any/c symbol? -> list?
;;   Inspect unsimplified classification and call sites for one source binder.
(define (binding-facts expression name)
  (reset-counter!)
  (define stx    (if (syntax? expression) expression (datum->syntax #f expression)))
  (define parsed (parse (unexpand (topexpand stx))))
  (define named  (infer-names (flatten-topbegin parsed)))
  (define ecl    (explicit-case-lambda (explicit-begin (convert-quotations named))))
  (define ar     (α-rename ecl))
  (define ua     (uncover-assigned! ar))
  (define ac
    (parameterize ([current-assigned-analysis ua]
                   [current-letrec-strategy 'basic])
      (assignment-conversion (lower-letrec-values ar))))
  (define an (anormalize (categorize-applications ac)))
  (define-values (_ast _free abs kinds sites candidates disqualified binders _extended _callees)
    (parameterize ([current-enable-cc-analysis? #t])
      (closure-conversion-analysis an)))
  (define matches
    (for/list ([ab (in-list abs)]
               #:do [(define binder (hash-ref binders ab #f))]
               #:when (and binder (eq? (variable-error-name binder) name)))
      (list (hash-ref kinds ab)
            (hash-ref candidates ab #f)
            (hash-ref disqualified ab #f)
            (hash-ref sites ab '()))))
  (check-equal? (length matches) 1 (format "binder ~a" name))
  (car matches))

;; write-program : path? any/c -> void?
;;   Write a plain WebRacket fixture under local/.
(define (write-program path expression)
  (call-with-output-file path
    (lambda (out) (write expression out) (newline out))
    #:exists 'truncate/replace))

;; compile-and-run : path? boolean? boolean? path? -> (values integer? string? string?)
;;   Capture compilation and Node execution with independent optimization flags.
(define (compile-and-run source cc? simplify? destination)
  (define transcript (open-output-string))
  (define compiled
    (parameterize ([current-directory repo-root]
                   [current-output-port transcript]
                   [current-error-port transcript])
      (run-webracket-cli-command
       (parse-webracket-cli
        (list->vector
         (append (list "--no-stdlib" "--no-io-format-provider" "--no-split-runtime"
                       "--dest" (path->string destination))
                 (if cc? '("--enable-cc-analysis") '())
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

(module+ test
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "cc-use-context-~a" 'directory local-root))
  (printf "Closure use-context artifacts: ~a\n" work)
  (define sources
    (for/list ([entry (in-list cases)])
      (cond
        [(eq? (first entry) 'original-repro) repro-path]
        [else
         (define source (build-path work (format "~a.rkt" (first entry))))
         (write-program source (second entry))
         source])))

  (for ([entry (in-list cases)])
    (test-case (format "native ~a" (first entry))
      (check-equal? (native-eval (second entry)) (third entry))))

  ;; Check classification before simplification can remove the triggering shape.
  (for ([spec (in-list '((original-repro trivial-closed #t 0)
                         (captured-value closed #t 0)
                         (primitive-argument trivial-closed #t 0)
                         (function-argument trivial-closed #t 0)
                         (stored-in-list trivial-closed #t 0)
                         (assignment-value trivial-closed #t 0)
                         (multiple-values trivial-closed #t 0)
                         (nested-lambda trivial-closed #t 0)
                         (nested-case-lambda trivial-closed #t 0)
                         (mixed-call-and-return trivial-closed #t 1)
                         (direct-calls-only direct #f 2)
                         (fixed-arity-mismatch trivial-closed #t 1)
                         (rest-arity-mismatch trivial-closed #t 1)
                         (rest-arity-match direct #f 2)
                         (operator-argument-boundary trivial-closed #t 0)
                         (shadowed-formals direct #f 1)
                         (nested-direct-calls direct #f 3)))])
    (test-case (format "classification ~a" (first spec))
      (define facts (binding-facts (second (assq (first spec) cases)) 'f))
      (check-equal? (take facts 3) (list (second spec) #t (third spec)))
      (check-equal? (length (fourth facts)) (fourth spec))))

  (test-case "mixed use records only the actual inner call site"
    (define input
      (open-input-string
       "(let ([f (lambda () 42)])\n  ((case-lambda\n     [() (f)]\n     [(x) f])))"))
    (port-count-lines! input)
    (define facts (binding-facts (read-syntax 'call-site-repro input) 'f))
    (check-equal? (take facts 3) '(trivial-closed #t #t))
    (check-equal? (map syntax-line (fourth facts)) '(3)))

  (for* ([cc? (in-list '(#f #t))] [simplify? (in-list '(#f #t))])
    (define mode (format "cc-~a-~a" (if cc? "on" "off")
                         (if simplify? "simplified" "unsimplified")))
    (define destination (build-path work mode))
    (printf "Checking closure use context: ~a\n" mode)
    (flush-output)
    (for ([entry (in-list cases)] [source (in-list sources)])
      (test-case (format "~a ~a" mode (first entry))
        (define-values (status stdout stderr)
          (compile-and-run source cc? simplify? destination))
        (check-equal? status 0 (string-append stdout stderr))
        (define input (open-input-string stdout))
        ;; Top-level strings are displayed without quotes, including newlines.
        (define expected (third entry))
        (check-equal? (if (string? expected)
                          (string-trim (port->string input))
                          (read input))
                      expected)
        (check-equal? (string-trim (port->string input))
                      (if (eq? (first entry) 'original-repro) "#<void>" ""))))))
