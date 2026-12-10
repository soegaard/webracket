#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require racket/file racket/flonum racket/format racket/port racket/runtime-path racket/system
         rackunit
         "support/primitive-fold-cases.rkt"
         (only-in "../pkgs/webracket-lib/compiler/assembler.rkt" node-executable runtime wat->wasm)
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" comp)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-enable-simplify? current-split-runtime?)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm.rkt"
                  split-runtime-modules-core-module split-runtime-modules-program))

(define-runtime-path repo "..")
(define expected
  '((#t #t #f #f #f #f #f #f)
    (#f #t #f #f #f #f #f #f)
    (#f #f #t #t #f #f #f #f)
    (#f #f #f #t #f #f #f #f)
    (#f #f #f #f #t #f #f #f)))

;; probe-forms : (or/c #f list?) -> list?
;;   Exercise both immediate literal calls and calls through a procedure value.
(define (probe-forms flvector-expression)
  (define inputs
    (for/list ([input (in-list literal-type-fold-inputs)])
      (if (and flvector-expression (flvector? input)) flvector-expression `(quote ,input))))
  `((define (call-value pred v) (pred v))
    (displayln
     (list ,@(for/list ([name (in-list literal-type-fold-names)])
               `(list ,@(for/list ([input (in-list inputs)]) `(,name ,input))))))
    (displayln
     (list ,@(for/list ([name (in-list literal-type-fold-names)])
               `(list ,@(for/list ([input (in-list inputs)]) `(call-value ,name ,input))))))))

;; invoke! : string? path? list? -> string?
;;   Capture the child output and require successful execution before reading it.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-output-port out] [current-error-port err])
      (apply system*/exit-code executable (map ~a args))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (unless (zero? status)
    (error 'literal-type-fold "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "" label)
  stdout)

;; assemble! : list? string? -> void?
;;   Assemble a module and fail if Wasm emission fails.
(define (assemble! wat basename)
  (unless (wat->wasm wat #:wat (string-append basename ".wat") #:wasm (string-append basename ".wasm"))
    (error 'literal-type-fold "could not assemble ~a" basename)))

;; compile-core! : boolean? boolean? -> void?
;;   Compile directly with the core bindings, bypassing provider composition.
(define (compile-core! split? simplify?)
  (define module
    (parameterize ([current-split-runtime? split?] [current-enable-simplify? simplify?])
      (comp (datum->syntax #f `(begin ,@(probe-forms #f))))))
  (when split? (assemble! (split-runtime-modules-core-module module) "core"))
  (assemble! (if split? (split-runtime-modules-program module) module) "probe")
  (call-with-output-file "probe.js"
    (lambda (out) (displayln (runtime #:out "probe.wasm" #:core-out (and split? "core.wasm")) out))))

;; compile-provider! : boolean? boolean? -> void?
;;   Check that the normal CLI composed the regexp provider on demand.
(define (compile-provider! split? simplify?)
  (call-with-output-file "probe.rkt"
    (lambda (out)
      ;; read-syntax rejects textual flvector literals, so emit the datum in a macro.
      (define literal (findf flvector? literal-type-fold-inputs))
      (writeln `(define-syntax (sample-flvector stx)
                  (datum->syntax stx
                    (list 'quote ((dynamic-require 'racket/flonum 'flvector)
                                  ,@(for/list ([v (in-flvector literal)]) v)))))
               out)
      (for ([form (in-list (probe-forms '(sample-flvector)))]) (writeln form out))))
  (define output
    (invoke! "regexp provider compilation" (find-system-path 'exec-file)
             (append (list "-y" (build-path repo "webracket.rkt")
                           "--node" "--no-stdlib" "--no-io-format-provider" "--timings"
                           "--dest" (current-directory)
                           (if split? "--split-runtime" "--no-split-runtime"))
                     (if simplify? '("--enable-simplify") '())
                     (list (build-path (current-directory) "probe.rkt")))))
  (check-regexp-match #rx"regexp-provider-top-level-mode[ ]*:[ ]*enabled-script-demand" output))

(test-case "native Racket literal types agree with the expected table"
  (check-equal?
   (for/list ([name (in-list literal-type-fold-names)])
     (map (hash-ref literal-type-fold-evaluators (unary-fold-evaluator-name name)) literal-type-fold-inputs))
   expected))

(for* ([provider? '(#f #t)] [split? '(#f #t)] [simplify? '(#f #t)])
  (define label (format "~a ~a simplify=~a" (if provider? 'provider 'core)
                        (if split? 'split 'monolithic) simplify?))
  (test-case label
    (define dest (make-temporary-file "literal-type-fold-~a" 'directory (build-path repo "local")))
    (dynamic-wind
      void
      (lambda ()
        (parameterize ([current-directory dest])
          ((if provider? compile-provider! compile-core!) split? simplify?)
          (define output
            (invoke! label (node-executable) '("--experimental-wasm-exnref" "--expose-gc" "probe.js")))
          (define results (open-input-string output))
          (check-equal? (read results) expected label)
          (check-equal? (read results) expected label)
          (check-equal? (port->string results) "\n#<void>\n" label)
          (printf "RUNTIME-SNAPSHOT ~s ~s\n" label output)))
      (lambda () (delete-directory/files dest)))))
