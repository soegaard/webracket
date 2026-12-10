#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require racket/file racket/format racket/port racket/runtime-path racket/system rackunit
         "support/primitive-remaining-fold-cases.rkt")

(define-runtime-path repo "..")
(define common-forms
  '((define (runtime-call proc arg) (proc arg))
    (define (runtime-compare proc left right) (proc left right))
    (define (wrong-arity thunk)
      (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)]) (thunk)))))
(define core-cases
  (append remaining-fold-predicate-cases remaining-fold-general-cases remaining-fold-equality-context-cases))
(define equality-cases
  (for*/list ([(name column) (in-indexed '(eq? eqv? equal?))]
              [probe (in-list remaining-fold-equality-probes)])
    (define tag (car probe))
    (define left (cadr probe))
    (define right (caddr probe))
    (define expected (list-ref (cadddr probe) column))
    (list `(list ',name ',tag (,name ',left ',right) (runtime-compare ,name ',left ',right))
          (list name tag expected expected))))

;; invoke! : string? path? list? -> string?
;;   Capture stdout and require successful execution and empty stderr.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-output-port out] [current-error-port err])
      (apply system*/exit-code executable (map ~a args))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (unless (zero? status)
    (error 'remaining-folds "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "" label)
  stdout)

;; emit! : path? boolean? -> void?
;;   Write the core script or the module that imports both identity bindings.
(define (emit! dest provider?)
  (call-with-output-file dest
    (lambda (out)
      (when provider?
        (displayln "#lang webracket/base" out)
        (for ([form (in-list remaining-fold-provider-imports)]) (writeln form out)))
      (for ([form (in-list common-forms)]) (writeln form out))
      (cond
        [provider? (writeln `(displayln ,remaining-fold-provider-form) out)]
        [else
         (writeln `(displayln (list ,@(for/list ([row (in-list core-cases)])
                                        `(list ',(car row) ,(cadr row)))))
                  out)
         (writeln `(displayln (list ,@(map car equality-cases))) out)]))))

(for* ([provider? '(#f #t)] [split? '(#f #t)] [simplify? '(#f #t)])
  (define label (format "~a ~a simplify=~a" (if provider? 'provider 'core)
                        (if split? 'split 'monolithic) simplify?))
  (test-case label
    (define dest (make-temporary-file "remaining-fold-matrix-~a" 'directory (build-path repo "local")))
    (dynamic-wind
      void
      (lambda ()
        (define source (build-path dest "probe.rkt"))
        (emit! source provider?)
        (invoke! label (find-system-path 'exec-file)
                 (append (list "-y" (build-path repo "webracket.rkt")
                               "--node" "--no-stdlib" "--no-io-format-provider"
                               "--dest" dest (if split? "--split-runtime" "--no-split-runtime"))
                         (if simplify? '("--enable-simplify") '()) (list source)))
        (define output (invoke! label (find-executable-path "node") (list (build-path dest "probe.js"))))
        (define results (open-input-string output))
        (printf "RUNTIME-SNAPSHOT ~s ~s\n" label output)
        (cond
          [provider? (check-equal? (read results) remaining-fold-provider-expected label)]
          [else
           (define observations (read results))
           (check-equal? (map car observations) (map car core-cases) label)
           (for ([row (in-list core-cases)] [observed (in-list observations)])
             (check-equal? (cadr observed) (caddr row) (format "~a ~a" label (car row))))
           (define equality (read results))
           (check-equal? (length equality) (length equality-cases) label)
           (for ([row (in-list equality-cases)] [observed (in-list equality)])
             (define expected (cadr row))
             (check-equal? observed expected (format "~a ~a ~a" label (car expected) (cadr expected))))])
        (check-equal? (port->string results) "\n#<void>\n" label))
      (lambda () (delete-directory/files dest)))))
