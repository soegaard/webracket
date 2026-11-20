#lang racket/base

(require rackunit
         racket/linklet
         racket/list
         racket/match
         racket/promise
         (only-in racket/private/for prop:stream)
         (only-in racket/stream stream-cons empty-stream)
         "../pkgs/webracket-lib/compiler/webify/module-extractor.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-input.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-protocol.rkt")

(define providers
  (delay
    (map webify-module-path->report
         '(racket/private/for racket/private/stream-cons))))

(struct custom-stream ()
  #:property prop:stream
  (vector (lambda (_self) #f)
          (lambda (_self) 'item)
          (lambda (_self) '())))

;; predicate-report : symbol? boolean? -> webify-module-report?
;;   Reproduce competing stream? exports while importing only one predicate.
(define (predicate-report provider renamed?)
  (define other-provider
    (if (eq? provider 'racket/private/for)
        'racket/private/stream-cons
        'racket/private/for))
  (define other-export
    (if (eq? provider 'racket/private/for) 'stream-force 'stream-first))
  (define predicate-name (if renamed? 'selected-stream? 'stream?))
  (webify-compile-module-report
   `(module stream-predicate-repro racket/base
      (require (only-in ,provider [stream? ,predicate-name])
               (only-in ,other-provider ,other-export))
      (provide predicate helper)
      (define predicate ,predicate-name)
      (define helper ,other-export))))

;; resolved-instance : webify-module-report? webify-module-linklet-input? -> instance?
;;   Instantiate the repro's linklet using the providers selected by WebRacket.
(define (resolved-instance report input)
  (define imports (webify-module-linklet-input-imports input))
  (define groups
    (webify-module-import-map-phase0-import-groups
     (webify-module-report-import-map report)))
  (define instances
    (for/list ([group (in-list groups)])
      (apply make-instance 'imports #f 'constant
             (append*
              (for/list ([binding (in-list group)])
                (match-define (list local external) binding)
                (define triple (assq local imports))
                (define value
                  (cond
                    ;; These value-only repros do not use syntax literals or
                    ;; transformer installation, but retain the import slots.
                    [(memq external '(.get-syntax-literal! .set-transformer!)) void]
                    [else (dynamic-require (cadr triple) (caddr triple))]))
                (list external value))))))
  (instantiate-linklet
   (compile-linklet (webify-module-report-phase0-linklet-datum report))
   instances))

;; check-predicate-provider : webify-module-report? symbol? -> void?
;;   Check the resolved binding and the behavior of the selected implementation.
(define (check-predicate-provider report expected-provider)
  (define input
    (webify-module-report->resolved-linklet-input/providers
     report
     (force providers)
     #:module-protocol-dependency webify-module-protocol-dependency))
  (define predicate-imports
    (filter (lambda (triple)
              (string=? (symbol->string (caddr triple)) "stream?"))
            (webify-module-linklet-input-imports input)))
  (check-equal? (length predicate-imports) 1)
  (define binding (car predicate-imports))
  (check-equal? (cadr binding) expected-provider)
  (define predicate
    (instance-variable-value (resolved-instance report input) 'predicate))
  (define general?  (eq? expected-provider 'racket/private/for))
  (check-equal? (predicate '()) general?)
  (check-equal? (predicate '(1 2)) general?)
  (check-equal? (predicate (custom-stream)) general?)
  (check-true (predicate (stream-cons 1 empty-stream)))
  (check-false (predicate 17)))

(test-case "stream? follows its provider despite a stream-cons dependency"
  (check-predicate-provider (predicate-report 'racket/private/for #f)
                            'racket/private/for))

(test-case "renamed stream? follows its general provider"
  (check-predicate-provider (predicate-report 'racket/private/for #t)
                            'racket/private/for))

(test-case "slicing preserves the general stream? provider"
  (check-predicate-provider
   (webify-module-report/slice-exports
    (predicate-report 'racket/private/for #f)
    '(predicate))
   'racket/private/for))

(test-case "stream-cons stream? retains its narrower meaning"
  (check-predicate-provider (predicate-report 'racket/private/stream-cons #f)
                            'racket/private/stream-cons))

(test-case "renamed stream-cons stream? retains its narrower meaning"
  (check-predicate-provider (predicate-report 'racket/private/stream-cons #t)
                            'racket/private/stream-cons))

(test-case "slicing preserves the narrow stream? provider"
  (check-predicate-provider
   (webify-module-report/slice-exports
    (predicate-report 'racket/private/stream-cons #f)
    '(predicate))
   'racket/private/stream-cons))

(test-case "repeated slicing preserves the stream? provider"
  (for ([provider '(racket/private/for racket/private/stream-cons)])
    (check-predicate-provider
     (webify-module-report/slice-exports
      (webify-module-report/slice-exports (predicate-report provider #t)
                                         '(predicate))
      '(predicate))
     provider)))

(test-case "partially trimmed import groups retain the stream? provider"
  (define report
    (webify-compile-module-report
     '(module partial-stream-imports racket/base
        (require (only-in racket/private/for stream? stream-first)
                 (only-in racket/private/stream-cons stream-force))
        (provide predicate helper unused)
        (define predicate stream?)
        (define helper stream-force)
        (define unused stream-first))))
  (check-predicate-provider
   (webify-module-report/slice-exports report '(predicate helper))
   'racket/private/for))

(test-case "missing stream? provenance reports ambiguity instead of guessing"
  (define report (predicate-report 'racket/private/for #f))
  (define without-decl
    (webify-module-report
     (webify-module-report-name report)
     (webify-module-report-directory-keys report)
     (remove 'decl (webify-module-report-bundle-keys report))
     (filter (lambda (entry) (not (eq? (webify-module-bundle-entry-key entry) 'decl)))
             (webify-module-report-bundle-entries report))
     (webify-module-report-phase0-imports report)
     (webify-module-report-phase0-exports report)
     (webify-module-report-phase0-linklet-datum report)
     #t
     '()))
  (check-exn
   #rx"ambiguous inferred import dependency"
   (lambda ()
     (webify-module-report->resolved-linklet-input/providers
      without-decl
      (force providers)
      #:module-protocol-dependency webify-module-protocol-dependency))))

(define both-predicate-requires
  '((only-in racket/private/for [stream? general-stream?])
    (only-in racket/private/stream-cons [stream? narrow-stream?])))

(for ([requires (in-list (list both-predicate-requires
                               (reverse both-predicate-requires)))]
      [order (in-list '("general first" "narrow first"))])
  (test-case (string-append "both stream? bindings retain their meanings, " order)
    (define report
      (webify-compile-module-report
       `(module both-stream-predicates racket/base
          (require ,@requires)
          (provide predicates)
          (define predicates (list general-stream? narrow-stream?)))))
    (define input
      (webify-module-report->resolved-linklet-input/providers
       report
       (force providers)
       #:module-protocol-dependency webify-module-protocol-dependency))
    (define predicates
      (instance-variable-value (resolved-instance report input) 'predicates))
    (check-equal? (length predicates) 2)
    (for ([value (in-list (list '() '(1 2) (custom-stream)))])
      (check-equal? (map (lambda (predicate) (predicate value)) predicates) '(#t #f)))
    (define created-stream (stream-cons 1 empty-stream))
    (check-equal? (map (lambda (predicate) (predicate created-stream)) predicates) '(#t #t))
    (check-equal? (map (lambda (predicate) (predicate 17)) predicates) '(#f #f))))
