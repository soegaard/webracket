#lang racket/base

(provide dynamic-parameter-rendering-names dynamic-parameter-environment-names
         dynamic-parameter-context-names dynamic-parameter-operation-names
         dynamic-parameter-names dynamic-parameter-primitives dynamic-parameter-core-names
         dynamic-parameter-reader-provider-names
         dynamic-parameter-arguments dynamic-parameter-scope-value dynamic-parameter-arity-checks
         dynamic-parameter-single-refinements
         dynamic-parameter-repros dynamic-parameter-cases-for dynamic-parameter-module-cases
         dynamic-parameter-module-imports dynamic-parameter-library-definition
         dynamic-parameter-consumer-check dynamic-parameter-consumer-expected)

(define dynamic-parameter-rendering-names
  '(print-syntax-width error-print-width current-print current-read-interaction current-readtable
    error-value->string-handler error-syntax->string-handler
    error-syntax->name-handler error-module-path->string-handler))

(define dynamic-parameter-environment-names
  '(current-namespace current-compile-realm current-compile-target-machine
    current-directory current-directory-for-user current-load-relative-directory
    current-environment-variables current-pseudo-random-generator))

(define dynamic-parameter-context-names
  '(current-logger current-thread-group current-custodian current-security-guard))

(define dynamic-parameter-operation-names
  '(current-parameterization parameter? parameterization? call-with-parameterization))

(define dynamic-parameter-names
  (append dynamic-parameter-rendering-names dynamic-parameter-environment-names
          dynamic-parameter-context-names))

(define dynamic-parameter-primitives
  (append dynamic-parameter-names dynamic-parameter-operation-names))

(define dynamic-parameter-reader-provider-names '(current-readtable))

;; dynamic-parameter-core-names : boolean? -> (listof symbol?)
;;   Keep native reader-provider bindings out of the core metadata probes.
(define (dynamic-parameter-core-names ordinary-module?)
  (if ordinary-module?
      (remq 'current-readtable dynamic-parameter-names)
      dynamic-parameter-names))

(define dynamic-parameter-single-refinements
  '(current-readtable error-syntax->name-handler error-module-path->string-handler
    current-namespace current-directory current-directory-for-user current-load-relative-directory
    current-parameterization parameterization?))

;; dynamic-parameter-scope-value : symbol? -> datum?
;;   Use stable paths and machine values across the native and virtual environments.
(define (dynamic-parameter-scope-value name)
  (case name
    [(current-directory current-directory-for-user) "/webracket-parameter-probe/"]
    [(current-load-relative-directory current-compile-target-machine) #f]
    [else (list name)]))

;; dynamic-parameter-arguments : symbol? -> (listof list?)
;;   Sample both call shapes and an invalid value without changing the environment.
(define (dynamic-parameter-arguments name)
  (case name
    [(current-parameterization) '(())]
    [(parameter?) '((current-print) (add1) (17))]
    [(parameterization?) '(((current-parameterization)) (current-print) (17))]
    [(call-with-parameterization)
     '(((current-parameterization) (lambda () (values)))
       ((current-parameterization) (lambda () 'one))
       ((current-parameterization) (lambda () (values 'left 'right)))
       (17 void)
       ((current-parameterization) 17)
       ((current-parameterization) (lambda (x) x)))]
    [(print-syntax-width) '(() (0) (3) (+inf.0) (2) (#f))]
    [(error-print-width) '(() (3) (536870912) (2) (+inf.0))]
    [(current-compile-target-machine) `(() ((,name)) (#f) (17))]
    [(current-readtable) '(() (#f) (17))]
    [else `(() ((,name)) (17))]))

;; dynamic-parameter-arity-checks : boolean? -> (listof (listof boolean?))
;;   Expect the public positional arities at counts zero, one, two, three, and six.
(define (dynamic-parameter-arity-checks ordinary-module?)
  (append (map (lambda (_) '(#t #t #f #f #f)) (dynamic-parameter-core-names ordinary-module?))
          '((#t #f #f #f #f) (#f #t #f #f #f) (#f #t #f #f #f) (#f #f #t #f #f))))

(define dynamic-parameter-repros
  '((scoped-printer-is-visible-and-restored
     (let ([original (current-print)] [printer (lambda (v) (void))])
       (list (parameterize ([current-print printer]) (eq? (current-print) printer))
             (eq? (current-print) original)))
     (returned (#t #t)))
    (reader-callback-must-accept-two-arguments
     (parameterize ([current-read-interaction (current-read-interaction)])
       (current-read-interaction (lambda (port) port))
       'accepted)
     contract)
    (scoped-width-is-validated
     (parameterize ([error-print-width 2]) (error-print-width))
     contract)
    (syntax-width-accepts-infinity
     (let ([old (print-syntax-width)])
       (dynamic-wind void
                     (lambda () (list (void? (print-syntax-width +inf.0)) (print-syntax-width)))
                     (lambda () (print-syntax-width old))))
     (returned (#t +inf.0)))
    (generator-is-a-parameter
     (parameter? current-pseudo-random-generator)
     (returned #t))
    (scoped-generator-is-used-by-random
     (let ([old (current-pseudo-random-generator)]
           [left (make-pseudo-random-generator)]
           [right (make-pseudo-random-generator)])
       (let ([sample (parameterize ([current-pseudo-random-generator left])
                       (random-seed 125)
                       (list (eq? (current-pseudo-random-generator) left)
                             (random 10000) (random 10000)))])
         (parameterize ([current-pseudo-random-generator right]) (random-seed 125))
         (list (car sample)
               (equal? (cdr sample) (list (random 10000 right) (random 10000 right)))
               (eq? (current-pseudo-random-generator) old))))
     (returned (#t #t #t)))
    (scoped-diagnostic-callback-runs
     (let ([calls 0])
       (parameterize ([error-value->string-handler
                       (lambda (v width) (set! calls (add1 calls)) "parameter-value")])
         (with-handlers ([exn:fail:contract? (lambda (_) (void))])
           (raise-argument-error 'probe "number?" 'wrong)))
       (> calls 0))
     (returned #t))
    (scoped-directory-is-used-for-relative-paths
     (let ([old (current-directory)]
           [directory (path->directory-path (string->path "/webracket-parameter-probe/"))])
       (list (parameterize ([current-directory (path->string directory)])
               (list (bytes=? (path->bytes (current-directory)) (path->bytes directory))
                     (bytes=? (path->bytes (path->complete-path "child"))
                              (path->bytes (build-path directory "child")))))
             (bytes=? (path->bytes (current-directory)) (path->bytes old))))
     (returned ((#t #t) #t)))
    (load-relative-directory-requires-a-complete-path
     (let ([directory (path->directory-path (string->path "/webracket-parameter-probe/"))])
       (parameterize ([current-directory directory])
         (parameterize ([current-load-relative-directory "child"])
           'accepted)))
     contract)
    (compile-target-false-remains-false
     (let ([old (current-compile-target-machine)])
       (dynamic-wind void
                     (lambda () (list (void? (current-compile-target-machine #f))
                                      (eq? (current-compile-target-machine) #f)))
                     (lambda () (current-compile-target-machine old))))
     (returned (#t #t)))
    (invalid-compile-target-is-rejected
     (parameterize ([current-compile-target-machine #f])
       (current-compile-target-machine 17)
       'accepted)
     contract)))

(define dynamic-parameter-snapshot-cases
  '((direct-parameterization-invokes-its-thunk
     (call-with-parameterization (current-parameterization) (lambda () 42))
     (returned 42))
    (parameterization-thunk-must-accept-zero-arguments
     (call-with-parameterization (current-parameterization) (lambda (value) value))
     contract)
    (snapshot-sees-writes-to-its-parameter-cell
     (let ([original (current-print)] [replaced (lambda (v) (void))])
       (parameterize ([current-print original])
         (let ([saved (current-parameterization)])
           (current-print replaced)
           (list (eq? (current-print) replaced)
                 (call-with-parameterization saved (lambda () (eq? (current-print) replaced)))))))
     (returned (#t #t)))
    (snapshots-retain-their-scope-and-preserve-value-counts
     (let ([saved (parameterize ([error-print-width 37]) (current-parameterization))])
       (list (parameterization? saved)
             (call-with-parameterization saved error-print-width)
             (call-with-values (lambda () (call-with-parameterization saved (lambda () (values)))) list)
             (call-with-values
              (lambda () (call-with-parameterization saved (lambda () (values 'left 'right)))) list)
             (observe-single-result
              (lambda ()
                (let ([x (call-with-parameterization saved (lambda () (values 'left 'right)))]) x)))))
     (returned (#t 37 () (left right) arity)))))

;; dynamic-parameter-cases-for : boolean? -> (listof list?)
;;   Use core bindings where the ordinary module graph supplies them.
(define (dynamic-parameter-cases-for ordinary-module?)
  (append
   dynamic-parameter-repros
   `((every-candidate-is-recognized-and-registers-a-setter
      (andmap
       (lambda (p)
         (let ([old (p)])
           (and (parameter? p) (void? (runtime-apply p (list old))))))
       (list ,@(dynamic-parameter-core-names ordinary-module?)))
      (returned #t))
     (runtime-context-parameters-keep-scoped-identity
      (map
       (lambda (p value)
         (let ([old (p)])
           (and (parameter? p)
                (parameterize ([p value])
                  (and (eq? (runtime-apply p '()) value)
                       (void? (runtime-apply p (list old)))
                       (eq? (p) old)))
                (eq? (p) old))))
       (list current-logger current-thread-group current-custodian current-security-guard)
       (list (make-logger 'parameter-probe) (make-thread-group) (make-custodian)
             (make-security-guard (current-security-guard)
                                  (lambda (who path modes) (void))
                                  (lambda (who host port mode) (void)))))
      (returned (#t #t #t #t)))
     (nested-callbacks-unwind-on-exception
      (let ([original (current-read-interaction)]
            [outer (lambda (src port) 'outer)]
            [inner (lambda (src port) 'inner)])
        (list (parameterize ([current-read-interaction outer])
                (list (observe-single-result
                       (lambda ()
                         (parameterize ([current-read-interaction inner])
                           (if (eq? (current-read-interaction) inner) (car #f) 'wrong))))
                      (eq? (current-read-interaction) outer)))
              (eq? (current-read-interaction) original)))
      (returned ((contract #t) #t)))
     (invalid-scoped-values-fail-before-entry
      (let ([entered? #f]
            [capture (lambda (thunk) (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (thunk)))])
        (list
         (map (lambda (parameter)
                (capture (lambda () (parameterize ([parameter 17]) (set! entered? #t) 'wrong))))
              (list current-namespace current-directory current-directory-for-user
                    current-load-relative-directory current-environment-variables current-pseudo-random-generator
                    current-compile-realm current-logger current-thread-group current-custodian current-security-guard))
         entered?))
      (returned ((contract contract contract contract contract contract contract contract contract contract contract) #f)))
     (invalid-callback-arities-fail-in-both-setting-paths
      (let ([capture (lambda (thunk) (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (thunk)))])
        (map (lambda (parameter)
               (let ([bad (lambda () (void))])
                 (list (capture (lambda () (parameterize ([parameter (parameter)]) (parameter bad) 'wrong)))
                       (capture (lambda () (parameterize ([parameter bad]) 'wrong))))))
             (list current-print current-read-interaction error-value->string-handler error-syntax->string-handler
                   error-syntax->name-handler error-module-path->string-handler)))
      (returned ((contract contract) (contract contract) (contract contract) (contract contract)
                 (contract contract) (contract contract))))
     (guard-runs-after-the-binding-value-expression
      (let ([seen '()])
        (list (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                (parameterize ([error-print-width (begin (set! seen (cons 'value seen)) 2)])
                  (set! seen (cons 'body seen))
                  'wrong))
              (reverse seen)))
      (returned (contract (value))))
     (setter-updates-the-visible-binding-in-an-unrelated-scope
      (let ([old (current-compile-realm)])
        (dynamic-wind
         void
         (lambda ()
           (parameterize ([error-print-width 10])
             (current-compile-realm 'new-realm))
           (eq? (current-compile-realm) 'new-realm))
         (lambda () (current-compile-realm old))))
      (returned #t))
     (same-named-closure-keeps-the-single-result-check
      (let ([current-print (lambda () (values 'first 'second))])
        (let ([result (current-print)]) result))
      arity))
   (if ordinary-module?
       '()
       '((core-readtable-rejects-invalid-scoped-values
          (parameterize ([current-readtable 17]) 'accepted)
          contract)))
   dynamic-parameter-snapshot-cases))

(define dynamic-parameter-module-imports
  '((require (only-in racket/base [current-print renamed-current-print]
                                   [error-print-width renamed-error-print-width]
                                   [call-with-parameterization renamed-call-with-parameterization]))))

(define dynamic-parameter-module-cases
  '((binding-list-keeps-evaluation-order
     (let ([seen '()])
       (list (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
               (parameterize ([error-print-width (begin (set! seen (cons 'v1 seen)) 2)]
                              [print-syntax-width (begin (set! seen (cons 'v2 seen)) 0)])
                 (set! seen (cons 'body seen))
                 'wrong))
             (reverse seen)))
     (returned (contract (v1 v2))))
    (core-renames-retain-parameter-identity
     (let ([printer (lambda (v) (void))])
       (parameterize ([renamed-current-print printer] [renamed-error-print-width 20])
         (list (eq? renamed-current-print current-print)
               (parameter? renamed-current-print)
               (eq? (current-print) printer)
               (let ([result (renamed-error-print-width)]) result)
               (void? (renamed-error-print-width 30))
               (error-print-width))))
     (returned (#t #t #t 20 #t 30)))
    (generated-installer-keeps-its-binding
     (let ([call-with-parameterization (lambda (p t) 'local)]
           [wr-top-level/call-with-parameterization (lambda (p t) 'also-local)])
       (define saved
         (parameterize ([renamed-error-print-width 41]) (current-parameterization)))
       (list (call-with-parameterization #f #f)
             (wr-top-level/call-with-parameterization #f #f)
             (renamed-call-with-parameterization saved error-print-width)))
     (returned (local also-local 41)))))

(define dynamic-parameter-library-definition
  '(define (dynamic-parameter-export sample)
     (let ([original (current-print)] [out (open-output-string)])
       (define (printer v) (display v out))
       (define saved
         (parameterize ([current-print printer] [error-print-width 37])
           (current-parameterization)))
       (define captured
         (call-with-parameterization
          saved
          (lambda ()
            ((current-print) sample)
            (list (parameter? current-print) (let ([width (error-print-width)]) width)))))
       (append captured (list (string->symbol (get-output-string out)) (eq? (current-print) original))))))

(define dynamic-parameter-consumer-check '(dynamic-parameter-export 'published))
(define dynamic-parameter-consumer-expected '(#t 37 published #t))
