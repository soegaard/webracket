#lang racket/base

;; Host-side checks: WebRacket fixtures have no exception handlers.
;; Run with: racket -S pkgs -l raco -- test test/discarded-top-read-regression.rkt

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
(define-runtime-path repro-path "repro-discarded-top-read.rkt")

;; Each failure contains its label, top-level forms, missing name, and prior output.
;; js-log exposes order even when an exception prevents buffered output flushing.
(define failures
  (list
   (list 'original-repro (call-with-input-file repro-path (lambda (in) (port->list read in)))
         'not-defined "")
   (list 'begin-prefix
         '((let () (begin not-defined (js-log "after"))))
         'not-defined "")
   (list 'begin-middle
         '((begin (js-log "before") not-defined (js-log "after")))
         'not-defined "before\n")
   (list 'begin0-tail
         '((begin0 (begin (js-log "before") 17) not-defined (js-log "after")))
         'not-defined "before\n")
   (list 'begin0-discarded-head
         '((begin (begin0 not-defined (js-log "after")) 17))
         'not-defined "")
   (list 'begin0-discarded-tail
         '((begin (begin0 17 not-defined (js-log "after")) 99))
         'not-defined "")
   (list 'function-body
         '((define (run) not-defined (js-log "after")) (run))
         'not-defined "")
   (list 'immediate-function-body
         '(((lambda () not-defined (js-log "after"))))
         'not-defined "")
   (list 'void-only
         '((void not-defined) (js-log "after"))
         'not-defined "")
   (list 'void-first
         '((void not-defined (js-log "after")))
         'not-defined "")
   (list 'void-middle
         '((void (begin (js-log "before") 0) not-defined (js-log "after"))
           (js-log "after-call"))
         'not-defined "before\n")
   (list 'void-last
         '((void (js-log "before") not-defined))
         'not-defined "before\n")
   (list 'nested-void
         '((void (void not-defined) (js-log "after")))
         'not-defined "")
   (list 'first-missing-name
         '((void missing-first missing-second))
         'missing-first "")
   (list 'dotted-name
         '((void missing.name))
         'missing.name "")
   (list 'unused-initializer
         '((let ([unused not-defined]) (js-log "after")))
         'not-defined "")
   (list 'identical-branches
         '((if not-defined 17 17) (js-log "after"))
         'not-defined "")
   (list 'top-read-before-definition
         '(not-yet-defined (define not-yet-defined 42) (js-log "after"))
         'not-yet-defined "")
   (list 'void-before-definition
         '((void not-yet-defined) (define not-yet-defined 42) (js-log "after"))
         'not-yet-defined "")
   (list 'void-before-definition-order
         '((void not-yet-defined (js-log "after")) (define not-yet-defined 42))
         'not-yet-defined "")
   (list 'function-before-definition
         '((define (run) not-yet-defined (js-log "after"))
           (run)
           (define not-yet-defined 42))
         'not-yet-defined "")
   (list 'value-position-order
         '((list not-defined (js-log "after")))
         'not-defined "")
   (list 'operator-position-order
         '((not-defined (js-log "after")))
         'not-defined "")))

(define success-prefix
  '((define initialized 17)
    (define (read-later) (void initialized-later) initialized-later)
    (define initialized-later 42)))

;; Each successful expression returns true after discarding valid reads.
(define successes
  (list
   (list 'local '(let ([x 7]) x (= x 7)))
   (list 'initialized-global '(begin initialized (= initialized 17)))
   (list 'shadowed-global '(let ([initialized 23]) initialized (= initialized 23)))
   (list 'shadowed-missing-name '(let ([not-defined 5]) (void not-defined) #t))
   (list 'primitive-and-constants '(begin + empty-treelist 0 'name #t))
   (list 'void-primitive-and-constants '(void? (void + empty-treelist 0 'name)))
   (list 'void-locals-and-global '(let ([x 3]) (void? (void x initialized))))
   (list 'begin0 '(= (begin0 23 initialized + empty-treelist) 23))
   (list 'function-body '((lambda () initialized + empty-treelist #t)))
   (list 'delayed-global-read '(= (read-later) 42))
   (list 'void-branch '(= (if (void? (void initialized)) 42 0) 42))
   (list 'void-order
         '(let ([events '()])
            (define (mark tag) (set! events (cons tag events)))
            (void (mark 'before) initialized (mark 'after))
            (equal? events '(after before))))))

;; native-run : (listof any/c) -> any/c
;;   Evaluate top-level forms in order in an independent native namespace.
(define (native-run forms)
  (parameterize ([current-namespace (make-base-namespace)])
    (namespace-require 'racket/treelist)
    (namespace-set-variable-value! 'js-log displayln #t)
    (for/fold ([result (void)]) ([form (in-list forms)])
      (eval form))))

;; write-program : path? (listof any/c) -> void?
;;   Write a plain WebRacket fixture under local/.
(define (write-program path forms)
  (call-with-output-file path
    (lambda (out)
      (for ([form (in-list forms)]) (write form out) (newline out)))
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

;; contains-top-read? : any/c symbol? -> boolean?
;;   Find an unresolved reference in an unparsed simplifier result.
(define (contains-top-read? expression name)
  (and (pair? expression)
       (or (equal? expression (cons '#%top name))
           (contains-top-read? (car expression) name)
           (contains-top-read? (cdr expression) name))))

(module+ test
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "discarded-top-read-~a" 'directory local-root))
  (printf "Discarded top-level read artifacts: ~a\n" work)
  (define success-source (build-path work "successes.rkt"))
  (write-program success-source (append success-prefix (list `(list ,@(map second successes)))))
  (define failure-sources
    (for/list ([failure (in-list failures)])
      (cond
        [(eq? (first failure) 'original-repro) repro-path]
        [else
         (define source (build-path work (format "~a.rkt" (first failure))))
         (write-program source (second failure))
         source])))

  (for ([failure (in-list failures)])
    (test-case (format "native ~a" (first failure))
      (define stdout (open-output-string))
      (parameterize ([current-output-port stdout])
        (check-exn (lambda (ex)
                     (and (exn:fail:contract:variable? ex)
                          (eq? (exn:fail:contract:variable-id ex) (third failure))))
                   (lambda () (native-run (second failure)))))
      (check-equal? (get-output-string stdout) (fourth failure))))
  (for ([entry (in-list successes)])
    (test-case (format "native ~a" (first entry))
      (check-true (native-run (append success-prefix (list (second entry)))))))

  (for ([expression (in-list '(((lambda () not-defined 1))
                              (begin0 1 not-defined)
                              (let ([unused not-defined]) 1)
                              (if not-defined 1 1)))])
    (test-case (format "simplification preserves ~s" expression)
      (define simplified
        (unparse-all
         (unparse-LFE (simplify-LFE (parse (unexpand (topexpand (datum->syntax #f expression))))))))
      (check-true (contains-top-read? simplified 'not-defined))))

  (for ([simplify? (in-list '(#f #t))])
    (define mode (if simplify? "simplified" "unsimplified"))
    (define destination (build-path work mode))
    (printf "Checking discarded top-level reads: ~a\n" mode)
    (flush-output)
    (for ([failure (in-list failures)] [source (in-list failure-sources)])
      (test-case (format "~a ~a" mode (first failure))
        (define-values (status stdout stderr) (compile-and-run source simplify? destination))
        (define diagnostic (string-append stdout stderr))
        (check-not-equal? status 0 diagnostic)
        (define marker (regexp-match-positions #rx"#\\(struct exn:fail:contract:variable " stdout))
        (check-not-false marker diagnostic)
        (check-equal? (substring stdout 0 (caar marker)) (fourth failure))
        (check-regexp-match
         (pregexp (format " ~a\\)" (regexp-quote (symbol->string (third failure)))))
         stdout)))
    (define-values (status stdout stderr) (compile-and-run success-source simplify? destination))
    (check-equal? status 0 (string-append stdout stderr))
    (define results (read (open-input-string stdout)))
    (check-equal? (length results) (length successes))
    (for ([entry (in-list successes)] [result (in-list results)])
      (test-case (format "~a ~a" mode (first entry))
        (check-true result)))))
