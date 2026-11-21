#lang racket/base

(require racket/file
         racket/linklet
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         rackunit
         "../pkgs/webracket-lib/compiler/webify/read-syntax-provider.rkt")

(define-runtime-path repo-root "..")
(define-runtime-path webracket-rkt "../webracket.rkt")
(define-runtime-path driver-rkt "../pkgs/webracket-lib/compiler/driver.rkt")
(define-runtime-path parameters-rkt "../pkgs/webracket-lib/compiler/private/parameters.rkt")
(define-runtime-path cache-rkt "../pkgs/webracket-lib/compiler/webify/provider-cache.rkt")
(define-runtime-path demod-tool "../pkgs/webracket-lib/compiler/webify/read-syntax-demod.rkt")
(define-runtime-path repro-path "../test/repro-read-syntax-provider-portability.rkt")

(define expected-results
  '(("list" #t) ("vector" #t) ("unicode" #t)
    ("first location" #t) ("second location" #t) ("third location" #t)
    ("eof" #t) ("second port and square brackets" #t) ("curly brackets" #t)
    ("recursive reader" #t)))

;; test-racket-executable : -> path?
;;   Resolve the running Racket even when raco test changes directories.
(define (test-racket-executable)
  (define exec-file (find-system-path 'exec-file))
  (or (find-executable-path
       (path->complete-path exec-file (find-system-path 'orig-dir)))
      (find-executable-path exec-file)
      (error 'test-racket-executable "could not find current racket executable")))

(test-case "read-syntax demod command uses the running Racket and repository adapter"
  (define cache-root (build-path (find-system-path 'temp-dir) "read-syntax-command-test"))
  (define command (webify-read-syntax-demod-command cache-root))
  (define-values (out-rktl dep-rktd demod-cache) (webify-read-syntax-cache-paths cache-root))
  (check-equal? (map (lambda (path) (simplify-path (string->path path))) command)
                (map simplify-path
                     (list (test-racket-executable) demod-tool webify-read-syntax-provider-source
                           demod-cache out-rktl dep-rktd)))
  (define elsewhere (make-temporary-file "read-syntax-cwd-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-directory elsewhere])
        (check-equal? (webify-read-syntax-demod-command cache-root) command)))
    (lambda () (delete-directory/files elsewhere))))

(define shared-read-syntax-cache-dir
  (make-temporary-file "webracket-read-syntax-shared-cache-~a" 'directory))

(test-case "read-syntax staging demodularizes"
  (define-values (status output out-rktl)
    (webify-read-syntax-demod! #:cache-root shared-read-syntax-cache-dir
                               #:force? #t))
  (check-equal? status 0 output)
  (check-true (file-exists? out-rktl))
  (define linklet (call-with-input-file out-rktl read))
  (check-equal? (take linklet 2) '(linklet ()))
  (check-equal? (sort (map cadr (caddr linklet)) symbol<?)
                (sort webify-read-syntax-export-symbols symbol<?)))

(test-case "read-syntax provider reads a tiny syntax object"
  (define linklet-datum
    (webify-read-syntax-linklet #:cache-root shared-read-syntax-cache-dir))
  (define instance
    (instantiate-linklet (compile-linklet linklet-datum) null))
  (define read-syntax*
    (instance-variable-value instance 'webify-expander-read-syntax))
  (define syntax->datum*
    (instance-variable-value instance 'webify-expander-syntax->datum))
  (define syntax-source*
    (instance-variable-value instance 'webify-expander-syntax-source))
  (define syntax-line*
    (instance-variable-value instance 'webify-expander-syntax-line))
  (define syntax-column*
    (instance-variable-value instance 'webify-expander-syntax-column))
  (define syntax-position*
    (instance-variable-value instance 'webify-expander-syntax-position))
  (define in (open-input-string "42"))
  (port-count-lines! in)
  (define stx (read-syntax* 'src in))
  (check-equal? (syntax->datum* stx) 42)
  (check-equal? (syntax-source* stx) 'src)
  (check-equal? (syntax-line* stx) 1)
  (check-equal? (syntax-column* stx) 0)
  (check-equal? (syntax-position* stx) 1))

(test-case "native read-syntax linklet preserves initialization and recursive reading"
  (define linklet (webify-read-syntax-linklet #:cache-root shared-read-syntax-cache-dir))
  ;; Exercise native host compilation explicitly. In Racket 9.3.0.2 the
  ;; large-linklet interpreter fallback fails on the recursive reader's
  ;; self-referencing continuation-mark key; native compilation succeeds.
  (define instance
    (instantiate-linklet
     (compile-linklet linklet #f #f #f '(serializable unlimited-compile)) null))
  (define ns (make-base-namespace))
  (define result
    (parameterize ([current-namespace ns])
      (for ([name (in-list webify-read-syntax-export-symbols)])
        (namespace-set-variable-value! name (instance-variable-value instance name) #t))
      (call-with-input-file repro-path
        (lambda (in)
          (for/fold ([last-result (void)]) ([form (in-port read in)])
            (eval form))))))
  (check-equal? (call-with-input-string result read) expected-results))

(test-case "lowered read-syntax cache includes extraction tooling and rejects stale entries"
  (define forms (dynamic-require driver-rkt 'read-syntax-provider-forms))
  (define runtime-root (dynamic-require parameters-rkt 'current-runtime-cache-dir))
  (define force? (dynamic-require cache-rkt 'current-provider-cache-force?))
  (define verbose? (dynamic-require cache-rkt 'current-provider-cache-verbose?))
  (define cache-path (webify-read-syntax-lowered-provider-cache-path shared-read-syntax-cache-dir))
  (parameterize ([runtime-root shared-read-syntax-cache-dir] [force? #f] [verbose? #t])
    (define first (forms))
    (check-true (pair? first))
    (define entry (call-with-input-file cache-path read))
    (check-not-false (member (webify-read-syntax-source-fingerprint) (car entry)))
    (define warm-log (open-output-string))
    (define second
      (parameterize ([current-error-port warm-log]) (forms)))
    (check-equal? (format "~s" first) (format "~s" second))
    (check-regexp-match #rx"lowered forms hit" (get-output-string warm-log))
    (call-with-output-file cache-path
      (lambda (out) (write '((old-extraction-fingerprint) (stale-provider-forms)) out))
      #:exists 'truncate/replace)
    (define stale-log (open-output-string))
    (define rebuilt
      (parameterize ([current-error-port stale-log]) (forms)))
    (check-true (pair? rebuilt))
    (check-not-equal? rebuilt '(stale-provider-forms))
    (check-regexp-match #rx"lowered forms miss" (get-output-string stale-log))
    (check-not-false
     (member (webify-read-syntax-source-fingerprint)
             (car (call-with-input-file cache-path read))))))

(for ([runtime-flag (in-list '("--no-split-runtime" "--split-runtime"))])
  (test-case (format "~a: read-syntax portability repro runs from an empty provider cache" runtime-flag)
    (define local-root (build-path repo-root "local"))
    (make-directory* local-root)
    (define tmp-dir (make-temporary-file "read-syntax-portability-~a" 'directory local-root))
    (define cache-root (build-path tmp-dir "provider-cache"))
    (dynamic-wind
      void
      (lambda ()
        (define stdout (open-output-string))
        (define stderr (open-output-string))
        (define status
          (parameterize ([current-output-port stdout] [current-error-port stderr])
            (system*/exit-code
             (test-racket-executable) "-y" (path->string webracket-rkt)
             "--no-stdlib" "--no-io-format-provider" "--no-expander-read-provider"
             "--expander-read-syntax-provider" runtime-flag
             "--provider-cache-dir" (path->string cache-root)
             "--runtime-provider-cache-dir" (path->string cache-root)
             "--dest" (path->string tmp-dir) "-r" (path->string repro-path))))
        (check-equal? status 0 (get-output-string stderr))
        ;; Initialization must be silent. Check the complete output, including
        ;; every boolean, so an extra module-body value cannot hide before it.
        (check-equal? (get-output-string stderr) "")
        (check-equal? (get-output-string stdout) (format "~s\n" expected-results)))
      (lambda () (delete-directory/files tmp-dir)))))

(module+ main
  (with-handlers ([exn:fail:filesystem? void])
    (delete-directory/files shared-read-syntax-cache-dir))
  (void))
