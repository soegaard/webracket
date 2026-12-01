#lang racket/base

(require racket/file
         racket/list
         racket/path
         racket/runtime-path
         racket/system
         rackunit
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                  regexp-provider-forms
                  read-module-bridge-result-cache
                  write-module-bridge-result-cache!)
         "../pkgs/webracket-lib/compiler/webify/provider-slices.rkt"
         "../pkgs/webracket-lib/compiler/webify/regexp-provider.rkt")

(define-runtime-path repo-root "..")
(define-runtime-path webracket-rkt "../webracket.rkt")
(define-runtime-path demod-tool "../pkgs/webracket-lib/compiler/webify/regexp-demod.rkt")
(define-runtime-path repro-path "../test/repro-regexp-provider-portability.rkt")

;; test-racket-executable : -> path?
;;   Resolve the Racket executable even when raco test changes directories.
(define (test-racket-executable)
  (define exec-file (find-system-path 'exec-file))
  (or (find-executable-path
       (path->complete-path exec-file (find-system-path 'orig-dir)))
      (find-executable-path exec-file)
      (error 'test-racket-executable "could not find current racket executable")))

(test-case "regexp provider slice is staged and enabled by default"
  (define slice (provider-slice-by-name 'regexp))
  (check-not-false slice)
  (check-true (provider-slice-default-enabled? slice))
  (check-equal? (provider-slice-status slice) 'active)
  (check-equal? (sort (provider-slice-exports slice) symbol<?)
                (sort webify-regexp-export-symbols symbol<?)))

(test-case "regexp ownership separates public provider names from literal helpers"
  (check-equal? (sort webify-regexp-provider-owned-symbols symbol<?)
                (sort webify-regexp-export-symbols symbol<?))
  (for ([sym (in-list webify-regexp-bootstrap-helper-symbols)])
    (check-false (memq sym webify-regexp-provider-owned-symbols)
                 (format "~a should remain a compiler literal helper" sym))))

(test-case "staged regexp source tree is copied under racket-src"
  (check-true (directory-exists? webify-regexp-source-root))
  (check-true (file-exists? webify-regexp-main-source))
  (check-true (file-exists? (build-path webify-regexp-source-root "../common/check.rkt")))
  (for ([relative (in-list '("main.zuo"
                             "parse/main.rkt"
                             "match/main.rkt"
                             "replace/main.rkt"
                             "analyze/validate.rkt"))])
    (check-true (file-exists? (build-path webify-regexp-source-root relative))
                relative)))

(test-case "regexp demod command uses the running Racket and repository adapter"
  (define cache-root (build-path (find-system-path 'temp-dir)
                                 "webracket-regexp-provider-test-cache"))
  (define command (webify-regexp-demod-command cache-root))
  (define-values (out-rktl dep-rktd demod-cache)
    (webify-regexp-cache-paths cache-root))
  (check-equal? (map (lambda (path) (simplify-path (string->path path))) command)
                (map simplify-path
                     (list (test-racket-executable) demod-tool webify-regexp-main-source
                           demod-cache out-rktl dep-rktd)))
  (define elsewhere (make-temporary-file "webracket-regexp-cwd-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-directory elsewhere])
        (check-equal? (webify-regexp-demod-command cache-root) command)))
    (lambda () (delete-directory/files elsewhere))))

(test-case "regexp demod cache invalidates when the source fingerprint changes"
  (define cache-root (make-temporary-file "webracket-regexp-cache-test-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (define-values (status-1 output-1 out-rktl-1)
        (webify-regexp-demod! #:cache-root cache-root #:force? #t))
      (check-equal? status-1 0 output-1)
      (check-true (file-exists? out-rktl-1))
      (define-values (status-2 output-2 out-rktl-2)
        (webify-regexp-demod! #:cache-root cache-root))
      (check-equal? status-2 0 output-2)
      (check-equal? out-rktl-2 out-rktl-1)
      (check-regexp-match #rx"using cached regexp demod linklet" output-2)
      (define fingerprint-path (path-add-extension out-rktl-1 #".fingerprint.rktd"))
      (call-with-output-file fingerprint-path
        (lambda (out) (write '(stale) out) (newline out))
        #:exists 'truncate/replace)
      (define-values (status-3 output-3 out-rktl-3)
        (webify-regexp-demod! #:cache-root cache-root))
      (check-equal? status-3 0 output-3)
      (check-equal? out-rktl-3 out-rktl-1)
      (check-false (regexp-match? #rx"using cached regexp demod linklet" output-3)))
    (lambda ()
      (with-handlers ([exn:fail:filesystem? void])
        (delete-directory/files cache-root)))))

(test-case "lowered regexp provider forms are cached with the source fingerprint"
  (define cache-path (webify-regexp-lowered-provider-cache-path #t))
  (with-handlers ([exn:fail:filesystem? void])
    (delete-file cache-path))
  (define forms-1 (regexp-provider-forms #:public-aliases? #t))
  (check-true (file-exists? cache-path))
  (define forms-2 (regexp-provider-forms #:public-aliases? #t))
  (check-equal? (length forms-2) (length forms-1))
  (check-true (positive? (length forms-2))))

(test-case "composed module caches track staged regexp source changes"
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "regexp-composed-cache-~a" 'directory local-root))
  (define cache-path (build-path work "composed.rktd"))
  ;; write-current! : -> void?
  ;;   Publish a composed module result with the actual staged provider dependency.
  (define (write-current!)
    (write-module-bridge-result-cache!
     cache-path '() '(regexp) (hasheq 'regexp 'support-provider)
     #f '() #f '() '() #f #f #t '(begin (void))))
  (dynamic-wind
    void
    (lambda ()
      (write-current!)
      (check-not-false (read-module-bridge-result-cache cache-path))
      (define cached (call-with-input-file cache-path read))
      (define source-recorded? #f)
      ;; older-source : any/c -> any/c
      ;;   Simulate a cache made before an implementation edit, without editing the checkout.
      (define (older-source datum)
        (cond
          [(and (list? datum) (= (length datum) 3)
                (equal? (car datum) "racket-src/regexp/common/error.rkt"))
           (set! source-recorded? #t)
           (list (car datum) (add1 (cadr datum)) (caddr datum))]
          [(pair? datum) (cons (older-source (car datum)) (older-source (cdr datum)))]
          [else datum]))
      (define stale-fingerprint (older-source (car cached)))
      (check-true source-recorded? "composed cache omits the regexp implementation")
      (call-with-output-file cache-path
        (lambda (out) (write (list stale-fingerprint (cadr cached)) out))
        #:exists 'truncate/replace)
      (check-false (read-module-bridge-result-cache cache-path))
      (write-current!)
      (check-not-false (read-module-bridge-result-cache cache-path)))
    (lambda () (delete-directory/files work))))

(test-case "regexp portability repro compiles and runs with bootstrap formatting"
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define tmp-dir (make-temporary-file "regexp-portability-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (define stdout (open-output-string))
      (define stderr (open-output-string))
      (define status
        (parameterize ([current-output-port stdout]
                       [current-error-port stderr])
          (system*/exit-code
           (test-racket-executable)
           "-y"
           (path->string webracket-rkt)
           "--no-stdlib"
           "--no-io-format-provider"
           "--no-expander-read-provider"
           "--no-expander-read-syntax-provider"
           "--no-split-runtime"
           "--dest" (path->string tmp-dir)
           "-r" (path->string repro-path))))
      (check-equal? status 0 (get-output-string stderr))
      (define in (open-input-string (get-output-string stdout)))
      (check-equal? (read in)
                    '(("string regexp" #t)
                      ("byte regexp" #t)
                      ("pregexp" #t)
                      ("byte pregexp" #t)
                      ("positions" #t)
                      ("replacement" #t)
                      ("literal identity" #t)))
      (check-true (eof-object? (read in))))
    (lambda ()
      (with-handlers ([exn:fail:filesystem? void])
        (delete-directory/files tmp-dir)))))

(module+ main
  (void))
