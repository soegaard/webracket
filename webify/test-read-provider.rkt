#lang racket/base

(require racket/file
         racket/list
         racket/path
         racket/runtime-path
         racket/system
         rackunit
         "../pkgs/webracket-lib/compiler/webify/module-adapter.rkt"
         "../pkgs/webracket-lib/compiler/webify/read-provider.rkt")

(define-runtime-path repo-root "..")
(define-runtime-path webracket-rkt "../webracket.rkt")
(define-runtime-path demod-tool "../pkgs/webracket-lib/compiler/webify/read-demod.rkt")
(define-runtime-path repro-path "../test/repro-expander-read-provider-portability.rkt")

;; test-racket-executable : -> path?
;;   Resolve the running Racket even when raco test changes directories.
(define (test-racket-executable)
  (define exec-file (find-system-path 'exec-file))
  (or (find-executable-path
       (path->complete-path exec-file (find-system-path 'orig-dir)))
      (find-executable-path exec-file)
      (error 'test-racket-executable "could not find current racket executable")))

(test-case "reader demod command uses the running Racket and repository adapter"
  (define cache-root (build-path (find-system-path 'temp-dir) "webracket-read-command-test"))
  (define command (webify-read-demod-command cache-root))
  (define-values (out-rktl dep-rktd demod-cache) (webify-read-cache-paths cache-root))
  (check-equal? (map (lambda (path) (simplify-path (string->path path))) command)
                (map simplify-path
                     (list (test-racket-executable) demod-tool webify-read-provider-source
                           demod-cache out-rktl dep-rktd)))
  (define elsewhere (make-temporary-file "webracket-read-cwd-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-directory elsewhere])
        (check-equal? (webify-read-demod-command cache-root) command)))
    (lambda () (delete-directory/files elsewhere))))

(test-case "expander/read provider demodularizes and caches"
  (define cache-dir (make-temporary-file "webracket-read-provider-cache-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (define-values (status output out-rktl)
        (webify-read-demod! #:cache-root cache-dir #:force? #t))
      (check-equal? status 0 output)
      (check-true (file-exists? out-rktl))
      (define-values (status2 output2 out-rktl2)
        (webify-read-demod! #:cache-root cache-dir))
      (check-equal? status2 0 output2)
      (check-equal? out-rktl2 out-rktl)
      (check-true (regexp-match? #rx"cached expander/read" output2)))
    (lambda ()
      (with-handlers ([exn:fail:filesystem? void])
        (delete-directory/files cache-dir)))))

(test-case "expander/read provider exposes Webify-owned export names"
  (define cache-dir (make-temporary-file "webracket-read-provider-cache-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (define lk
        (webify-read-linklet #:cache-root cache-dir #:force? #t))
      (check-equal? (take lk 2) '(linklet ()))
      (define-values (_provider-stx exports _exports-info)
        (webify-linklet-first-slice-top-level
         lk
         #:define-export-aliases? #f
         #:serializable?-box     #f
         #:datum-intern?         #f
         #:target                #f
         #:allow-set!-undefined? #f
         #:unsafe-mode?          #f
         #:enforce-constant?     #t
         #:allow-inline?         #t
         #:no-prompt?            #f
         #:prim-knowns           (hasheq)
         #:primitives            (hasheq)
         #:compiler-query        (lambda (v) #f)
         #:get-import-knowns     (lambda (key) (values #f #f #f))
         #:import-keys           #f))
      (check-equal? (sort exports symbol<?)
                    (sort webify-read-export-symbols symbol<?)))
    (lambda ()
      (with-handlers ([exn:fail:filesystem? void])
        (delete-directory/files cache-dir)))))

(test-case "reader portability repro compiles and runs from an empty provider cache"
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define tmp-dir (make-temporary-file "read-portability-~a" 'directory local-root))
  (define cache-root (build-path tmp-dir "provider-cache"))
  (dynamic-wind
    void
    (lambda ()
      (define stdout (open-output-string))
      (define stderr (open-output-string))
      (define status
        (parameterize ([current-output-port stdout]
                       [current-error-port stderr])
          (system*/exit-code
           (test-racket-executable) "-y" (path->string webracket-rkt)
           "--no-stdlib" "--no-io-format-provider" "--expander-read-provider"
           "--no-expander-read-syntax-provider" "--no-split-runtime"
           "--provider-cache-dir" (path->string cache-root)
           "--runtime-provider-cache-dir" (path->string cache-root)
           "--dest" (path->string tmp-dir)
           "-r" (path->string repro-path))))
      (check-equal? status 0 (get-output-string stderr))
      (define in (open-input-string (get-output-string stdout)))
      (check-equal? (read in)
                    '(("list" #t) ("number" #t) ("eof" #t) ("current input port" #t)
                      ("number conversion" #t) ("unicode string" #t)
                      ("vector" #t) ("hash" #t) ("regexp" #t)
                      ("parameter initialization" #t) ("parameter mutation" #t)))
      (check-true (eof-object? (read in))))
    (lambda () (delete-directory/files tmp-dir))))

(module+ main
  (void))
