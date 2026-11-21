#lang racket/base

(require racket/file
         racket/path
         racket/port
         racket/runtime-path
         racket/system
         rackunit)

(define-runtime-path repo-root "..")
(define-runtime-path webracket-rkt "../webracket.rkt")
(define-runtime-path direct-repro "repro-current-print-void.rkt")
(define-runtime-path initialization-repro "repro-read-syntax-initialization-output.rkt")
(define-runtime-path values-fixture "bootstrap-current-print-values.rkt")
(define-runtime-path zero-arguments-repro "repro-print-values-zero-arguments.rkt")
(define-runtime-path direct-values-fixture "bootstrap-print-values.rkt")

;; test-racket-executable : -> path?
;;   Resolve the running Racket independently of the test working directory.
(define (test-racket-executable)
  (define exec-file (find-system-path 'exec-file))
  (or (find-executable-path
       (path->complete-path exec-file (find-system-path 'orig-dir)))
      (find-executable-path exec-file)
      (error 'test-racket-executable "could not find current racket executable")))

;; check-program-output : path? string? string? [#:syntax-provider? boolean?] -> void?
;;   Compile and run a fixture with isolated caches, checking every output byte.
(define (check-program-output source runtime-flag expected #:syntax-provider? [syntax-provider? #f])
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define tmp-dir (make-temporary-file "bootstrap-printer-~a" 'directory local-root))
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
           (if syntax-provider? "--expander-read-syntax-provider" "--no-expander-read-syntax-provider")
           runtime-flag
           "--provider-cache-dir" (path->string cache-root)
           "--runtime-provider-cache-dir" (path->string cache-root)
           "--dest" (path->string tmp-dir) "-r" (path->string source))))
      (check-equal? status 0 (string-append (get-output-string stdout) (get-output-string stderr)))
      (check-equal? (get-output-string stderr) "")
      (check-equal? (get-output-string stdout) expected)
      (printf "bootstrap-printer-output: ~a ~a ~s\n"
              runtime-flag (file-name-from-path source) (get-output-string stdout))
      (flush-output))
    (lambda () (delete-directory/files tmp-dir))))

(define expected-values
  '(("stable default" #t) ("one argument" #t)
    ("suppressed return" #t) ("printed return" #t)
    ("print-values preserves void and order" #t)
    ("custom printer receives void" #t) ("custom printer preserves values" #t)
    ("restored default" #t) ("restored suppression" #t)))

(define expected-direct-values
  '(("zero tail" #t) ("zero non-tail" #t) ("zero effect" #t) ("zero binding" #t)
    ("one direct" #t) ("one void is one value" #t)
    ("multiple direct and evaluation order" #t)
    ("apply zero" #t) ("apply multiple" #t)
    ("consumer zero" #t) ("consumer multiple" #t)
    ("restored printer" #t) ("default preserves values and suppresses void" #t)))

(for ([runtime-flag (in-list '("--no-split-runtime" "--split-runtime"))])
  (test-case (format "~a: direct default printer suppresses void" runtime-flag)
    (check-program-output direct-repro runtime-flag "#t\n"))
  (test-case (format "~a: syntax-reader initialization suppresses void" runtime-flag)
    (check-program-output initialization-repro runtime-flag "#t\n" #:syntax-provider? #t))
  (test-case (format "~a: printer dispatch and returned values" runtime-flag)
    (check-program-output
     values-fixture runtime-flag
     (string-append "default-nonvoid\nfalse\n17\nafter-void\nexplicit-log\nundefined\n"
                    (format "~s\n" expected-values))))
  (test-case (format "~a: direct print-values accepts zero arguments" runtime-flag)
    (check-program-output zero-arguments-repro runtime-flag "()\n"))
  (test-case (format "~a: direct and indirect print-values preserve values" runtime-flag)
    (check-program-output
     direct-values-fixture runtime-flag
     (string-append "direct-default\n42\n" (format "~s\n" expected-direct-values)))))

(module+ main
  (void))
