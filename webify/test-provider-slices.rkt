#lang racket/base

(require racket/file
         racket/string
         rackunit
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                  provider-slice-forms)
         "../pkgs/webracket-lib/compiler/webify/provider-slices.rkt"
         "test-module-support.rkt")

;; write-program! : path-string? string? -> void?
;;   Write a temporary source program for provider-slice smokes.
(define (write-program! path text)
  (call-with-output-file path
    (lambda (out) (display text out))
    #:exists 'truncate/replace))

;; run-temp-webracket : string? (listof string?) -> (values exact-integer? string?)
;;   Run a temporary source program through WebRacket.
(define (run-temp-webracket source args)
  (define source-dir (make-temporary-file "webracket-provider-slice-src-~a" 'directory))
  (define dest-dir   (make-temporary-file "webracket-provider-slice-dest-~a" 'directory))
  (define source-path (build-path source-dir "provider-slice.rkt"))
  (dynamic-wind
    void
    (lambda ()
      (write-program! source-path source)
      (run-webracket (append args
                             (list "--dest" (path->string dest-dir)
                                   (path->string source-path)))
                     source-dir
                     #:timeout-seconds 120
                     #:memory-mb 1024))
    (lambda ()
      (for ([dir (in-list (list source-dir dest-dir))])
        (with-handlers ([exn:fail:filesystem? void])
          (delete-directory/files dir))))))

;; run-temp-webracket/datum : any/c (listof string?) -> (values exact-integer? string?)
;;   Run a generated top-level datum through WebRacket.
(define (run-temp-webracket/datum source args)
  (define source-dir (make-temporary-file "webracket-provider-slice-src-~a" 'directory))
  (define dest-dir   (make-temporary-file "webracket-provider-slice-dest-~a" 'directory))
  (define source-path (build-path source-dir "provider-slice.rkt"))
  (dynamic-wind
    void
    (lambda ()
      (write-datum-program! source-path source)
      (run-webracket (append args
                             (list "--dest" (path->string dest-dir)
                                   (path->string source-path)))
                     source-dir
                     #:timeout-seconds 120
                     #:memory-mb 1024))
    (lambda ()
      (for ([dir (in-list (list source-dir dest-dir))])
        (with-handlers ([exn:fail:filesystem? void])
          (delete-directory/files dir))))))

(test-case "provider-slice report lists active and staged provider slices"
  (define report (string-join (provider-slice-report-lines) "\n"))
  (check-true (string-contains? report "io/format\tdefault: enabled") report)
  (check-true (string-contains? report "regexp\tdefault: enabled") report)
  (check-true (string-contains? report "whole staged regexp/ tree") report)
  (check-true (string-contains? report "expander/read\tdefault: disabled\tstatus: staged") report)
  (check-true (string-contains? report "io/print\tdefault: disabled\tstatus: staged") report)
  (check-true (string-contains? report "public aliases are available on demand") report))

(test-case "io/print provider slice exposes public aliases only on request"
  (define forms (provider-slice-forms 'io/print))
  (check-not-false
   (for/or ([form (in-list forms)])
     (and (pair? form)
          (eq? (car form) 'define)
          (eq? (cadr form) 'webify-io-print-export-cell$display))))
  (define public-forms (provider-slice-forms 'io/print #:public-aliases? #t))
  (for ([name '(display displayln newline print println write writeln)])
    (define alias
      `(define ,name
         (module-variable-ref
          ,(string->symbol (format "webify-io-print-export-cell$~a" name)))))
    (check-false (member alias forms))
    (check-not-false (member alias public-forms))))

(test-case "io/print provider slice private cells run through driver forms"
  (define provider-forms (provider-slice-forms 'io/print))
  (define-values (status output)
    (run-temp-webracket/datum
     `(begin
        ,@provider-forms
        (define provided-display
          (module-variable-ref webify-io-print-export-cell$display))
        (define provided-write
          (module-variable-ref webify-io-print-export-cell$write))
        (define provided-print
          (module-variable-ref webify-io-print-export-cell$print))
        (define provided-newline
          (module-variable-ref webify-io-print-export-cell$newline))
        (define out (open-output-string))
        (provided-display "hello" out)
        (provided-newline out)
        (provided-write '(1 2) out)
        (provided-newline out)
        (provided-print 'quoted out)
        (provided-newline out)
        (provided-print 'depth-one out 1)
        (provided-newline out)
        (provided-print '(a b) out)
        (provided-newline out)
        (provided-print '(a b) out 1)
        (provided-newline out)
        (print-as-expression #f)
        (provided-print 'plain out)
        (print-as-expression #t)
        (provided-newline out)
        (js-log (get-output-string out)))
     (list "-r" "--no-stdlib" "--no-io-format-provider")))
  (check-equal? status 0 output)
  (check-true
   (string-contains? output "hello\n(1 2)\n'quoted\ndepth-one\n'(a b)\n(a b)\nplain\n")
   output))

(test-case "provider cache flags expose verbose cache decisions"
  (define cache-dir (make-temporary-file "webracket-provider-cache-flag-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (define-values (status output)
        (run-temp-webracket
         "(js-log (regexp-match? #rx\"a\" \"cat\"))\n"
         (list "-v" "-r" "--no-stdlib" "--no-io-format-provider"
               "--provider-cache-dir" (path->string cache-dir)
               "--runtime-provider-cache-dir" (path->string cache-dir)
               "--clear-provider-cache"
               "--force-provider-cache-refresh")))
      (check-equal? status 0 output)
      (check-regexp-match #rx"provider-cache: provider cache directory:" output)
      (check-regexp-match #rx"provider-cache: regexp lowered forms miss" output)
      (check-regexp-match #rx"provider-cache: regexp demod miss" output)
      (check-regexp-match #rx"(?m:^true$)" output))
    (lambda ()
      (with-handlers ([exn:fail:filesystem? void])
        (delete-directory/files cache-dir)))))

(test-case "provider-backed format helpers are visible with --stdlib"
  (define-values (status output)
    (run-temp-webracket
     (string-append
      "(define out (open-output-string))\n"
      "(fprintf out \"io ~a ~s ~x ~o ~b ~c\" \"ok\" '(1 2) 255 8 5 #\\Z)\n"
      "(js-log (get-output-string out))\n"
      "(js-log (format \"fmt ~a ~v ~e~nnext\" 'ok \"vv\" '(err)))\n"
      "(js-log (format \"print ~v ~v\" 'quoted '(a b)))\n"
      "(print-as-expression #f)\n"
      "(js-log (format \"plain ~v ~v\" 'quoted '(a b)))\n"
      "(print-as-expression #t)\n")
     (list "-r" "--stdlib")))
  (check-equal? status 0 output)
  (check-regexp-match #rx"(?m:^io ok \\(1 2\\) ff 10 101 Z$)" output)
  (check-true (string-contains? output "fmt ok \"vv\" '(err)\nnext")
              output)
  (check-regexp-match #rx"(?m:^print 'quoted '\\(a b\\)$)" output)
  (check-regexp-match #rx"(?m:^plain quoted \\(a b\\)$)" output))

;; format-provider-probe-source : string?
;;   Exercise provider behavior through direct calls and procedure values.
(define format-provider-probe-source
  (string-append
   "(define saved-format format)\n"
   "(define saved-fprintf fprintf)\n"
   ;; The bootstrap formatter does not implement whitespace skipping after ~.
   "(js-log (format \"direct~\\n    ~a\" 'provider))\n"
   "(js-log (saved-format \"value~\\n    ~a\" 'provider))\n"
   "(define handler-out (open-output-string))\n"
   "(define original-handler (port-print-handler handler-out))\n"
   "(port-print-handler handler-out\n"
   "  (lambda (value port quote-depth) (write-string \"PROVIDER\" port) (void)))\n"
   "(fprintf handler-out \"direct=~v|\" 'value)\n"
   "(saved-fprintf handler-out \"value=~v\" 'value)\n"
   "(port-print-handler handler-out original-handler)\n"
   "(js-log (get-output-string handler-out))\n"))

;; script-format-provider-identity-source : string?
;;   Compare public procedure values with the staged provider's export cells.
(define script-format-provider-identity-source
  (string-append
   "(js-log (eq? format (module-variable-ref webify-io-format-export-cell$format)))\n"
   "(js-log (eq? fprintf (module-variable-ref webify-io-format-export-cell$fprintf)))\n"))

;; check-format-provider-output : string? -> void?
;;   Check behavior that distinguishes provider calls from bootstrap primitives.
(define (check-format-provider-output output)
  (check-regexp-match #rx"(?m:^directprovider$)" output)
  (check-regexp-match #rx"(?m:^valueprovider$)" output)
  (check-regexp-match #rx"(?m:^direct=PROVIDER[|]value=PROVIDER$)" output))

(test-case "io/format provider exposes private cells and public aliases"
  (define-values (status output)
    (run-temp-webracket
     (string-append
      "(define provider-format\n"
      "  (module-variable-ref webify-io-format-export-cell$format))\n"
      "(js-log (provider-format \"provider ~x ~o ~b ~c\" 255 8 5 #\\Z))\n"
      "(js-log (format \"public ~x\" 255))\n"
      script-format-provider-identity-source
      format-provider-probe-source)
     (list "-r" "--stdlib")))
  (check-equal? status 0 output)
  (check-regexp-match #rx"(?m:^provider ff 10 101 Z$)" output)
  (check-regexp-match #rx"(?m:^public ff$)" output)
  (check-equal? (regexp-match* #rx"(?m:^true$)" output) '("true" "true") output)
  (check-format-provider-output output))

(test-case "format provider is visible with --no-stdlib"
  (define-values (status output)
    (run-temp-webracket
     (string-append
      "(define out (open-output-string))\n"
      "(fprintf out \"no-stdlib ~x ~o ~b ~c\" 255 8 5 #\\Z)\n"
      "(js-log (get-output-string out))\n"
      "(js-log (format \"fmt ~a ~e\" 'ok '(err)))\n"
      script-format-provider-identity-source
      format-provider-probe-source)
     (list "-r" "--no-stdlib")))
  (check-equal? status 0 output)
  (check-regexp-match #rx"(?m:^no-stdlib ff 10 101 Z$)" output)
  (check-regexp-match #rx"(?m:^fmt ok '\\(err\\)$)" output)
  (check-equal? (regexp-match* #rx"(?m:^true$)" output) '("true" "true") output)
  (check-format-provider-output output))

(test-case "module format uses its provider without top-level provider injection"
  (define-values (status output)
    (run-temp-webracket
     (string-append "#lang webracket/base\n" format-provider-probe-source)
     (list "-r" "--no-stdlib" "--no-io-format-provider")))
  (check-equal? status 0 output)
  (check-format-provider-output output))

(test-case "format provider routes ~v through the print handler"
  (define-values (status output)
    (run-temp-webracket
     (string-append
      "(define out (open-output-string))\n"
      "(port-print-handler out (lambda (v o quote-depth) (write-string \"PRINTED\" o)))\n"
      "(fprintf out \"~a|~v\" \"x\" \"x\")\n"
      "(js-log (get-output-string out))\n")
     (list "-r" "--no-stdlib")))
  (check-equal? status 0 output)
  (check-regexp-match #rx"(?m:^x\\|PRINTED$)" output))

;; bootstrap-format-probe-source : string?
;;   Keep the original repro and exercise primitive calls and procedure values.
(define bootstrap-format-probe-source
  (string-append
   "(js-log (format \"fmt ~a\" 'nope))\n"
   "(define saved-format format)\n"
   "(js-log (saved-format \"saved ~a\" 'ok))\n"
   "(define out (open-output-string))\n"
   "(fprintf out \"direct ~a;\" 'ok)\n"
   "(define saved-fprintf fprintf)\n"
   "(saved-fprintf out \"saved ~a\" 'ok)\n"
   "(js-log (get-output-string out))\n"))

;; check-bootstrap-format-output : string? -> void?
;;   Check the retained single-file formatting surface with no provider.
(define (check-bootstrap-format-output output)
  (check-regexp-match #rx"(?m:^fmt nope$)" output)
  (check-regexp-match #rx"(?m:^saved ok$)" output)
  (check-regexp-match #rx"(?m:^direct ok;saved ok$)" output))

(test-case "bootstrap format remains available without stdlib or io/format provider"
  (define-values (status output)
    (run-temp-webracket
     bootstrap-format-probe-source
     (list "-r" "--no-stdlib" "--no-io-format-provider")))
  (check-equal? status 0 output)
  (check-bootstrap-format-output output))

(test-case "regexp provider is visible with --no-stdlib"
  (define-values (status output)
    (run-temp-webracket
     (string-append
      "(js-log (regexp? (regexp \"a\")))\n"
      "(js-log (regexp-match? (regexp \"a+\") \"cat\"))\n"
      "(js-log (regexp-replace* (regexp \"a\") \"banana\" \"o\"))\n")
     (list "-r" "--no-stdlib" "--no-io-format-provider")))
  (check-equal? status 0 output)
  (check-equal? (regexp-match* #rx"(?m:^true$)" output) '("true" "true"))
  (check-regexp-match #rx"(?m:^bonono$)" output))

(test-case "regexp provider covers literals, captures, positions, bytes, and pregexp"
  (define-values (status output)
    (run-temp-webracket
     (string-append
      "(js-log (regexp-match? #rx\"a+\" \"cat\"))\n"
      "(js-log (regexp-match? #px\"(a|b)+\" \"zzabba\"))\n"
      "(js-log (regexp-match? #rx\"^a\" \"ba\"))\n"
      "(js-log (regexp-match? #rx\"^a\" \"ab\"))\n"
      "(js-log (regexp-match? #rx#\"a\" #\"cat\"))\n"
      "(js-log (regexp-match #rx\"(a)\" \"cat\"))\n"
      "(js-log (regexp-match-positions #rx\"a\" \"cat\"))\n"
      "(js-log (regexp-replace #rx\"a\" \"cat\" \"o\"))\n"
      "(js-log (regexp-replace* #rx\"a\" \"banana\" \"o\"))\n")
     (list "-r" "--no-stdlib" "--no-io-format-provider")))
  (check-equal? status 0 output)
  (check-equal? (regexp-match* #rx"(?m:^(true|false)$)" output)
                '("true" "true" "false" "true" "true"))
  (check-regexp-match #rx"(?m:^\\(\"a\" \"a\"\\)$)" output)
  (check-regexp-match #rx"(?m:^\\(\\(1 \\. 2\\)\\)$)" output)
  (check-regexp-match #rx"(?m:^cot$)" output)
  (check-regexp-match #rx"(?m:^bonono$)" output))

(test-case "bootstrap format remains available with stdlib and no io/format provider"
  (define-values (status output)
    (run-temp-webracket
     bootstrap-format-probe-source
     (list "-r" "--stdlib" "--no-io-format-provider")))
  (check-equal? status 0 output)
  (check-bootstrap-format-output output))

(module+ main
  (void))
