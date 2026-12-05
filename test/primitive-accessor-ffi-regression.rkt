#lang racket

;; Exercise the normal CLI with an FFI override on either side of the fold.
(require json rackunit racket/runtime-path)

(define-runtime-path repo/relative "..")
(define repo (simplify-path repo/relative))
(define work (make-temporary-file "primitive-accessor-ffi-~a" 'directory (build-path repo "local")))
(define scratch (build-path work "scratch"))
(define source (build-path work "probe.rkt"))
(define operations '())

(display-to-file
 #<<SOURCE
(define (probe x) (car (cons x 7)))
(define (probe-first-class x)
  (apply car (list (apply cons (list x 7)))))
(define (run thunk)
  (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (thunk 4)))
(displayln (list (run probe) (run probe-first-class) (append '(1) '(2))))
SOURCE
 source)

;; invoke! : string? path? list? -> string?
;;   Save exact compile and execution output and require an empty error stream.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err])
      (apply system*/exit-code executable (map ~a args))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (set! operations (cons (hasheq 'case label 'status status 'stdout stdout 'stderr stderr 'args (map ~a args))
                         operations))
  (unless (zero? status)
    (error 'primitive-accessor-ffi "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "" label)
  stdout)

(dynamic-wind
 void
 (lambda ()
   (for* ([binding '(car cons)]
          [runtime '("split-runtime" "no-split-runtime" "split-runtime-sidecar")]
          [simplify? '(#f #t)])
     (define label (format "~a-~a-simplify-~a" binding runtime simplify?))
     (test-case label
       (define ffi (build-path work (format "~a.ffi" binding)))
       (define args (if (eq? binding 'car) '(boolean) '(boolean boolean)))
       (display-to-file
        (format "(define-foreign ~a #:module \"standard\" #:name \"truthy?\" (-> ~s (boolean)))\n"
                binding args)
        ffi #:exists 'truncate)
       (define dest (build-path scratch label))
       (define passes (build-path scratch (string-append label "-passes")))
       (define runtime-options
         (if (equal? runtime "split-runtime-sidecar")
             '("--split-runtime" "--split-runtime-ffi-module")
             (list (string-append "--" runtime))))
       (check-equal?
        (invoke! (string-append label "-compile") (find-system-path 'exec-file)
                 (append (list "-y" (build-path repo "webracket.rkt"))
                         runtime-options
                         (list "--node" "--no-stdlib" "--no-io-format-provider"
                               "--ffi" ffi "--dest" dest
                               "--dump-passes" passes "--dump-passes-limit" "4")
                         (if simplify? '("--enable-simplify") '())
                         (list source)))
        "" label)
       (when (equal? runtime "split-runtime-sidecar")
         (check-true (pair? (find-files (lambda (path) (regexp-match? #rx"webracket-ffi-.*[.]wasm$" path)) dest))
                     label))
       (define simplified-path (build-path passes "3-simplify-LFE.sexp"))
       (define simplified (call-with-input-file simplified-path read))
       (copy-file simplified-path (build-path work (string-append label "-simplified.sexp")))
       (check-not-false (member '(define-values (probe) (λ (x) (car (cons x '7)))) (cdr simplified)) label)
       (define actual (invoke! label (find-executable-path "node") (list (build-path dest "probe.js"))))
       (printf "~a actual output: ~s\n" label actual)
       (check-equal? actual (if (eq? binding 'car) "(#t #t (1 2))\n#<void>\n"
                                                  "(contract contract (1 2))\n#<void>\n")
                     label))))
 (lambda ()
   (with-handlers ([exn:fail:filesystem? (lambda (_) (delete-directory/files scratch #:must-exist? #f))])
     (delete-directory/files scratch #:must-exist? #f))))

(call-with-output-file (build-path work "results.json")
  (lambda (out)
    (write-json (hasheq 'operations (reverse operations) 'scratchRemoved (not (directory-exists? scratch))
                        'browsers '()) out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
