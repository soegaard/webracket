#lang racket

(require json rackunit racket/runtime-path)
(define-runtime-path repo "..")
(define driver (build-path repo "pkgs/webracket-lib/compiler/build-modules.rkt"))
(define work (make-temporary-file "parallel-expansion-~a" 'directory (build-path repo "local")))
(define results '())

;; put! : path? string? -> void?
;;   Write controlled sources and evidence below local/.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; invoke : path-string? list? -> (values integer? string? string?)
;;   Capture exact output with the installed Racket and project collection roots.
(define (invoke executable arguments)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (putenv "PLTCOLLECTS" (format "~a:~a:" work (build-path repo "pkgs")))
      (apply system*/exit-code executable (map (lambda (x) (if (path? x) (path->string x) x)) arguments))))
  (values status (get-output-string out) (get-output-string err)))

;; build! : string? path? integer? -> hash?
;;   Require a successful build and save the expansion scheduling trace.
(define (build! label source count)
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
            (list "-y" driver "--dest" (build-path work (format "output-~a" count))
                  "--artifact-cache" (build-path work "store") "--prefix" "app"
                  "--jobs" (number->string count) "--strip-wasm-names" source)))
  (put! (build-path work (string-append label ".log")) (string-append out err))
  (unless (zero? status) (error 'parallel-expansion "~a: ~a~a" label out err))
  (check-equal? err "")
  (define result (hash-set (string->jsexpr out) 'case label))
  (set! results (append results (list result)))
  result)

;; signal-form : path? list? -> string?
;;   Emit a macro that records its expansion once and waits for its sibling.
(define (signal-form marker siblings)
  (format
   "(define-syntax (ready stx)\n (call-with-output-file ~s (lambda (out) (displayln 'expanded out)) #:exists 'append)\n (define deadline (+ (current-inexact-milliseconds) 10000))\n (let wait ()\n  (unless (andmap file-exists? '~s)\n   (when (> (current-inexact-milliseconds) deadline) (error 'ready \"expansion siblings did not overlap\"))\n   (sleep 0.01) (wait)))\n #'(void))\n(ready)\n"
   (path->string marker) (map path->string siblings)))

(for ([count '(2 4)])
  (test-case (format "~a workers overlap real macro expansion without replay or syntactic require guesses" count)
    (define source (build-path work (format "source-~a" count)))
    (define main (build-path source "main.rkt"))
    (define markers (for/list ([name '("left" "right")]) (build-path work (format "~a-~a.effects" name count))))
    (put! (build-path source "shared.rkt") "#lang racket/base\n(provide shared)\n(define shared 41)\n")
    (for ([name '("left" "right")] [marker (in-list markers)] [delta '(0 1)])
      (put! (build-path source (string-append name ".rkt"))
            (string-append
             "#lang racket/base\n(require (for-syntax racket/base))\n"
             (signal-form marker markers)
             ;; This dependency is discovered only when the macro expands.
             "(define-syntax (imports stx) (datum->syntax stx '(require \"shared.rkt\")))\n(imports)\n"
             ;; The spelling require is not sufficient to infer a dependency.
             "(define ignored (let-syntax ([require (syntax-rules () [(_ ignored) 7])]) (require \"must-not-exist.rkt\")))\n"
             (format "(provide ~a)\n(define ~a (+ shared ~a))\n" name name delta))))
    (put! main "#lang webracket/base\n(require \"left.rkt\" \"right.rkt\")\n(js-log left)\n(js-log right)\n")
    (define result (build! (format "overlap-~a" count) main count))
    (check-true (<= 2 (hash-ref result 'peakExpansionWorkers) count))
    (define starts (filter (lambda (e) (equal? (hash-ref e 'kind) "start")) (hash-ref result 'expansionWorkerEvents)))
    (check-equal? (length (filter (lambda (e) (equal? (hash-ref e 'module) "app/shared")) starts)) 1)
    (for ([marker (in-list markers)]) (check-equal? (file->string marker) "expanded\n"))
    (define-values (status out err) (invoke (find-executable-path "node") (list (hash-ref result 'host))))
    (check-equal? status 0 err)
    (check-equal? err "")
    (check-equal? out "41\n42\n#<void>\n")
    (put! (build-path work (format "overlap-~a.execution.json" count))
          (jsexpr->string (hasheq 'exitCode status 'stdout out 'stderr err)))
    (define cached (build! (format "no-op-~a" count) main count))
    (for ([key '(expansions compilations links expansionWorkerProcesses workerProcesses)])
      (check-equal? (hash-ref cached key) 0))
    (for ([marker (in-list markers)]) (check-equal? (file->string marker) "expanded\n"))))

(test-case "a dependency cycle across suspended expansion jobs reports an error"
  (define source (build-path work "cycle"))
  (put! (build-path source "main.rkt") "#lang webracket/base\n(require \"a.rkt\")\n")
  (put! (build-path source "a.rkt") "#lang racket/base\n(require \"b.rkt\")\n")
  (put! (build-path source "b.rkt") "#lang racket/base\n(require \"a.rkt\")\n")
  (define-values (status out err)
    (invoke (find-system-path 'exec-file)
            (list "-y" driver "--dest" (build-path work "cycle-output")
                  "--artifact-cache" (build-path work "store") "--prefix" "cycle"
                  "--jobs" "2" (build-path source "main.rkt"))))
  (put! (build-path work "cycle.log") (string-append out err))
  (check-not-equal? status 0)
  (check-regexp-match #rx"expansion dependency cycle" err)
  (check-false (file-exists? (build-path work "cycle-output/build.json"))))

(put! (build-path work "results.json") (jsexpr->string (hasheq 'operations results)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
