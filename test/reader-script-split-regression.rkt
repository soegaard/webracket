#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/string racket/system
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path local "../local")

(module+ test
  (make-directory* local)
  (define work (make-temporary-file "reader-split-~a" 'directory local))

  ;; build! : string? datum? string? string? * -> (or/c #f string?)
  ;;   Compile and execute a fresh script, returning its provider filename if present.
  (define (build! name form expected . flags)
    (define source (build-path work (string-append name ".rkt")))
    (define host   (path-replace-extension source #".js"))
    (write-to-file form source #:exists 'replace)
    (define args
      (append (list "--split-runtime" "--no-stdlib" "--no-io-format-provider"
                    "--expander-read-provider" "--no-expander-read-syntax-provider"
                    "--provider-cache-dir" (path->string (build-path work "providers"))
                    "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
                    "--dest" (path->string work))
              flags (list (path->string source))))
    (check-equal? (run-webracket-cli-command (parse-webracket-cli (list->vector args))) 0)
    (define output
      (with-output-to-string
        (lambda () (check-true (system* (find-executable-path "node") host)))))
    (check-equal? (string-trim output) expected name)
    (define provider (regexp-match #rx"webracket-providers-[a-f0-9]+[.]wasm" (file->string host)))
    (and provider (car provider)))

  (dynamic-wind
    void
    (lambda ()
      (define first '(let () (read (open-input-string "42"))))
      (define cold-log (open-output-string))
      (define provider
        (parameterize ([current-output-port cold-log])
          (build! "first" first "42" "--timings")))
      (for ([label '("reader-preparation" "regexp-linklet" "read-linklet"
                     "lowering-and-analysis" "reader-fragment-compile" "reader-module-prepare"
                     "split-runtime-provider:write-wat" "split-runtime-provider:assemble-wasm")])
        (check-true (string-contains? (get-output-string cold-log) label) label))
      (check-not-false provider)
      (define intermediate (build-path work "providers" "module-bridge-provider-compiled-fragments"))
      (check-false (directory-exists? intermediate))
      ;; The next script must materialize the missing output from the Wasm cache.
      (define binary (build-path work provider))
      (define initial (file->bytes binary))
      (delete-file binary)
      (check-equal?
       (build! "second"
               '(let ([p (open-input-string "1 2")])
                  (define r read)
                  (list (r p) (let ([read add1]) (read 2)) (r p)))
               "(1 3 2)")
       provider)
      (check-equal? (file->bytes binary) initial)
      (check-false (directory-exists? intermediate))
      ;; The same provider may need different exports for the next client.
      (define other
        (build! "number" '(let () (string->number "123")) "123"))
      (check-not-false other)
      (check-not-equal? other provider)
      ;; Provider parameters must share the runtime's dynamic binding chain.
      (check-not-false
       (build! "reader-parameters"
               '(let ()
                  (define mode read-decimal-as-inexact)
                  (define (number) (read (open-input-string "1.2 ")))
                  (list (parameter? mode)
                        (procedure-arity mode)
                        (parameterize ([mode #f])
                          (list (number)
                                (parameterize ([mode 'truthy])
                                  (list (mode) (number) (begin (mode #f) (number))))
                                (mode)))
                        (mode)
                        (parameterize ([read-single-flonum #t]) (read-single-flonum))
                        (parameterize ([read-cdot #t]) (number))
                        (parameterize ([current-readtable (make-readtable #f #\1 #\space #f)])
                          (number))
                        (with-handlers ([exn:fail? (lambda (_) (mode))])
                          (parameterize ([mode #f]) (error 'unwind "failure")))
                        (with-handlers ([exn:fail? (lambda (_) 'rejected)])
                          (parameterize ([current-readtable 1]) 'bad))
                        (number)))
               "(#t (0 1) (6/5 (#t 1.2 6/5) #f) #t #t (#%dot 1 2) 0.2 #t rejected 1.2)"))
      (check-equal?
       (build! "short-decimals"
               '(let ([p (open-input-string "513.871 -0.0 +999999.9 #e1.25 1e-2")])
                  (list (eqv? (read p) 513.871)
                        (eqv? (read p) -0.0)
                        (eqv? (read p) 999999.9)
                        (equal? (read p) 5/4)
                        (eqv? (read p) 0.01)))
               "(#t #t #t #t #t)")
       provider)
      ;; The portable host stub also produces correct answers, so verify
      ;; that the staged reader calls the actual scanner.
      (check-true
       (string-contains?
        (file->string (path-replace-extension (build-path work provider) #".compact.wat"))
        "call $webify-try-short-decimal "))
      (check-equal?
       (build! "decimal-position"
               '(let ([p (open-input-string " \r\n\t-0.0 1.2e3 1.25x +12.3456")])
                  (port-count-lines! p)
                  (define z (read p))
                  (define-values (line column position) (port-next-location p))
                  (list (eqv? z -0.0) line column position
                        (eqv? (peek-char p) #\space)
                        (eqv? (read p) 1200.0)
                        (eq? (read p) '1.25x)
                        (eqv? (read p) 12.3456)
                        (eof-object? (read p))))
               "(#t 2 12 8 #t #t #t #t #t)")
       provider)
      (check-equal?
       (build! "decimal-fallback"
               '(let ([p (open-input-string
                          "1.25λ 0.125;skip\n 1.2345678 1.2|x| 1.0(2) 32.0")])
                  (list (eq? (read p) '1.25λ)
                        (eqv? (read p) 0.125)
                        (eqv? (read p) 1.2345678)
                        (eq? (read p) '1.2x)
                        (eqv? (read p) 1.0)
                        (equal? (read p) '(2))
                        (eqv? (read p) 32.0)))
               "(#t #t #t #t #t #t #t)")
       provider)
      (check-equal?
       (build! "symbols"
               '(let ([p (open-input-string "(alpha i A1 |123| #xface 1e2)")])
                  (equal? (read p) '(alpha i A1 |123| 64206 100.0)))
               "#t")
       provider)
      (check-equal?
       (build! "delimiters"
               '(let ([p (open-input-string "(λ\u2003a.b[x] 'y; comment\n|a b|)")])
                  (equal? (read p) '(λ a.b (x) (quote y) |a b|)))
               "#t")
       provider)
      (check-equal?
       (build! "sequence-elements"
               '(let ([p (open-input-string "(#;skip [|a b| x\\ y] . tail) (#;1 2) after")])
                  (list (equal? (read p) '((|a b| |x y|) . tail))
                        (equal? (read p) '(2))
                        (eq? (read p) 'after)
                        (eof-object? (read p))))
               "(#t #t #t #t)")
       provider)
      (define log (open-output-string))
      (define warm-log (open-output-string))
      (parameterize ([current-error-port log] [current-output-port warm-log])
        (check-equal? (build! "again" first "42" "--verbose" "--timings") provider))
      (define report (get-output-string warm-log))
      (check-true (string-contains? report "reader-preparation"))
      (check-true (string-contains? report "split-runtime-provider:materialize-wasm-hit"))
      (for ([label '("regexp-linklet" "read-linklet" "reader-fragment-compile"
                     "reader-module-prepare" "split-runtime-provider:write-wat"
                     "split-runtime-provider:assemble-wasm")])
        (check-false (string-contains? report label) label))
      (check-true (string-contains? (get-output-string log) "reader provider analysis hit"))
      ;; Removing a lowered file invalidates the in-memory analysis.
      (define lowered (build-path work "runtime" "expander-read-provider.rktd"))
      (delete-file lowered)
      (check-equal? (build! "rebuilt" first "42") provider)
      (check-true (file-exists? lowered))
      (check-false (build! "inline" first "42" "--no-split-runtime-provider-module")))
    (lambda () (delete-directory/files work))))
