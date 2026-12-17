#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/string racket/system
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path local "../local")

;; check-program : path? string? datum? string? * -> void?
;;   Compare the split runtime's result with native Racket on the same form.
(define (check-program work name program . flags)
  (define source (build-path work (string-append name ".rkt")))
  (define expected (format "~s" (eval program (make-base-namespace))))
  (write-to-file (list 'format "~s" program) source)
  (define args
    (list->vector
     (append flags
             (list "--split-runtime" "--no-stdlib" "--no-io-format-provider"
                   "--no-expander-read-provider" "--no-expander-read-syntax-provider"
                   "--provider-cache-dir" (path->string (build-path work "providers"))
                   "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
                   "--dest" (path->string work) (path->string source)))))
  (check-equal? (run-webracket-cli-command (parse-webracket-cli args)) 0)
  (define actual
    (with-output-to-string
      (lambda ()
        (check-true (system* (find-executable-path "node") (path-replace-extension source #".js"))))))
  (check-equal? (string-trim actual) expected name))

(define callbacks
  '(let ()
     (define (run tag)
       (define (accept? x) (eq? x tag))
       (define (handle x) (values x tag))
       (with-handlers ([accept? handle]) (raise tag)))
     (define (outer x) x)
     (define first-rest (case-lambda [(x . xs) xs] [(x) 'late]))
     (list (call-with-values (lambda () (run 'captured)) list)
           (with-handlers ([symbol? first-rest]) (raise 'rest))
           (with-handlers ([symbol? outer])
             (with-handlers ([symbol? (lambda (_) (raise 'again))]) (raise 'first)))
           (with-handlers ([symbol? outer])
             (with-handlers ([(lambda (_) (raise 'predicate)) outer]) (raise 'first)))
           (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)])
             (with-handlers ([symbol? (lambda (x y) x)]) (raise 'wrong))))))

(module+ test
  (make-directory* local)
  (define work (make-temporary-file "runtime-args-~a" 'directory local))
  (dynamic-wind
    void
    (lambda ()
      (check-program work "callbacks" callbacks)
      (check-program work "debug" callbacks "--debug-procedures" "--debug-allocations")
      (check-program
       work "search"
       '(let ()
          (define seen '())
          (define (miss . xs)
            (set! seen (cons xs seen))
            #f)
          (define (unexpected _) (error 'unexpected))
          (define (run fail?)
            (with-handlers ([miss unexpected]
                            [miss unexpected]
                            [symbol? (lambda (x) (values x 'caught))])
              (if fail? (raise 'hi) (values 1 2))))
          (list (call-with-values (lambda () (run #f)) list)
                seen
                (call-with-values (lambda () (run #t)) list)
                seen
                (with-handlers ([symbol? (lambda (x) x)])
                  (with-handlers ([number? unexpected]) (raise 'original))))))
      (check-program
       work "defaults"
       '(let ()
          (define h (make-hash))
          (define (default . xs) xs)
          (hash-set! h 'present 42)
          (list (hash-ref h 'present (lambda () (error 'unexpected)))
                (hash-ref h 'absent 'missing)
                (hash-ref h 'absent default)
                (hash-ref h 'absent (lambda () (hash-ref h 'inner (lambda () 'nested))))
                (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)])
                  (hash-ref h 'absent (lambda (x) x)))))))
    (lambda () (delete-directory/files work))))
