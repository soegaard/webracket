#lang racket/base

(require json rackunit racket/file racket/port racket/runtime-path racket/string racket/system
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         (only-in "../pkgs/webracket-lib/compiler/assembler.rkt" wasm-tools-executable)
         (only-in "../pkgs/webracket-lib/compiler/module-artifact.rkt"
                  artifact-binary-path read-module-interface))

(define-runtime-path local "../local")

(define library
  "#lang webracket/base
(provide choose rest-first later exact-values)
(define (make k)
  (case-lambda [(x) (+ k x)]
               [(x y) (+ k (+ x y))]
               [(x y z) (+ k (+ x (+ y z)))]))
(define choose (make 10))
(define rest-first (case-lambda [(x . xs) xs] [(x) 'late]))
(define later (case-lambda [(x y . xs) 'many] [(x) x]))
(define exact-values (case-lambda [(x) (values x (+ x 1))] [() 0]))\n")

;; The client has no local case-lambda. Each dispatcher must handle procedures
;; loaded from another module, including a call through a first-class alias.
(define client
  "#lang webracket/base
(require \"library.rkt\")
(define alias choose)
(displayln
 (list (choose 3) (alias 2 4) (choose 1 2 3) (rest-first 7) (later 8)
       (call-with-values (lambda () (exact-values 12)) list)
       (exact-values)
       (with-handlers ([exn:fail:contract:arity? (lambda (_) 'wrong-arity)])
         (exact-values 1 2))))\n")

;; capture : path? path-string? * -> string?
;;   Require successful execution and return stdout for the result or code check.
(define (capture exe . args)
  (with-output-to-string (lambda () (check-true (apply system* exe args)))))

(module+ test
  (make-directory* local)
  (define work (make-temporary-file "imported-case-~a" 'directory local))
  (dynamic-wind
    void
    (lambda ()
      (define entry (build-path work "main.rkt"))
      (define dest  (build-path work "output"))
      (display-to-file client entry)
      (display-to-file library (build-path work "library.rkt"))
      (define args
        (vector "--separate-modules" "--node" "--jobs" "1" "--prefix" "probe"
                "--project-root" (path->string work)
                "--artifact-cache" (path->string (build-path work "cache"))
                "--dest" (path->string dest) (path->string entry)))
      (check-equal? (run-webracket-cli-command (parse-webracket-cli args)) 0)
      (define build (call-with-input-file (build-path dest "build.json") read-json))
      (check-equal? (capture (find-executable-path "node") (hash-ref build 'host))
                    "(13 16 16 () 8 (12 13) 0 wrong-arity)\n#<void>\n")
      (define binary
        (for/first ([path (in-list (hash-ref build 'interfaces))]
                    #:do [(define descriptor (read-module-interface path))]
                    #:when (eq? (hash-ref descriptor 'id) 'probe/main))
          (artifact-binary-path path descriptor)))
      (check-not-false binary)
      (define functions (string-split (capture (wasm-tools-executable) "print" binary) "(func "))
      (for ([width '("unary" "binary" "ternary" "nullary")])
        (define name (string-append "$dispatch-" width))
        (define body (for/first ([f (in-list functions)]
                                 #:when (string-prefix? f (string-append name " ")))
                       f))
        (check-not-false body name)
        (check-equal? (string-contains? body "ref.test (ref $CaseClosure)")
                      (not (equal? width "nullary")) name)))
    (lambda () (delete-directory/files work))))
