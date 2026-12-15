#lang racket

(require file/glob
         rackunit
         racket/runtime-path
         (only-in "../pkgs/webracket-lib/compiler/cli-lib.rkt"
                  parse-webracket-cli run-webracket-cli-command)
         (only-in "../pkgs/webracket-lib/compiler/private/wasm-sections.rkt"
                  wasm-export-names))

(define-runtime-path local-root "../local")

(module+ test
  (make-directory* local-root)
  (define work (make-temporary-file "primitive-invokers-~a" 'directory local-root))
  (define source (build-path work "invoke.rkt"))
  (display-to-file
   #<<RKT
(define (invoke f args) (apply f args))
(list (invoke add1 '(41))
      (invoke cons '(1 (2)))
      (invoke map (list add1 '(1 2)))
      (invoke call-with-values (list (lambda () (values 19 23)) +)))
RKT
   source)
  (for ([mode '("--no-split-runtime-core-only" "--split-runtime-core-only")])
    (test-case mode
      (define dest (build-path work (substring mode 2)))
      (define options
        (list "--node" "--no-stdlib" "--no-io-format-provider" "--split-runtime" mode
              "--runtime-provider-cache-dir" (build-path work "runtime")
              "--provider-cache-dir" (build-path work "providers")
              "--dest" dest source))
      (check-equal?
       (run-webracket-cli-command (parse-webracket-cli (list->vector (map ~a options))))
       0)
      (define runtimes (glob (build-path dest "webracket-runtime-*.wasm")))
      (check-equal? (length runtimes) 1)
      (define exports (wasm-export-names (first runtimes)))
      (check-false (member "$primitive-invoke" exports))
      (check-not-false (member "$primitive-invoke:shape-1" exports))
      ;; Instantiation also checks that the program has no stale core import.
      (define output
        (with-output-to-string
          (lambda ()
            (check-true (system* (find-executable-path "node") (build-path dest "invoke.js"))))))
      (printf "~a output ~s\n" mode output)
      (check-equal? (string-trim output) "(42 (1 2) (2 3) 42)"))))
