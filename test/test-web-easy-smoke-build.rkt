#lang racket/base

(require rackunit
         racket/file
         racket/path
         racket/port
         racket/runtime-path
         racket/system)

(define-runtime-path repo-root "..")
(define local-root (build-path repo-root "local"))
(make-directory* local-root)

;; fake-compiler : string?
;;   Coordinate two compilers so the fast publisher runs before the slow check.
(define fake-compiler
  #<<PY
#!/usr/bin/env python3
import os, pathlib, sys, time
args = sys.argv[1:]
dest = pathlib.Path(args[args.index('--dest') + 1]) if '--dest' in args else pathlib.Path.cwd()
name = pathlib.Path(args[-1]).stem
state = pathlib.Path(os.environ['SMOKE_TEST_STATE'])
dest.mkdir(parents=True, exist_ok=True)
with (state / 'calls').open('a') as log:
    log.write(name + '\n')
for suffix in ['html', 'js', 'wasm', 'wat', 'wasm.map.sexp']:
    (dest / (name + '.' + suffix)).write_text(name + ':' + suffix)
for prefix in ['webracket-runtime-shared', 'webracket-ffi-shared']:
    for suffix in ['wasm', 'wat']:
        (dest / (prefix + '.' + suffix)).write_text(prefix + ':' + suffix)
if os.environ.get('SMOKE_TEST_FAIL'):
    sys.exit(9)
if name == 'slow':
    (state / 'slow-started').touch()
    awaited = pathlib.Path.cwd() / 'generated' / 'fast.html'
else:
    awaited = state / 'slow-started'
deadline = time.monotonic() + 10
while not awaited.exists():
    if time.monotonic() > deadline:
        sys.exit('coordination timed out: ' + str(awaited))
    time.sleep(0.01)
for prefix in ['webracket-runtime-shared', 'webracket-ffi-shared']:
    if not (dest / (prefix + '.wasm')).exists():
        sys.exit('shared output disappeared: ' + prefix)
PY
  )

;; write-text : path? string? -> void?
;;   Write a fixture without relying on shell quoting.
(define (write-text path text)
  (make-directory* (path-only path))
  (call-with-output-file path #:exists 'truncate
    (lambda (out) (display text out))))

;; run : path? environment-variables? string? -> (list subprocess? input-port? input-port?)
;;   Start one actual smoke script with a deterministic substitute compiler.
(define (run script env name)
  (define-values (process stdout stdin stderr)
    (parameterize ([current-environment-variables env])
      (subprocess #f #f #f (find-executable-path "bash") script
                  (string-append name ".rkt") (string-append name " compiled"))))
  (close-output-port stdin)
  (list process stdout stderr))

;; finish : list? -> (list exact-integer? string? string?)
;;   Collect a small child transcript and wait for its exit status.
(define (finish child)
  (define stdout (port->string (cadr child)))
  (define stderr (port->string (caddr child)))
  (subprocess-wait (car child))
  (close-input-port (cadr child))
  (close-input-port (caddr child))
  (list (subprocess-status (car child)) stdout stderr))

(define workspace (make-temporary-file "web-easy-smoke-build-~a" 'directory local-root))
(dynamic-wind
 void
 (lambda ()
   (define smoke (build-path workspace "lib" "web-easy" "smoke"))
   (define script (build-path smoke "compile-browser-example.sh"))
   (define bin (build-path workspace "bin"))
   (define state (build-path workspace "state"))
   (make-directory* smoke)
   (make-directory* state)
   (copy-file (build-path repo-root "lib" "web-easy" "smoke" "compile-browser-example.sh") script)
   (write-text (build-path bin "racket") fake-compiler)
   (file-or-directory-permissions (build-path bin "racket") #o755)
   (write-text (build-path workspace "lib" "libs" "define.rkt") "; fixture\n")
   (for ([name '("fast" "slow")])
     (write-text (build-path smoke (string-append name ".rkt")) "; fixture\n"))
   (define env (environment-variables-copy (current-environment-variables)))
   (environment-variables-set! env #"PATH"
     (string->bytes/utf-8 (string-append (path->string bin) ":" (or (getenv "PATH") ""))))
   (environment-variables-set! env #"SMOKE_TEST_STATE" (path->bytes state))
   (environment-variables-set! env #"SMOKE_FORCE_COMPILE" #"1")
   (test-case "concurrent targets retain shared outputs until both compilers finish"
     (define slow (run script env "slow"))
     (define fast (run script env "fast"))
     (define fast-result (finish fast))
     (define slow-result (finish slow))
     (check-equal? (car fast-result) 0 (format "~s" fast-result))
     (check-equal? (car slow-result) 0 (format "~s" slow-result))
     (for* ([name '("fast" "slow")]
            [ext '("html" "js" "wasm" "wat" "wasm.map.sexp")])
       (check-equal? (file->string (build-path smoke "generated" (string-append name "." ext)))
                     (string-append name ":" ext)))
     (for* ([name '("webracket-runtime-shared" "webracket-ffi-shared")]
            [ext '("wasm" "wat")])
       (check-equal? (file->string (build-path smoke "generated" (string-append name "." ext)))
                     (string-append name ":" ext))))
   (test-case "cached and failed builds preserve published artifacts and clean staging"
     (define calls-before (file->string (build-path state "calls")))
     (environment-variables-set! env #"SMOKE_FORCE_COMPILE" #f)
     (define cached (finish (run script env "fast")))
     (check-equal? (car cached) 0)
     (check-regexp-match #rx"cached" (cadr cached))
     (check-equal? (file->string (build-path state "calls")) calls-before)
     (environment-variables-set! env #"SMOKE_FORCE_COMPILE" #"1")
     (environment-variables-set! env #"SMOKE_TEST_FAIL" #"1")
     (define failed (finish (run script env "fast")))
     (check-equal? (car failed) 9)
     (check-equal? (file->string (build-path smoke "generated" "fast.html")) "fast:html")
     (check-false (directory-exists? (build-path smoke ".compile-lock-fast")))
     (check-false (directory-exists? (build-path smoke ".compile-lock-slow")))
     (for ([path (in-directory (build-path smoke "generated"))])
       (check-false (directory-exists? path) (path->string path))))
   (test-case "declared dependencies support reuse, updates, and deletion"
     (define dependency (build-path workspace "module with spaces.rkt"))
     (define artifact (build-path smoke "generated" "fast.wasm"))
     (define calls (build-path state "calls"))
     (write-text dependency "; dependency\n")
     (file-or-directory-modify-seconds dependency
       (sub1 (file-or-directory-modify-seconds artifact)))
     (environment-variables-set! env #"SMOKE_FORCE_COMPILE" #f)
     (environment-variables-set! env #"SMOKE_TEST_FAIL" #f)
     (environment-variables-set! env #"SMOKE_COMPILE_SOURCE_PATHS" (path->bytes dependency))
     (define calls-before (file->string calls))
     (define cached (finish (run script env "fast")))
     (check-equal? (car cached) 0)
     (check-regexp-match #rx"cached" (cadr cached))
     (check-equal? (file->string calls) calls-before)
     (file-or-directory-modify-seconds dependency
       (add1 (file-or-directory-modify-seconds artifact)))
     (define updated (finish (run script env "fast")))
     (check-equal? (car updated) 0)
     (check-false (regexp-match? #rx"cached" (cadr updated)))
     (check-equal? (file->string calls) (string-append calls-before "fast\n"))
     (delete-file dependency)
     (environment-variables-set! env #"SMOKE_TEST_FAIL" #"1")
     (define missing (finish (run script env "fast")))
     (check-equal? (car missing) 9 "a missing dependency must reach the compiler")
     (check-false (regexp-match? #rx"cached" (cadr missing)))
     (check-equal? (file->string calls) (string-append calls-before "fast\nfast\n"))
     (check-equal? (file->string artifact) "fast:wasm")
     (check-false (directory-exists? (build-path smoke ".compile-lock-fast")))))
 (lambda () (delete-directory/files workspace)))
