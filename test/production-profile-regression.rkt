#lang racket

(require json rackunit racket/runtime-path
         (only-in "../pkgs/webracket-lib/deployment/prepare.rkt" prepare-deployment)
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         "../pkgs/webracket-lib/compiler/private/wasm-sections.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/packed-constants.rkt")

(define-runtime-path local "../local")
(define-runtime-path ffi-example "repro-js-array-value-results.rkt")
(define-runtime-path example "repro-browser-module-loader/main.rkt")

;; compile! : path? path? (listof string?) -> void?
;;   Use the public CLI including the separate compilation dispatcher.
(define (compile! source dest flags)
  (define argv (append flags (list "--dest" (path->string dest) (path->string source))))
  (check-equal? (run-webracket-cli-command (parse-webracket-cli (list->vector argv))) 0))

;; run-host : path? -> string?
;;   Check successful instantiation as well as the actual answer.
(define (run-host host)
  (string-trim
   (with-output-to-string
     (lambda () (check-true (system* (find-executable-path "node") host))))))

(module+ test
  (test-case "selective stripping preserves custom sections and padded lengths"
    (define header #"\0asm\1\0\0\0")
    (define names #"\0\5\4name")
    (define other #"\0\206\0\5names")
    (define kept (bytes-append header other #"\1\1\0"))
    (check-eq? (strip-wasm-names kept) kept)
    (check-equal? (strip-wasm-names (bytes-append header names other #"\1\1\0" names)) kept)
    (for ([bad (list #"bad" (bytes-append header #"\0\5\4na")
                     (bytes-append header #"\0\1\4name")
                     (bytes-append header #"\1\200\200\200\200\020"))])
      (check-exn exn:fail? (lambda () (strip-wasm-names bad)))))

  (test-case "explicit name choice overrides the production preset in either order"
    (for ([args '(("--no-strip-wasm-names" "--production")
                  ("--production" "--no-strip-wasm-names"))])
      (define cmd (parse-webracket-cli (list->vector (append args '("--closed-world" "p.rkt")))))
      (define cfg (datum->compile-config (compile-config->datum (webracket-cli-command-payload cmd))))
      (check-true (webracket-compile-config-closed-world? cfg))
      (check-false (webracket-compile-config-strip-wasm-names? cfg)))
    (for ([args '(("--no-split-runtime") ("--split-runtime-cache-reference")
                  ("--separate-modules" "--compile-only"))])
      (check-exn #rx"requires a final link"
                 (lambda () (parse-webracket-cli (list->vector (append args '("--closed-world" "p.rkt"))))))))

  (test-case "the cursor restarts on a new chunk, respects gaps and skips short runs"
    (define names (for/list ([c (in-string "abcdefghijklmnopq")])
                    (string->symbol (format "$string-data:~a" c))))
    (define input
      `(module
         (func $constant-reader.0)
         ,@(for/list ([n names]) `(data ,n "λ"))
         (func $initialize-split-runtime-constants!
               ,@(for/list ([n names])
                   `(global.set $g (call $i8array->string
                                         (array.new_data $I8Array ,n (i32.const 0) (i32.const 2))))))))
    (define packed (pack-constant-data input #:chunk-size 16))
    (define body (cdr (assoc '$initialize-split-runtime-constants!
                             (map cdr (filter (lambda (f) (eq? (car f) 'func)) (cdr packed))))))
    (check-equal? (count (curry equal? '(call $constant-reader.1 (i32.const 2))) body) 8)
    (check-equal? (count (curry equal? '(drop)) body) 2)
    (check-equal? (count (curry equal? '(i32.const 0)) body) 2)
    (check-equal? (count (curry equal? '(global.set $g)) body) 16)
    (check-match (last body) `(global.set $g (call $i8array->string (array.new_data ,_ ,_ ,_ ,_))))
    (check-eq? (pack-constant-data packed) packed))

  (make-directory* local)
  (define work (make-temporary-file "profiles-~a" 'directory local))
  (test-case "the shared runtime and specialized copies coexist with full reflection"
    (define source (build-path work "example.rkt"))
    (write-to-file
     '(let* ([square (lambda (x) (* x x))]
             [alias (procedure-rename square 'squared 'demo)])
        (list (object-name square) (object-name alias) (object-name +)
              (procedure-arity alias) (procedure-realm alias)
              (eq? (object-name square) (string->symbol "square"))
              (procedure? (hash-ref (primitive-table '#%linklet) 'eval-linklet #f))
              (alias 7)))
     source)
    (define hosts
      (for/list ([mode '("dev" "prod" "closed")]
                 [flags '(() ("--production") ("--production" "--closed-world"))])
        (define host (build-path work (string-append mode ".js")))
        (compile! source work
                  (append flags
                          (list "--host-file" (path->string host)
                                "--no-stdlib" "--no-io-format-provider"
                                "--runtime-provider-cache-dir" (path->string (build-path work "cache")))))
        (define core (build-path work (car (regexp-match #rx"webracket-runtime-[a-f0-9]+[.]wasm"
                                                        (file->string host)))))
        (define bs (file->bytes core))
        (check-equal? (eq? bs (strip-wasm-names bs)) (not (equal? mode "dev")))
        (cons host (length (wasm-export-names core)))))
    (check-equal? (cdr (first hosts)) (cdr (second hosts)))
    (check-true (< (cdr (third hosts)) (cdr (second hosts))))
    (for ([item hosts])
      (check-equal? (run-host (car item)) "(square squared + 1 demo #t #t 49)")))

  (test-case "switching only the export policy relinks separate modules once"
    (define dest (build-path work "separate"))
    (define sizes
      (for/list ([args '(() ("--closed-world") ("--closed-world") ())]
                 [links '(1 1 0 1)] [i (in-naturals)])
        (compile! example dest (append '("--separate-modules" "--production") args))
        (define result (call-with-input-file (build-path dest "build.json") read-json))
        (check-equal? (hash-ref result 'links) links)
        (when (positive? i) (check-equal? (hash-ref result 'compilations) 0))
        (check-equal? (run-host (hash-ref result 'host))
                      "shared-init\nleft-init\nright-init\nmain-init\n(1 2 3)\n#<void>")
        (hash-ref result 'coreBytes)))
    (check-true (< (second sizes) (first sizes)))
    (check-equal? (first sizes) (last sizes)))
  (test-case "closed-world linking includes provider and FFI imports"
    (define dest (build-path work "ffi"))
    (compile! ffi-example dest '("--production" "--closed-world" "--split-runtime-provider-module"))
    (check-equal? (run-host (build-path dest "repro-js-array-value-results.js"))
                  "array-value-results-ok\n#<void>"))

  (test-case "browser production output with a dotted destination deploys unchanged"
    (define directory (build-path work 'same "browser"))
    (define host (build-path directory "main.html"))
    (define dest (build-path work "deployment"))
    (compile! example directory '("--browser" "--production" "--closed-world"))
    (define first (prepare-deployment host dest #:quality 5))
    (define second (prepare-deployment host dest #:quality 5))
    (check-true (>= (hash-ref first 'files) 3))
    (check-true (< (hash-ref first 'brotliBytes) (hash-ref first 'identityBytes)))
    (check-equal? (hash-ref second 'reused) (hash-ref first 'files)))
  (delete-directory/files work))
