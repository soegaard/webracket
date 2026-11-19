#lang racket/base

;; Host-side checks; generated WebRacket programs have no exception handlers.
;; Run with: racket -S pkgs -l raco -- test test/debug-allocation-regression.rkt

(require racket/file
         racket/list
         racket/match
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" comp current-pass-dump-dir)
         "../pkgs/webracket-lib/compiler/private/parameters.rkt"
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/core-runtime.rkt"
                  generate-core-runtime))

(define-runtime-path repo-root "..")
(define-runtime-path repro-path "repro-debug-allocation-default.rkt")
(define repro (call-with-input-file repro-path read))
(define allocation-kinds
  '(pairs vectors structs hash-sets closures arg-arrays strings bytes value-arrays free-arrays))

;; find-forms : (any/c -> boolean?) any/c -> list?
;;   Collect matching WAT subforms without depending on generated label numbers.
(define (find-forms pred form)
  (append (if (pred form) (list form) '())
          (if (pair? form)
              (append (find-forms pred (car form)) (find-forms pred (cdr form)))
              '())))

;; allocation-tick? : any/c -> boolean?
;;   Recognize an emitted allocation probe call, excluding declarations and imports.
(define (allocation-tick? form)
  (match form
    [`(call $debug-allocation-tick (i32.const ,_)) #t]
    [_ #f]))

;; direct-dummy-call? : any/c -> boolean?
;;   Recognize a direct call to the original repro's known closure code.
(define (direct-dummy-call? form)
  (match form
    [(list (or 'call 'return_call) (? symbol? label) '(global.get $dummy-closure) _)
     (regexp-match? #rx"^\\$label\\." (symbol->string label))]
    [_ #f]))

;; workload : exact-nonnegative-integer? -> datum?
;;   Exercise generated allocations, runtime constructors, and operand evaluation order.
(define (workload budget)
  `(begin
     (webracket-debug-allocation-budget! ,budget)
     (define seen '())
     (define (mark n) (set! seen (cons n seen)) n)
     (define vec (make-vector (mark 2) (mark 7)))
     (define str (make-string (mark 3) #\x))
     (define bs (make-bytes (mark 4) 65))
     (define-values (type make-item item? item-ref item-set!)
       (make-struct-type 'item #f 1 0))
     (define item (make-item (mark 8)))
     (define h (hash-set (hash) 'key (mark 9)))
     (define mh (make-hasheq))
     (hash-set! mh 'key (mark 10))
     (define (make-adder n) (lambda (x) (+ n x)))
     (define add (make-adder 40))
     (define choose (case-lambda [() 0] [(x) (add x)]))
     (define (take-rest first . rest) (cons first rest))
     (define result
       (list (vector-ref vec 0) (string-length str) (bytes-length bs)
             (item-ref item 0) (hash-ref h 'key) (hash-ref mh 'key)
             (apply choose '(2)) ((lambda () 11))
             (take-rest (mark 12) (mark 13) (mark 14))
             (call-with-values (lambda () (values 15 16)) list)))
     (list result (reverse seen) (webracket-debug-allocation-counters))))

(define expected-result '(7 3 4 8 9 10 42 11 (12 13 14) (15 16)))
(define expected-order '(2 7 3 4 8 9 10 12 13 14))

;; write-program : path? datum? -> void?
;;   Write a plain WebRacket source expression under local/.
(define (write-program path expression)
  (call-with-output-file path
    (lambda (out) (write expression out) (newline out))
    #:exists 'truncate/replace))

;; compile-and-run : path? path? path? symbol? boolean?
;;   [#:extra-flags (listof string?)] [#:cc? boolean?] -> (values integer? string? string? string?)
;;   Compile through the CLI API with shared caches, then capture Node output.
(define (compile-and-run source destination cache lane debug?
                         #:extra-flags [extra-flags '()] #:cc? [cc? #t])
  (make-directory* destination)
  (define transcript (open-output-string))
  (define flags
    (append (list "--no-stdlib" "--no-io-format-provider"
                  "--dest" (path->string destination)
                  "--provider-cache-dir" (path->string (build-path cache "provider"))
                  "--runtime-provider-cache-dir" (path->string (build-path cache "runtime")))
            (case lane
              [(monolithic) '("--no-split-runtime")]
              [else '("--split-runtime")])
            (if debug? '("--debug-allocations") '())
            (if cc? '("--enable-cc-analysis") '())
            extra-flags
            (list (path->string source))))
  (define compiled
    (dynamic-wind
      void
      (lambda ()
        (parameterize ([current-directory repo-root]
                       [current-output-port transcript]
                       [current-error-port transcript])
          (run-webracket-cli-command (parse-webracket-cli (list->vector flags)))))
      (lambda ()
        (display-to-file (get-output-string transcript) (build-path destination "compile.log")
                         #:exists 'truncate/replace))))
  (check-equal? compiled 0 (get-output-string transcript))
  (define base (file-name-from-path source))
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-output-port stdout] [current-error-port stderr])
      (system*/exit-code (find-executable-path "node")
                        (build-path destination (path-replace-extension base ".js")))))
  (values status (get-output-string stdout) (get-output-string stderr)
          (file->string (build-path destination (path-replace-extension base ".wat")))))

;; check-counters : list? boolean? -> void?
;;   Check every allocation category, leaving the independent invocation counter alone.
(define (check-counters counters active?)
  (for ([kind (in-list allocation-kinds)])
    (define entry (assq kind counters))
    (check-not-false entry (symbol->string kind))
    (if active?
        (check-true (positive? (second entry)) (symbol->string kind))
        (check-equal? (second entry) 0 (symbol->string kind)))))

(module+ test
  (check-false (current-debug-allocations?))

  ;; The original compiler-test matcher is deliberately strict: the default
  ;; argument must be the allocation itself, without a probe-only block.
  (for ([debug? (in-list '(#f #t #f))])
    (parameterize ([current-debug-allocations? debug?]
                   [current-enable-cc-analysis? #t]
                   [current-pass-dump-dir #f]
                   [current-frontend-cache-enabled? #f])
      (define mod (comp (datum->syntax #f repro)))
      (define calls (find-forms direct-dummy-call? mod))
      (check-equal? (length calls) 1)
      (if debug?
          (check-match (fourth (car calls))
            '(block (result (ref $Args)) (call $debug-allocation-tick (i32.const 5))
                    (array.new_fixed $Args 1 (ref.i31 (i32.const 2)))))
          (check-equal? (fourth (car calls))
                        '(array.new_fixed $Args 1 (ref.i31 (i32.const 2)))))
      (check-equal? (pair? (find-forms allocation-tick? mod)) debug?)
      ;; Rendering the already-loaded runtime registry must honor each mode.
      (define core (generate-core-runtime))
      (check-equal? (pair? (find-forms allocation-tick? core)) debug?)))

  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "debug-allocation-~a" 'directory local-root))
  (define cache (build-path work "cache"))
  (printf "Allocation regression artifacts: ~a\n" work)

  (for ([lane (in-list '(monolithic split))])
    ;; Repeat the default after an instrumented compile, sharing runtime caches.
    (for ([debug? (in-list '(#f #t #f))] [iteration (in-naturals)])
      (test-case (format "original repro ~a debug=~a iteration=~a" lane debug? iteration)
        (define destination (build-path work (format "repro-~a-~a" lane iteration)))
        (define-values (status stdout stderr wat)
          (compile-and-run repro-path destination cache lane debug?))
        (check-equal? status 0 stderr)
        (check-equal? (string-trim stdout) "1")
        (check-equal? (regexp-match? #rx"\\(call \\$debug-allocation-tick " wat) debug?))))

  (for ([lane (in-list '(monolithic split))])
    (for ([debug? (in-list '(#f #t))])
      (test-case (format "zero budget semantics ~a debug=~a" lane debug?)
        (define source (build-path work "semantics.rkt"))
        (write-program source (workload 0))
        (define-values (status stdout stderr wat)
          (compile-and-run source (build-path work (format "semantics-~a-~a" lane debug?)) cache lane debug?))
        (check-equal? status 0 stderr)
        (define result (read (open-input-string stdout)))
        (check-equal? (first result) expected-result)
        (check-equal? (second result) expected-order)
        (check-counters (third result) #f)
        (check-equal? (regexp-match? #rx"\\(call \\$debug-allocation-tick " wat) debug?)))

    (test-case (format "enabled budget counts all existing categories ~a" lane)
      (define source (build-path work "counting.rkt"))
      (write-program source (workload 100000))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "counting-~a" lane)) cache lane #t))
      (check-equal? status 0 stderr)
      (define result (read (open-input-string stdout)))
      (check-equal? (first result) expected-result)
      (check-equal? (second result) expected-order)
      (check-counters (third result) #t))

    (test-case (format "instrumented default closure pipeline ~a" lane)
      (define source (build-path work "counting.rkt"))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "default-cc-~a" lane)) cache lane #t #:cc? #f))
      (check-equal? status 0 stderr)
      (define result (read (open-input-string stdout)))
      (check-equal? (first result) expected-result)
      (check-equal? (second result) expected-order)
      (check-counters (third result) #t))

    (for ([debug? (in-list '(#f #t))])
      (test-case (format "positive budget ~a debug=~a" lane debug?)
        (define source (build-path work "budget.rkt"))
        (write-program source
          '(begin (webracket-debug-allocation-budget! 1) (make-vector 1) 999))
        (define-values (status stdout stderr wat)
          (compile-and-run source (build-path work (format "budget-~a-~a" lane debug?)) cache lane debug?))
        (check-not-equal? status 0)
        (check-false (string-contains? stdout "999"))
        (if debug?
            (check-regexp-match #rx"unreachable" stderr)
            (check-regexp-match #rx"allocation instrumentation is disabled; recompile with --debug-allocations"
                                (string-append stdout stderr)))))

    (test-case (format "zero disables counting and resets counters ~a" lane)
      (define source (build-path work "reset.rkt"))
      (write-program source
        '(begin (webracket-debug-allocation-budget! 1000)
                (make-vector 1)
                (webracket-debug-allocation-budget! 0)
                (make-vector 1)
                (webracket-debug-allocation-counters)))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "reset-~a" lane)) cache lane #t))
      (check-equal? status 0 stderr)
      (check-counters (read (open-input-string stdout)) #f)))

  ;; Exercise actual provider WAT and whole-output caches across mode changes.
  (define provider (build-path work "allocation-provider.rkt"))
  (define consumer (build-path work "allocation-consumer.rkt"))
  (display-to-file
   "#lang webracket/base\n(provide make-object)\n(define (make-object x) (make-vector 1 x))\n"
   provider #:exists 'truncate/replace)
  (display-to-file
   "#lang webracket/base\n(require \"allocation-provider.rkt\")\n(displayln (vector-ref (make-object 42) 0))\n"
   consumer #:exists 'truncate/replace)
  (define provider-output (build-path work "provider-output"))
  (define fragment-cache (build-path cache "provider" "module-bridge-provider-compiled-fragments"))
  (for ([debug? (in-list '(#f #t #f))] [iteration (in-naturals)])
    (test-case (format "provider and output cache mode switch ~a" iteration)
      (define-values (status stdout stderr wat)
        (compile-and-run consumer provider-output cache 'split debug?
                         #:extra-flags '("--webracket-module-bridge" "--split-runtime-provider-runtime" "--verbose")))
      (check-equal? status 0 stderr)
      (check-equal? (string-trim stdout) "42\n#<void>")
      (check-equal? (regexp-match? #rx"\\(call \\$debug-allocation-tick " wat) debug?)
      (define fragments
        (filter (lambda (p) (regexp-match? #px"^[0-9a-f]+\\.wat$"
                                          (path->string (file-name-from-path p))))
                (directory-list fragment-cache #:build? #t)))
      (check-equal? (length fragments) (if (zero? iteration) 1 2))
      (check-equal?
       (sort (for/list ([p (in-list fragments)])
               (if (regexp-match? #rx"\\(call \\$debug-allocation-tick " (file->string p)) 1 0)) <)
       (if (zero? iteration) '(0) '(0 1)))
      (when (= iteration 2)
        (check-regexp-match #rx"compiled output cache hit"
                            (file->string (build-path provider-output "compile.log")))))))
