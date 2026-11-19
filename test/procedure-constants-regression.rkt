#lang racket/base

;; Host-side regression checks for opt-in procedure diagnostics and packed data.
;; Both repros are source fixtures; application binaries stay in local/ only.

(require racket/file racket/list racket/match racket/path racket/port
         racket/runtime-path racket/string racket/system rackunit
         "repro-constant-segment-limit.rkt"
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         "../pkgs/webracket-lib/compiler/assembler.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" comp current-pass-dump-dir)
         "../pkgs/webracket-lib/compiler/private/parameters.rkt"
         "../pkgs/webracket-lib/compiler/private/wasm-data.rkt"
         "../pkgs/webracket-lib/compiler/private/wat-identifiers.rkt"
         "../pkgs/webracket-lib/compiler/runtime-wasm/packed-constants.rkt")

(define-runtime-path repo-root "..")
(define-runtime-path repro-path "repro-debug-procedures-default.rkt")

;; tree-any? : (any/c -> boolean?) datum? -> boolean?
;;   Search instruction trees without relying on generated label numbering.
(define (tree-any? predicate form)
  (or (predicate form)
      (and (pair? form)
           (or (tree-any? predicate (car form)) (tree-any? predicate (cdr form))))))

;; procedure-probe? : datum? -> boolean?
;;   Identify executable tracking instructions rather than helper definitions.
(define (procedure-probe? form)
  (match form
    [`(global.set ,(or '$debug-current-procedure '$debug-current-procedure-name) ,_) #t]
    ['(call $debug-invoke-tick) #t]
    [`(call $debug-watch-label102683 ,_) #t]
    [_ #f]))

;; allocation-probe? : datum? -> boolean?
;;   Identify executable allocation probes.
(define (allocation-probe? form)
  (match form [`(call $debug-allocation-tick ,_) #t] [_ #f]))

;; data-forms : list? -> list?
;;   Select the actual data declarations from a module.
(define (data-forms module)
  (filter (lambda (form) (eq? (car form) 'data)) (cdr module)))

;; write-source : path? datum? -> void?
;;   Write a generated WebRacket expression in the regression output directory.
(define (write-source path datum)
  (call-with-output-file path (lambda (out) (write datum out)) #:exists 'truncate/replace))

;; run-node : (listof path-string?) -> (values integer? string? string?)
;;   Capture a Node program's exit status and both output streams.
(define (run-node arguments)
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-output-port stdout] [current-error-port stderr])
      (apply system*/exit-code (node-executable) arguments)))
  (values status (get-output-string stdout) (get-output-string stderr)))

;; compile-run : path? path? path? symbol? boolean? boolean?
;;               [#:extra (listof string?)] -> (values integer? string? string? string?)
;;   Exercise CLI, compiler, runtime caches, WAT packing, assembly, and execution.
(define (compile-run source destination cache lane procedures? allocations? #:extra [extra '()])
  (make-directory* destination)
  (define transcript (open-output-string))
  (define flags
    (append (list "--no-stdlib" "--no-io-format-provider" "--enable-cc-analysis"
                  "--dest" (path->string destination)
                  "--provider-cache-dir" (path->string (build-path cache "provider"))
                  "--runtime-provider-cache-dir" (path->string (build-path cache "runtime")))
            (if (eq? lane 'monolithic) '("--no-split-runtime") '("--split-runtime"))
            (if procedures? '("--debug-procedures") '())
            (if allocations? '("--debug-allocations") '())
            extra (list (path->string source))))
  (define status
    (parameterize ([current-directory repo-root]
                   [current-output-port transcript] [current-error-port transcript])
      (run-webracket-cli-command (parse-webracket-cli (list->vector flags)))))
  (display-to-file (get-output-string transcript) (build-path destination "compile.log")
                   #:exists 'truncate/replace)
  (check-equal? status 0 (get-output-string transcript))
  (define base (file-name-from-path source))
  (define-values (exit stdout stderr)
    (run-node (list (build-path destination (path-replace-extension base ".js")))))
  (values exit stdout stderr
          (file->string (build-path destination (path-replace-extension base ".wat")))))

(module+ test
  (check-false (current-debug-procedures?))
  (define repro (call-with-input-file repro-path read))
  (for* ([allocations? '(#f #t)] [procedures? '(#f #t #f)])
    (test-case (format "original procedure repro allocations=~a procedures=~a" allocations? procedures?)
      (parameterize ([current-debug-procedures? procedures?]
                     [current-debug-allocations? allocations?]
                     [current-enable-cc-analysis? #t]
                     [current-pass-dump-dir #f] [current-frontend-cache-enabled? #f])
        (define module (comp (datum->syntax #f repro)))
        (check-equal? (tree-any? procedure-probe? module) procedures?)
        (check-equal? (tree-any? allocation-probe? module) allocations?)
        (check-equal?
         (ormap (lambda (form) (regexp-match? #rx"^\\$symbol-data:label[.]" (symbol->string (second form))))
                 (data-forms module))
         procedures?))))

  (define work (build-path repo-root "local" "procedure-constants-regression" "tests"))
  (define cache (build-path work "cache"))
  (make-directory* work)
  (printf "Procedure/constant regression artifacts: ~a\n" work)

  (test-case "constant-limit repro is rejected unpacked and works packed"
    (define module (constant-segment-repro))
    (check-equal? (length (data-forms module)) 100001)
    (define raw-wat (build-path work "limit-unpacked.wat"))
    (define raw-wasm (build-path work "limit-unpacked.wasm"))
    (call-with-output-file raw-wat (lambda (out) (write-compact-wat module out)) #:exists 'truncate/replace)
    (check-true (wat->wasm module #:wat raw-wat #:wasm raw-wasm #:write-wat? #f))
    (define packed (pack-constant-data module))
    (check-true (<= (length (data-forms packed)) 2))
    (check-eq? (pack-constant-data packed) packed)
    (define packed-wasm (build-path work "limit-packed.wasm"))
    (check-true (wat->wasm module #:wat (build-path work "limit-packed.wat") #:wasm packed-wasm))
    (define-values (status stdout stderr)
      (run-node
       (list "-e"
             "const fs=require('fs'),a=require('assert'); a.throws(()=>new WebAssembly.Module(fs.readFileSync(process.argv[1])),/100001.*100000/); const m=new WebAssembly.Module(fs.readFileSync(process.argv[2])); const e=new WebAssembly.Instance(m).exports; for(const [k,n] of [['first',0],['middle',50000],['last',100000]]){const b=Buffer.from('value-'+n); for(let i=0;i<b.length;i++)a.equal(e[k](i),b[i]);} console.log('packed limit repro passed');"
             raw-wasm packed-wasm)))
    (check-equal? status 0 stderr)
    (check-regexp-match #rx"passed" stdout))

  (test-case "UTF-8, binary, empty and duplicate payloads cross chunk boundaries"
    (define payloads (list #"" (string->bytes/utf-8 "λ🙂") #"\0\377\"\\\n" #"same" #"same"))
    (define names '($string-data:empty $symbol-data:unicode $bytes-data:binary
                                         $string-data:a $bytes-data:b))
    (define module
      `(module (type $I8Array (array (mut i8)))
         ,@(for/list ([name names] [payload payloads]) `(data ,name ,(wasm-data payload)))
         ,@(for/list ([name names] [payload payloads] [i (in-naturals)])
             `(func (export ,(format "read~a" i)) (param $i i32) (result i32)
                (array.get_u $I8Array
                  (array.new_data $I8Array ,name (i32.const 0) (i32.const ,(bytes-length payload)))
                  (local.get $i))))))
    (define packed (pack-constant-data module #:chunk-size 5))
    (check-equal? (length (data-forms packed)) 4)
    (define wasm (build-path work "slices.wasm"))
    (check-true (wat->wasm packed #:wat (build-path work "slices.wat") #:wasm wasm))
    (define-values (status stdout stderr)
      (run-node (list "-e"
                      "const a=require('assert'),fs=require('fs'); const e=new WebAssembly.Instance(new WebAssembly.Module(fs.readFileSync(process.argv[1]))).exports; const p=[Buffer.alloc(0),Buffer.from('λ🙂'),Buffer.from([0,255,34,92,10]),Buffer.from('same'),Buffer.from('same')]; for(let j=0;j<p.length;j++){for(let i=0;i<p[j].length;i++)a.equal(e['read'+j](i),p[j][i]);a.throws(()=>e['read'+j](p[j].length),WebAssembly.RuntimeError);}"
                      wasm)))
    (check-equal? status 0 stderr)
    (check-equal? (map (lambda (form) (wasm-data-ref (third form))) (data-forms packed))
                  (map (lambda (form) (wasm-data-ref (third form)))
                       (data-forms (pack-constant-data `(module ,@(reverse (cdr module))) #:chunk-size 5)))))

  (test-case "packing preserves segment lifetime, bounds traps, and numeric indices"
    (for ([reference (in-list '((data.drop $bytes-data:a)
                                (array.new_data $I8Array $bytes-data:a (i32.const 0) (i32.const 2))
                                (array.new_data $I8Array 0 (i32.const 0) (i32.const 1))))])
      (define module `(module (data $bytes-data:a "a") (func $f ,reference)))
      (check-eq? (pack-constant-data module) module)))

  (test-case "packing retains an explicit module identifier"
    (define packed (pack-constant-data '(module $named (data $string-data:empty ""))))
    (check-equal? (take packed 2) '(module $named))
    (check-equal? (length packed) 3)
    (check-eq? (pack-constant-data packed) packed))

  (define semantics (build-path work "semantics.rkt"))
  (write-source semantics
    '(begin
       (webracket-debug-invoke-budget! 0)
       (define (make-adder x) (lambda (y) (+ x y)))
       (define add (make-adder 40))
       (define choose (case-lambda [() 1] [(x) (add x)]))
       (define (same-string) "λ🙂\0")
       (define one (string-copy "same"))
       (define two (string-copy "same"))
       (define a (bytes-copy #"\0\377\"\\"))
       (define b #"\0\377\"\\")
       (bytes-set! a 0 7)
       (list (choose 2) (apply choose '())
             (object-name make-adder) (procedure-arity choose)
             (eq? (same-string) (same-string)) (eq? one two)
             (string-length (same-string)) (bytes-ref b 0) (bytes-ref a 0)
             (eq? 'λ (string->symbol "λ")))))
  (for ([lane '(monolithic split)])
    (for ([mode '((#f #f) (#t #f) (#f #t) (#t #t) (#f #f))] [i (in-naturals)])
      (test-case (format "semantics and cache modes ~a ~a" lane mode)
        (define-values (status stdout stderr wat)
          (compile-run semantics (build-path work (format "~a-~a" lane i)) cache lane (first mode) (second mode)))
        (check-equal? status 0 stderr)
        (check-equal? (read (open-input-string stdout)) '(42 1 make-adder (0 1) #t #f 3 0 7 #t))
        (check-equal? (regexp-match? #rx"\\(call \\$debug-invoke-tick\\)" wat) (first mode))
        (check-equal? (regexp-match? #rx"\\(call \\$debug-allocation-tick " wat) (second mode))
        (check-true (<= (length (regexp-match* #rx"\\(data " wat)) 3)))))

  (for ([lane '(monolithic split)])
    (for ([procedures? '(#f #t)])
      (test-case (format "invocation budget ~a ~a" lane procedures?)
        (define source (build-path work "budget.rkt"))
        (write-source source '(begin (webracket-debug-invoke-budget! 1) ((lambda (x) x) 42)))
        (define-values (status stdout stderr wat)
          (compile-run source (build-path work (format "budget-~a-~a" lane procedures?)) cache lane procedures? #f))
        (check-not-equal? status 0)
        (if procedures?
            (check-regexp-match #rx"invoke-budget-exhausted" stdout)
            (check-regexp-match #rx"recompile with --debug-procedures" (string-append stdout stderr))))))

  (for* ([lane '(monolithic split)] [procedures? '(#f #t)])
    (test-case (format "ordinary arity errors ~a ~a" lane procedures?)
      (define source (build-path work "arity.rkt"))
      (write-source source '(let ([f (lambda (x) x)]) (apply f '(1 2))))
      (define-values (status stdout stderr wat)
        (compile-run source (build-path work (format "arity-~a-~a" lane procedures?))
                     cache lane procedures? #f))
      (check-not-equal? status 0)
      (check-regexp-match #rx"arity mismatch" (string-append stdout stderr))))

  (define provider (build-path work "provider.rkt"))
  (define consumer (build-path work "consumer.rkt"))
  (display-to-file "#lang webracket/base\n(provide make-adder)\n(define (make-adder x) (lambda (y) (+ x y)))\n"
                   provider #:exists 'truncate/replace)
  (display-to-file "#lang webracket/base\n(require \"provider.rkt\")\n(displayln ((make-adder 40) 2))\n"
                   consumer #:exists 'truncate/replace)
  (for ([procedures? '(#f #t #f)] [i (in-naturals)])
    (test-case (format "provider and whole-output caches ~a" i)
      (define destination (build-path work "provider-output"))
      (define-values (status stdout stderr wat)
        (compile-run consumer destination cache 'split procedures? #f
                     #:extra '("--webracket-module-bridge" "--split-runtime-provider-runtime" "--verbose")))
      (check-equal? status 0 stderr)
      (check-equal? (string-trim stdout) "42\n#<void>")
      (check-equal? (regexp-match? #rx"\\(call \\$debug-invoke-tick\\)" wat) procedures?)
      (when (= i 2)
        (check-regexp-match #rx"compiled output cache hit" (file->string (build-path destination "compile.log")))))))
