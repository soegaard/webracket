#lang racket/base

;; Supply real host objects through the syntax API, as a macro can.
(require racket/file racket/fixnum racket/port racket/runtime-path racket/system
         (only-in "../../pkgs/webracket-lib/compiler/assembler.rkt" run runtime wat->wasm)
         (only-in "../../pkgs/webracket-lib/compiler/compiler.rkt" comp)
         (only-in "../../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-enable-simplify? current-split-runtime?)
         (only-in "../../pkgs/webracket-lib/compiler/runtime-wasm.rkt"
                  split-runtime-modules? split-runtime-modules-core-module split-runtime-modules-program))

(provide host-literal-operands observe-host-literal-folds)
(define-runtime-path local-root "../../local")

;; finished-subprocess : -> subprocess?
;;   Obtain the host process value and close all its pipes.
(define (finished-subprocess)
  (define-values (child out in err)
    (subprocess #f #f #f (find-system-path 'exec-file) "-e" "(void)"))
  (close-output-port in)
  (subprocess-wait child)
  (close-input-port out)
  (close-input-port err)
  child)

;; host-literal-operands : -> (listof (list/c symbol? any/c))
;;   Build the original four unrepresentable predicate operands.
(define (host-literal-operands)
  (list (list 'fxvector? (fxvector 1 2))
        (list 'chaperone? (chaperone-procedure (lambda () 1) (lambda () (values))))
        (list 'continuation? (let/ec resume resume))
        (list 'subprocess? (finished-subprocess))))

;; run-compilation : (or/c list? split-runtime-modules?) -> string?
;;   Assemble the selected runtime layout and capture its Node output.
(define (run-compilation compilation)
  (define split? (split-runtime-modules? compilation))
  (when split?
    (unless (wat->wasm (split-runtime-modules-core-module compilation) #:wat "core.wat" #:wasm "core.wasm")
      (error 'host-fold-literals "Wasm core assembly failed"))
    (display-to-file (runtime #:out "out.wasm" #:core-out "core.wasm") "runtime.js" #:exists 'replace))
  (with-output-to-string
    (lambda ()
      (define program (if split? (split-runtime-modules-program compilation) compilation))
      (unless (zero? (run program #:write-runtime? (not split?)))
        (error 'host-fold-literals "Wasm execution failed")))))

;; with-probe-directory : (-> any/c) -> any/c
;;   Isolate Wasm and launcher output under local/ for a set of probes.
(define (with-probe-directory probe)
  (define dest (make-temporary-file "host-fold-literals-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-directory dest]) (probe)))
    (lambda () (delete-directory/files dest))))

;; observe-quoted-program : any/c boolean? boolean? -> list?
;;   Return either the compilation diagnostic or the actual Wasm output.
(define (observe-quoted-program form split? simplify?)
  (define source (datum->syntax #f form #'observe-quoted-program))
  (define compilation
    (with-handlers ([exn:fail? exn-message])
      (parameterize ([current-enable-simplify? simplify?] [current-split-runtime? split?])
        (comp source))))
  (cond
    [(string? compilation) (list 'compile-error compilation)]
    [else (list 'wasm (run-compilation compilation))]))

;; observe-host-literal-folds : -> list?
;;   Return the invalid quotation probes for both runtime and simplifier settings.
(define (observe-host-literal-folds)
  (define opaque (fxvector 1 2))
  (define forms
    (append
     (for/list ([entry (in-list (host-literal-operands))])
       (define name (car entry))
       (list name `(displayln (,name (quote ,(cadr entry))))))
     (list (list 'nested-vector `(displayln (vector? (quote ,(vector opaque)))))
           (list 'nested-hash-key `(displayln (hash? (quote ,(hasheq opaque 'entry)))))
           (list 'syntax-payload `(displayln (quote-syntax ,(box opaque)))))))
  (with-probe-directory
   (lambda ()
     (for*/list ([row (in-list forms)] [split? '(#f #t)] [simplify? '(#f #t)])
       (list (car row) (if split? 'split 'monolithic) simplify?
             (observe-quoted-program (cadr row) split? simplify?))))))

(module+ main
  (for ([row (in-list (observe-host-literal-folds))])
    (writeln row)))

(module+ test
  (require rackunit racket/match (only-in racket/list take) (only-in racket/flonum flvector)
           (rename-in racket/unsafe/undefined [unsafe-undefined host-unsafe-undefined]))

  (test-case "host-only literals are diagnosed before either runtime can fold them away"
    (define reasons
      '((fxvector? . "host fxvector") (chaperone? . "host chaperone")
        (continuation? . "host continuation") (subprocess? . "host subprocess")
        (nested-vector . "host fxvector") (nested-hash-key . "host fxvector")
        (syntax-payload . "host fxvector")))
    (define rows (observe-host-literal-folds))
    (check-equal? (map (lambda (row) (take row 3)) rows)
                  (for*/list ([reason (in-list reasons)] [runtime '(monolithic split)] [simplify? '(#f #t)])
                    (list (car reason) runtime simplify?)))
    (for ([row (in-list rows)])
      (printf "HOST-LITERAL-RESULT ~s\n" row)
      (match-define (list name runtime simplify? (list 'compile-error message)) row)
      (check-regexp-match
       (regexp (string-append "host-literals[.]rkt:[0-9]+:[0-9]+: quote: unsupported Wasm quotation: "
                              (cdr (assq name reasons))))
       message (format "~a ~a simplify=~a" name runtime simplify?))))

  (define supported-program
    `(begin
       (define pair-data '(first . rest))
       (define box-data '#&boxed)
       (define vector-data '#(1 two))
       (define flvector-data (quote ,(flvector 1.25 -0.0)))
       (define prefab-data '#s(quotation-probe 7))
       (define eq-data '#hasheq((key . 11)))
       (define eqv-data '#hasheqv((7 . 13)))
       (define equal-data '#hash(("key" . 17)))
       (define always-data '#hashalw((key . 19)))
       (define syntax-data (quote-syntax (kept payload)))
       (displayln
        (list (car pair-data) (cdr pair-data) (unbox box-data) (vector-ref vector-data 1)
              (= (flvector-ref flvector-data 0) 1.25)
              (prefab-struct-key prefab-data)
              (hash-eq? eq-data) (hash-ref eq-data 'key)
              (hash-eqv? eqv-data) (hash-ref eqv-data 7)
              (hash-equal? equal-data) (hash-ref equal-data "key")
              (hash-equal-always? always-data) (hash-ref always-data 'key)
              (pregexp? #px"quote+") (byte-pregexp? #px#"quote+") (keyword? '#:runtime)
              (syntax? syntax-data) (syntax->datum syntax-data)
              (eq? (quote ,host-unsafe-undefined) 'webracket-internal-unsafe-undefined-literal)))))
  (define expected-output
    "(first rest boxed two #t quotation-probe #t 11 #t 13 #t 17 #t 19 #t #t #t #t (kept payload) #t)\n#<void>\n")

  (for* ([runtime '(monolithic split)] [simplify? '(#f #t)])
    (test-case (format "supported ~a quotations simplify=~a" runtime simplify?)
      (define result
        (with-probe-directory
         (lambda () (observe-quoted-program supported-program (eq? runtime 'split) simplify?))))
      (printf "SUPPORTED-LITERAL-RESULT ~a simplify=~a ~s\n" runtime simplify? result)
      (check-equal? result (list 'wasm expected-output)))))
