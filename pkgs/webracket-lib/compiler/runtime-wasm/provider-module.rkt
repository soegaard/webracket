#lang racket/base

(provide prepare-provider-module prepare-module-unit)

(require racket/match
         "split-runtime.rkt"
         "../private/program-bootstrap.rkt")

;; prepare-provider-module : list? -> list?
;;   Give a provider fragment an initializer without application result printing.
;; The loader owns shared runtime initialization. Each fragment still initializes
;; its own constants and bindings before running its module bodies. The ordinary
;; entry's result-copy suffix belongs only to the application: cached provider
;; fragments can refer there to an application-owned $result global.
(define (prepare-provider-module module)
  (define initialized? #f)
  (match-define `(module ,forms ...)
    (strip-split-runtime-program-entry-init module))
  (define provider-module
    `(module
       ,@(for/list ([form (in-list forms)])
           (match form
             [`(func $entry (export "entry") (result i32) ,body ...
                     (global.set $result-bytes ,_)
                     (call $copy-bytes-to-memory
                           (global.get $result-bytes) (i32.const 0)))
              (set! initialized? #t)
              `(func $entry (export "initialize") ,@body)]
             [_ form]))))
  (unless initialized?
    (error 'prepare-provider-module "unrecognized provider entry result-copy suffix"))
  (batch-program-bootstrap provider-module))

;; prepare-module-unit : list? boolean? string? -> list?
;;   Publish a versioned interface and initialize a separately loaded module once.
(define (prepare-module-unit module initializer? interface-hash)
  (match-define `(module ,forms ...)
    (if initializer?
        (prepare-provider-module module)
        (strip-split-runtime-program-entry-init module)))
  `(module
     ,@(for/list ([form (in-list forms)])
         (match form
           [`(func $entry (export "initialize") ,body ...)
            (define-values (locals instructions)
              (let loop ([body body] [locals '()])
                (match body
                  [(cons `(local ,parts ...) more) (loop more (cons (car body) locals))]
                  [_ (values (reverse locals) body)])))
            `(func $entry (export "initialize")
                   ,@locals
                   (if (global.get $separate-module-initialized) (then (return)))
                   (global.set $separate-module-initialized (i32.const 1))
                   ,@instructions)]
           [_ form]))
     (global $separate-module-abi
             (export ,(string-append "webracket:module-abi:1:" interface-hash))
             i32 (i32.const 1))
     ,@(if initializer?
           '((global $separate-module-initialized (mut i32) (i32.const 0)))
           '())))

(module+ test
  (require rackunit)

  ;; This fragment cannot stand alone with an application-owned $result reference.
  (define fragment
    '(module
       (func $entry-bootstrap
             (call $initialize-split-runtime-before-constants!)
             (call $provider-constants)
             (drop (call $reset-current-output-port!)))
       (func $entry (export "entry") (result i32)
             (local $x i32)
             (call $entry-bootstrap)
             (call $provider-body)
             (global.set $result-bytes (global.get $result))
             (call $copy-bytes-to-memory (global.get $result-bytes) (i32.const 0)))))
  (check-equal?
   (prepare-provider-module fragment)
   '(module
      (func $entry-bootstrap (call $provider-constants))
      (func $entry (export "initialize")
            (local $x i32)
            (call $entry-bootstrap)
            (call $provider-body))))
  (check-exn #rx"unrecognized provider entry"
             (lambda () (prepare-provider-module '(module)))))
