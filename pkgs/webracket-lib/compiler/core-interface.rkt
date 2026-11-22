#lang racket

;; The portable core contract contains types and signatures, never provider
;; bodies or compiler installation paths. Bump the semantic version when a
;; calling/value convention changes without changing a Wasm signature.
(provide core-interface-boundary core-interface-abi check-core-imports!
         core-semantic-version)
(require "module-artifact.rkt" "private/immediates.rkt")

(define core-semantic-version 1)

;; signature : list? -> list?
;;   Remove bodies, initializers, and parameter names from a Wasm declaration.
(define (signature declaration)
  (match-define `(,kind ,_ ,parts ...) declaration)
  (define body (filter (lambda (part) (not (and (pair? part) (memq (car part) '(export import))))) parts))
  (case kind
    [(func tag)
     (define type-use (findf (lambda (part) (and (pair? part) (eq? (car part) 'type))) body))
     (if type-use
         (list kind type-use)
         (cons kind
           (append-map
            (lambda (part)
              (match part
                [`(param ,(? symbol? name) ,type) #:when (string-prefix? (symbol->string name) "$")
                 (list `(param ,type))]
                [`(,(and head (or 'param 'result)) ,types ...)
                 (map (lambda (type) (list head type)) types)]
                [`(type ,_) (list part)]
                [_ '()]))
            (takef body (lambda (part) (and (pair? part) (memq (car part) '(param result))))))))]
    [(global) (list kind (car body))]
    [(memory table) (cons kind body)]
    [else (error 'core-interface "unsupported boundary declaration: ~s" declaration)]))

;; module-imports : list? -> list?
;;   Normalize both standalone and inline Wasm import declarations.
(define (module-imports module)
  (append-map
   (lambda (form)
     (match form
       [`(import ,_ ,_ ,_) (list form)]
       [`(,(or 'func 'global 'tag 'memory 'table) ,_ ,parts ...)
        (for/list ([part (in-list parts)]
                    #:when (match part [`(import ,_ ,_) #t] [_ #f]))
          `(import ,(cadr part) ,(caddr part) ,form))]
       [_ '()]))
   (cdr module)))

;; core-interface-boundary : list? -> hash?
;;   Record the shared type graph, host imports, and typed core exports.
(define (core-interface-boundary module #:program [program module]) ; Default: core-only host requirements.
  ;; Wasm functions, globals, tags, memories, and tables have distinct index
  ;; spaces: a function and a global may both legitimately be named $void.
  (define definitions (make-hash))
  (define exported (make-hash))
  (define imports
    (for/list ([form (in-list (module-imports module))])
      (match-define `(import ,namespace ,name ,declaration) form)
      (list namespace name (signature declaration))))
  (define types '())
  (for ([form (in-list (cdr module))])
    (match form
      [`(,(or 'type 'rec) ,_ ...) (set! types (cons form types))]
      [`(import ,namespace ,name ,declaration)
       (hash-set! definitions (take declaration 2) (signature declaration))]
      [`(,(and kind (or 'func 'global 'tag 'memory 'table)) ,id ,parts ...)
       (hash-set! definitions (list kind id) (signature form))
       (for ([part (in-list parts)])
         (match part [`(export ,name) (hash-set! exported name (list kind id))] [_ (void)]))]
      [`(export ,name (,kind ,id)) (hash-set! exported name (list kind id))]
      [_ (void)]))
  (hasheq 'types (reverse types)
          'imports (sort imports string<? #:key (lambda (v) (format "~s" v)))
          'host-imports
          (for/hash ([form (in-list (module-imports program))]
                     #:when (match form [`(import ,namespace ,_ ,_) (not (equal? namespace "core"))] [_ #f]))
            (match-define `(import ,namespace ,name ,declaration) form)
            (values (list namespace name) (signature declaration)))
          'exports (for/hash ([(name key) (in-hash exported)])
                     (values name (hash-ref definitions key)))))

;; core-interface-abi : hash? symbol? -> string?
;;   Bind the typed boundary to value tags and the explicit semantic ABI epoch.
(define (core-interface-abi boundary target)
  (artifact-digest
   (list 'webracket-core core-semantic-version target boundary
         'mutable-eq-module-variable-cell
         (list fixnum-tag immediate-tag char-tag boolean-tag
               void-value empty-value undefined-value unsafe-undefined-value eof-value
               missing-value tombstone-value immediate-mask fixnum-mask boolean-mask char-mask
               fixnum-shift boolean-shift char-shift most-positive-fixnum most-negative-fixnum))))

;; check-core-imports! : list? hash? -> void?
;;   Reject type/signature mismatches before assembling a consumer artifact.
(define (check-core-imports! module descriptor)
  (define boundary (hash-ref descriptor 'boundary))
  (unless (equal? (core-interface-abi boundary (hash-ref descriptor 'target))
                  (hash-ref descriptor 'runtime-abi))
    (error 'compile-module "core semantic/type ABI mismatch"))
  (define types
    (filter (lambda (form) (and (pair? form) (memq (car form) '(type rec)))) (cdr module)))
  ;; Generated closure types may follow the common prefix, but that prefix must
  ;; retain its recursive grouping, field types, mutability, and subtype layout.
  (unless (and (>= (length types) (length (hash-ref boundary 'types)))
               (equal? (take types (length (hash-ref boundary 'types))) (hash-ref boundary 'types)))
    (error 'compile-module "shared core type layout mismatch"))
  (for ([form (in-list (module-imports module))])
    (match form
      [`(import "core" ,name ,declaration)
       (unless (equal? (signature declaration) (hash-ref (hash-ref boundary 'exports) name #f))
         (error 'compile-module "core import signature mismatch: ~a" name))]
      [`(import ,namespace ,name ,declaration)
       #:when (not (string-prefix? namespace "module/"))
       (unless (equal? (signature declaration) (hash-ref (hash-ref boundary 'host-imports) (list namespace name) #f))
         (error 'compile-module "host import signature mismatch: ~a/~a" namespace name))]
      [_ (void)])))

(module+ test
  (require rackunit)
  (define first '(module (type $T (struct (field (mut i32))))
                         (func $f (param $x i32) (result i32) (local.get $x))
                         (global $g (mut i32) (i32.const 0))
                         (export "f" (func $f)) (export "g" (global $g))))
  (define second '(module (type $T (struct (field (mut i32))))
                          (func $f (param $y i32) (result i32) (i32.const 10))
                          (global $g (mut i32) (i32.const 99))
                          (export "f" (func $f)) (export "g" (global $g))))
  (check-equal? (core-interface-boundary first) (core-interface-boundary second))
  (define boundary (core-interface-boundary first))
  (define descriptor (hasheq 'boundary boundary 'target 'node 'runtime-abi (core-interface-abi boundary 'node)))
  (check-not-exn (lambda () (check-core-imports! '(module (type $T (struct (field (mut i32))))
                                                        (import "core" "f" (func $f (param i32) (result i32)))) descriptor)))
  (check-exn #rx"signature mismatch" (lambda () (check-core-imports! '(module (type $T (struct (field (mut i32))))
                                                                            (import "core" "g" (global $g i32))) descriptor)))
  (check-exn #rx"type layout" (lambda () (check-core-imports! '(module (type $T (struct (field i32)))) descriptor)))
  (check-not-equal? (core-interface-abi boundary 'node) (core-interface-abi boundary 'browser))
  (check-not-equal? (core-interface-abi boundary 'node)
                    (core-interface-abi (hash-set boundary 'exports (hash-set (hash-ref boundary 'exports) "g" '(global i32))) 'node))
  (check-exn #rx"host import signature mismatch"
             (lambda () (check-core-imports! '(module (type $T (struct (field (mut i32))))
                                                       (import "primitives" "unexpected" (func $f (param i32)))) descriptor)))
  (check-not-exn
   (lambda () (check-core-imports! '(module (type $T (struct (field (mut i32))))
                                            (func $f (import "core" "f") (param $x i32) (result i32))
                                            (global $g (import "core" "g") (mut i32))) descriptor)))
  (check-exn #rx"core import signature mismatch"
             (lambda () (check-core-imports! '(module (type $T (struct (field (mut i32))))
                                                       (func $f (import "core" "f") (param f64) (result i32))) descriptor)))
  (check-exn #rx"core import signature mismatch"
             (lambda () (check-core-imports! '(module (type $T (struct (field (mut i32))))
                                                       (global $g (import "core" "g") i32)) descriptor)))
  (check-exn #rx"host import signature mismatch"
             (lambda () (check-core-imports! '(module (type $T (struct (field (mut i32))))
                                                       (func $f (import "primitives" "unexpected") (param i32))) descriptor)))
  (define host-module '(module (func $host (import "js" "f") (param i32) (result i32))
                               (export "f" (func $host))))
  (define host-boundary (core-interface-boundary host-module))
  (check-equal? (hash-ref (hash-ref host-boundary 'exports) "f") '(func (param i32) (result i32)))
  (check-equal? (hash-ref (hash-ref host-boundary 'host-imports) '("js" "f")) '(func (param i32) (result i32)))
  (define overlapping
    (core-interface-boundary '(module (global $void (export "value") (ref eq) (ref.i31 (i32.const 1)))
                                       (func $void (result i32) (i32.const 0))
                                       (export "procedure" (func $void)))))
  (check-equal? (hash-ref (hash-ref overlapping 'exports) "value") '(global (ref eq)))
  (check-equal? (hash-ref (hash-ref overlapping 'exports) "procedure") '(func (result i32))))
