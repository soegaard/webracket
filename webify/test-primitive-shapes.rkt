#lang racket/base

(require racket/file
         racket/list
         racket/runtime-path
         racket/string
         rackunit
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  primitive-inline-spec-ref
                  primitive-inline-spec-kind
                  primitive-inline-spec-accepted-counts)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
                  primitive-arity-ref))

(define-runtime-path repo-root "..")
(define runtime-core-dir   (build-path repo-root "pkgs" "webracket-lib" "compiler" "runtime-wasm" "core"))

(define runtime-core-source
  (string-join
   (for/list ([path (in-list (sort (find-files (lambda (path)
                                               (regexp-match? #rx"[.]rkt$" (path->string path)))
                                             runtime-core-dir)
                                  string<?
                                  #:key path->string))])
     (file->string path))
   "\n"))

(define optional-direct-wrapper-expectations
  '((check-list           (1 2)   "$Prim12")
    (number->string       (1 2)   "$Prim12")
    (string-join          (1 2)   "$Prim12")
    (make-bytes           (1 2)   "$Prim12")
    (make-string          (1 2)   "$Prim12")
    (make-vector          (1 2)   "$Prim12")
    (open-input-bytes     (1 2)   "$Prim12")
    (open-input-string    (1 2)   "$Prim12")
    (read-bytes           (1 2)   "$Prim12")
    (read-string          (1 2)   "$Prim12")
    (write-byte           (1 2)   "$Prim12")
    (write-char           (1 2)   "$Prim12")
    (vector-copy          (1 2 3) "$Prim13")
    (vector->values       (1 2 3) "$Prim13")
    (string-utf-8-length  (1 2 3) "$Prim13")
    (range                (1 2 3) "$Prim13")
    (hash-iterate-key     (2 3)   "$Prim23")
    (hash-iterate-value   (2 3)   "$Prim23")
    (hash-iterate-pair    (2 3)   "$Prim23")
    (hash-iterate-key+value (2 3) "$Prim23")
    (mutable-hash-iterate-key (2 3) "$Prim23")
    (mutable-hash-iterate-value (2 3) "$Prim23")
    (mutable-hash-iterate-pair (2 3) "$Prim23")
    (mutable-hash-iterate-key+value (2 3) "$Prim23")))

;; runtime-direct-wrapper-type : symbol? -> (or/c string? #f)
;;   Read the direct `(func $name (type $Prim..))` wrapper type from the core modules.
(define (runtime-direct-wrapper-type name)
  (define match
    (regexp-match
     (pregexp
      (format "\\(func[[:space:]]+\\$~a[[:space:]]+\\(type[[:space:]]+(\\$Prim[0-9]+)\\)"
              (regexp-quote (symbol->string name))))
     runtime-core-source))
  (and match (cadr match)))

;; runtime-generated-hash-key/value-wrapper-uses-prim12? : -> boolean?
;;   Check the generated hash-keys/hash-values wrapper group has the [1 2] type.
(define (runtime-generated-hash-key/value-wrapper-uses-prim12?)
  (regexp-match?
   #px"\\[prim[[:space:]]+'\\(\\$hash-keys[[:space:]]+\\$hash-values\\)\\].*?`\\(func[[:space:]]+,prim[[:space:]]+\\(type[[:space:]]+\\$Prim12\\)"
   runtime-core-source))

(test-case "hash-keys/hash-values optional primitive shapes stay consistent"
  (for ([name (in-list '(hash-keys hash-values))])
    (check-equal? (primitive-arity-ref (list 'core name) (lambda () #f)) '(1 2) (symbol->string name))
    (define spec (primitive-inline-spec-ref name))
    (check-equal? (primitive-inline-spec-kind spec) 'optional/default (symbol->string name))
    (check-equal? (primitive-inline-spec-accepted-counts spec) '(1 2) (symbol->string name)))
  (check-true (runtime-generated-hash-key/value-wrapper-uses-prim12?)))

(test-case "sample optional direct primitive wrappers match their arity declarations"
  (for ([row (in-list optional-direct-wrapper-expectations)])
    (define name (first row))
    (define expected-arity (second row))
    (define expected-type (third row))
    (check-equal? (primitive-arity-ref (list 'core name) (lambda () #f))
                  expected-arity
                  (symbol->string name))
    (check-equal? (runtime-direct-wrapper-type name)
                  expected-type
                  (symbol->string name))))

(module+ main
  (void))
