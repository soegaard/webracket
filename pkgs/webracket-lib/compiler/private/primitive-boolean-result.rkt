#lang racket/base

;; See docs/primitive-semantics.md. Only a fixed boolean normal-result fact
;; crosses this boundary. Argument checks, effects and repeatability are separate.
(require (only-in "primitive-semantics.rkt"
                  primitive-semantics-table primitive-semantics-ref
                  primitive-positional-predicate-pilot-names
                  primitive-semantics-signatures primitive-signature-results))

(provide primitive-boolean-result-pilot-names
         make-primitive-boolean-result-table primitive-boolean-result-ref
         primitive-boolean-result-binding-key current-primitive-boolean-result-mode)

;; Explicit adoption: a new declaration cannot enable a result-type consumer.
(define primitive-boolean-result-pilot-names
  (append
   '(not fixnum? boolean? char? null? void? eof-object? pair? string? bytes? symbol?
    keyword? vector? box? number? real? rational? integer? exact-integer?
    boolean=? char=? string=? symbol=? bytes=? string-ci=? = < <= > >= zero?
    char<? char<=? char>? char>=? char-ci=? char-ci<? char-ci<=? char-ci>? char-ci>=?
    string<? string<=? string>? string>=? bytes<? bytes>?
    immutable? mutable-box? immutable-box? mutable-vector? immutable-vector?
    mutable-string? immutable-string? mutable-bytes? immutable-bytes?
    mutable-hash? immutable-hash? hash? hash-eq? hash-eqv? hash-equal? hash-equal-always?
    hash-empty? hash-has-key?
    eq? eqv? equal? equal-always? hash-keys-subset?
    exn? exn:fail? exn:fail:contract? exn:fail:contract:arity? exn:fail:contract:continuation?
    exn:fail:contract:divide-by-zero? exn:fail:contract:non-fixnum-result? exn:fail:contract:variable?
    exn:fail:read? exn:fail:read:eof? exn:fail:read:non-char?
    exn:fail:out-of-memory? exn:fail:unsupported? exn:fail:user?
    exn:fail:filesystem? exn:fail:filesystem:exists? exn:fail:filesystem:version? exn:fail:filesystem:errno?
    exn:fail:filesystem:missing-module? exn:fail:network? exn:fail:network:errno?
    exn:fail:syntax? exn:fail:syntax:missing-module? exn:fail:syntax:unbound?
    srcloc?
    syntax? identifier?
    exn:srclocs?
    prefab-key?
    struct-type? struct-type-authentic? procedure-struct-type?
    struct-constructor-procedure? struct-predicate-procedure? struct-accessor-procedure? struct-mutator-procedure?
    struct-type-property? struct-type-property-accessor-procedure? struct-type-property-predicate-procedure?
    arity-at-least? procedure? procedure-arity? primitive? primitive-closure? procedure-arity-includes?
    date? date*? date-dst?
    char-alphabetic? char-lower-case? char-upper-case? char-title-case? char-numeric? char-symbolic?
    char-punctuation? char-graphic? char-whitespace? char-blank? char-iso-control? char-extended-pictographic?
    complex? flonum? double-flonum? single-flonum? single-flonum-available?
    fixnum-for-every-system? fxzero? byte? exact-nonnegative-integer? exact-positive-integer?
    positive-integer? negative-integer? nonpositive-integer? nonnegative-integer? natural?
    positive? negative? even? odd?
    exact? inexact? inexact-real? nan? infinite?
    fx= fx< fx<= fx> fx>=
    fl= fl< fl<= fl> fl>=
    symbol-interned? symbol-unreadable? symbol<? keyword<?
    port? input-port? output-port? string-port? port-closed? port-counts-lines? byte-ready? char-ready?
    progress-evt? port-provides-progress-evts? port-writes-atomic? port-writes-special?
    file-stream-port? terminal-port?
    path? path-for-some-system? path-string? path-element?
    absolute-path? relative-path? complete-path? path-has-extension?
    treelist? treelist-empty? treelist-member?
    bitwise-bit-set? vector-empty?
    parameter? parameterization?
    pseudo-random-generator?
    thread-group? thread-cell?
    custodian? custodian-shut-down? custodian-box? security-guard?
    logger? log-level? log-receiver?
    channel? channel-put-evt?
    semaphore? semaphore-peek-evt? semaphore-try-wait?
    evt? handle-evt?
    will-executor?)
   primitive-positional-predicate-pilot-names))

;; make-primitive-boolean-result-table : hash? -> immutable-hash?
;;   Project whether every signature returns exactly one boolean normally.
(define (make-primitive-boolean-result-table table)
  (for/hash ([name (in-list primitive-boolean-result-pilot-names)])
    (define key   (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-boolean-result "missing approved declaration: ~s" key))
    (define signatures (primitive-semantics-signatures entry))
    (values key
            (and (pair? signatures)
                 (for/and ([signature (in-list signatures)])
                   (equal? (primitive-signature-results signature) '(values boolean)))))))

(define pilot-results (make-primitive-boolean-result-table primitive-semantics-table))

;; current-primitive-boolean-result-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select the verification path without adding a CLI option.
(define current-primitive-boolean-result-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-boolean-result-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-boolean-result-ref : any/c (-> boolean?) [#:results hash?] -> boolean?
;;   Read approved result facts, allowing only reviewed unknown-to-boolean changes.
;; The optional projection defaults to the live pilot and supports negative tests.
(define (primitive-boolean-result-ref key legacy #:results [results pilot-results])
  (define adopted? (hash-has-key? results key))
  (define boolean-result? (hash-ref results key #f))
  (case (current-primitive-boolean-result-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (define reviewed-refinement?
       (and (eq? previous #f)
            (eq? boolean-result? #t)
            (eq? (hash-ref pilot-results key #f) #t)))
     (when (and adopted? (not (equal? boolean-result? previous)) (not reviewed-refinement?))
       (error 'primitive-boolean-result "result disagreement for ~s: legacy ~s, metadata ~s"
              key previous boolean-result?))
     previous]
    [(metadata) (if adopted? boolean-result? (legacy))]))

;; primitive-boolean-result-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Resolve the approved core bindings by identity, including renamed imports.
(define (primitive-boolean-result-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (for/or ([name (in-list primitive-boolean-result-pilot-names)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))
