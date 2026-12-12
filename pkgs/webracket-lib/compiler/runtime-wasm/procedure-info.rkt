#lang racket/base

(require racket/match)

(provide share-procedure-info)

;; literal-arity? : datum? -> boolean?
;;   Accept only immediate markers and private, read-only arity tables.
;;   The dispatcher's mutable $arities and $arms arrays stay on the case closure.
(define (literal-arity? form)
  (match form
    [`(ref.i31 (i32.const ,(? exact-integer?))) #t]
    [`(ref.cast (ref eq) (array.new_fixed $I32Array ,n (i32.const ,ms) ...))
     (and (equal? n (length ms)) (andmap exact-integer? ms))]
    [_ #f]))

;; shareable-info? : datum? -> boolean?
;;   Exclude runtime-computed arities, caller-supplied realms and dynamic invokers.
(define (shareable-info? form)
  (match form
    [`(struct.new $ProcedureInfo ,(? literal-arity?)
                  ,(or '(global.get $false)
                       '(global.get $the-racket-realm)
                       '(global.get $the-racket/primitive-realm)
                       `(ref.i31 (i32.const ,(? exact-integer?))))
                  (ref.func ,(? symbol?))) #t]
    [_ #f]))

;; info-getter : symbol? datum? -> datum?
;;   Initialize on first use. A realm global can still contain the startup
;;   placeholder, so reuse its descriptor only while the realm is unchanged.
(define (info-getter name info)
  (match-define `(struct.new $ProcedureInfo ,_ ,realm ,_) info)
  (define cached `(ref.as_non_null (global.get ,name)))
  (define reuse
    (match realm
      [`(global.get ,(or '$the-racket-realm '$the-racket/primitive-realm))
       `(if (ref.eq (struct.get $ProcedureInfo $realm ,cached) ,realm)
            (then (return ,cached)))]
      [_ `(return ,cached)]))
  `(func ,name (result (ref $ProcedureInfo))
         (if (i32.eqz (ref.is_null (global.get ,name))) (then ,reuse))
         (global.set ,name ,info)
         ,cached))

;; share-procedure-info : datum? -> datum?
;;   Intern constant descriptors within a finished Wasm module. Run after
;;   pruning and splitting so each instance owns its private cache and uses
;;   only the imports already required by its constructors. Global initializers
;;   must remain constant expressions and cannot call getters.
(define (share-procedure-info module)
  (define names (make-hash))
  (define definitions '())
  ;; register! : datum? -> symbol?
  ;;   Emit one nullable global and one getter per distinct tuple in encounter order.
  (define (register! info)
    (hash-ref! names info
               (lambda ()
                 (define name (string->symbol (format "$procedure-info.~a" (hash-count names))))
                 (set! definitions
                       (list* (info-getter name info)
                              `(global ,name (mut (ref null $ProcedureInfo)) (ref.null $ProcedureInfo))
                              definitions))
                 name)))
  ;; rewrite : datum? -> datum?
  ;;   Preserve shared subtrees when no constructor changes.
  (define (rewrite form)
    (cond
      [(not (pair? form)) form]
      [(and (eq? (car form) 'struct.new) (shareable-info? form))
       `(call ,(register! form))]
      [else
       (define a (rewrite (car form)))
       (define d (rewrite (cdr form)))
       (if (and (eq? a (car form)) (eq? d (cdr form))) form (cons a d))]))
  (define forms
    (for/list ([form (in-list (cdr module))])
      (if (and (pair? form) (eq? (car form) 'func)) (rewrite form) form)))
  (if (null? definitions) module `(module ,@forms ,@(reverse definitions))))

(module+ test
  (require rackunit racket/list)

  (define arity '(ref.i31 (i32.const 2)))
  (define realm '(global.get $the-racket-realm))
  (define invoke '(ref.func $invoke-closure))
  (define info `(struct.new $ProcedureInfo ,arity ,realm ,invoke))
  (define markers '(ref.cast (ref eq) (array.new_fixed $I32Array 2 (i32.const 1) (i32.const 3))))
  (define cases `(struct.new $ProcedureInfo ,markers ,realm (ref.func $invoke-case-closure)))
  (define sample
    `(module
       (func $a ,info ,cases)
       (func $b ,info ,cases
             (struct.new $ProcedureInfo ,arity (global.get $false) ,invoke)
             (struct.new $ProcedureInfo ,arity ,realm (ref.func $invoke-struct))
             (struct.new $ProcedureInfo (ref.i31 (i32.const 4)) ,realm ,invoke))))
  (define result (share-procedure-info sample))
  (check-equal? result (share-procedure-info sample))
  (match-define `(module (func $a ,a ,c) (func $b ,b ,d ,others ...) ,defs ...) result)
  (check-equal? a b)
  (check-equal? c d)
  (check-equal? (length defs) 10)
  (check-equal? (length (remove-duplicates (list* a c others))) 5)
  (check-match (second defs)
    `(func ,_ (result (ref $ProcedureInfo))
           (if ,_ (then (if (ref.eq ,_ (global.get $the-racket-realm)) ,_)))
           (global.set ,_ ,(== info)) ,_))

  ;; Global expressions, nonconstant inputs and arrays supplied by a caller
  ;; must retain their original evaluation context.
  (define unshared
    `(module
       (global $fixed (ref $ProcedureInfo)
               (struct.new $ProcedureInfo ,arity (global.get $false) ,invoke))
       (func $dynamic
             (struct.new $ProcedureInfo (local.get $arity) ,realm ,invoke)
             (struct.new $ProcedureInfo ,arity (local.get $realm) ,invoke)
             (struct.new $ProcedureInfo ,arity ,realm (local.get $invoke))
             (struct.new $ProcedureInfo
                         (ref.cast (ref eq) (array.new_fixed $I32Array 1 (local.get $n)))
                         ,realm ,invoke))))
  (check-eq? (share-procedure-info unshared) unshared))
