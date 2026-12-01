#lang racket/base

;; Expansion-only adapter. Racket retains ownership of reading, custom readers,
;; lexical context, relative paths, and external-file dependency registration.
(provide rewrite-include)
(require (for-syntax racket/base racket/list "require-paths.rkt"))

(begin-for-syntax
  ;; rewrite : syntax? phase? list? -> syntax?
  ;;   Apply the caller's policy only in declaration contexts and at phase zero.
  (define (rewrite stx phase policy)
    (define parts (syntax->list stx))
    (define head (and (pair? parts) (syntax-e (car parts))))
    ;; rebuild : list? -> syntax?
    ;;   Retain the include's lexical context and each child's source location.
    (define (rebuild body) (datum->syntax stx (cons (car parts) body) stx stx))
    (case head
      [(require #%require)
       (rebuild
        (for/list ([spec (in-list (cdr parts))])
          (define datum (syntax->datum spec))
          (define rewritten
            (map-require-spec-paths
             (lambda (path at selected?)
               (define name (module-path-compile-stub-name path))
               (define row (and selected? (eqv? at 0) name (assq name policy)))
               (if row (cdr row) path)) datum phase))
          (if (equal? datum rewritten) spec (datum->syntax spec rewritten spec spec))))]
      [(begin #%module-begin #%plain-module-begin)
       (rebuild (map (lambda (form) (rewrite form phase policy)) (cdr parts)))]
      [(begin-for-syntax)
       (rebuild (map (lambda (form) (rewrite form (require-phase+ phase 1) policy)) (cdr parts)))]
      [(module module*)
       (rebuild (append (take (cdr parts) 2)
                        (map (lambda (form) (rewrite form 0 policy)) (cdddr parts))))]
      [(module+)
       (rebuild (cons (cadr parts) (map (lambda (form) (rewrite form 0 policy)) (cddr parts))))]
      [(include include/reader include-at/relative-to include-at/relative-to/reader)
       (define wrapper (car (generate-temporaries '(provider-include))))
       #`(begin
           (require (only-in webracket-lib/compiler/private/include-provider [rewrite-include #,wrapper]))
           (#,wrapper #,phase #,policy #,stx))]
      [else stx])))

;; rewrite-include : syntax? -> syntax?
;;   Expand the original include once, stopping before its declarations run.
(define-syntax (rewrite-include stx)
  (syntax-case stx ()
    [(_ phase policy original)
     (rewrite (local-expand #'original (syntax-local-context) (list #'begin))
              (syntax->datum #'phase) (syntax->datum #'policy))]))
