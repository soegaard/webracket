;;; Reuse one temporary per Wasm function for checked global reads.
;;; Each read writes its temporary and consumes it within one block, so
;;; separate declarations and entry prefills add code without storing a live
;;; value. For example, successive reads of a and b use the same local, with
;;; the second read still reporting b if its binding is undefined.

#lang racket/base

(provide reuse-checked-global-scratch)

(require racket/match
         racket/set
         "wasm-utils.rkt")

;; reuse-checked-global-scratch : list? (set/c symbol?) -> list?
;;   Coalesce the registered checked-read locals within each emitted function.
(define (reuse-checked-global-scratch module scratch-names)
  (define undefined (Undefined))

  ;; reuse-in-function : datum? -> datum?
  ;;   Keep the first scratch declaration and discard redundant prologue stores.
  (define (reuse-in-function form)
    (match form
      [(list* 'func name parts)
       (define scratches
         (for/list ([part (in-list parts)]
                    #:do [(define local
                            (match part
                              [(list 'local local '(ref eq)) local]
                              [_ #f]))]
                    #:when (and local (set-member? scratch-names local)))
           local))
       (cond
         [(null? scratches) form]
         [else
          (define first-scratch (car scratches))
          (define scratch-set (list->seteq scratches))

          ;; discard? : datum? -> boolean?
          ;;   Recognize duplicate declarations and scratch prologue stores.
          (define (discard? part)
            (match part
              [(list 'local local '(ref eq))
               (and (not (eq? local first-scratch))
                    (set-member? scratch-set local))]
              [(list 'local.set local (== undefined))
               (set-member? scratch-set local)]
              [_ #f]))

          ;; rewrite : datum? -> datum?
          ;;   Redirect local operations to the function's retained scratch.
          (define (rewrite part)
            (match part
              [(list* (and op (or 'local.get 'local.set 'local.tee)) local operands)
               (cons op
                     (cons (if (set-member? scratch-set local) first-scratch local)
                           (map rewrite operands)))]
              [(? pair?) (map rewrite part)]
              [_ part]))

          (list* 'func name
                 (for/list ([part (in-list parts)] #:unless (discard? part))
                   (rewrite part)))])]
      [_ form]))

  (if (set-empty? scratch-names)
      module
      (cons 'module (map reuse-in-function (cdr module)))))
