;; Keep this require in the included body: it reproduces the host expander's
;; generated sort helpers used by the web-easy mock module.
(require racket/list)
(provide sort-included sort-included/key sort-included/cached
         sort-companion-assq sort-companion-filter)

;; sort-included : list? procedure? -> list?
;;   Exercise the plain fallback and expanded keyword helper from racket/list.
(define (sort-included xs less-than?)
  (sort xs less-than?))

;; sort-included/key : list? procedure? procedure? -> list?
;;   Preserve the key argument when calling the compiled sort helper.
(define (sort-included/key xs less-than? key)
  (sort xs less-than? #:key key))

;; sort-included/cached : list? procedure? procedure? -> list?
;;   Preserve the cache flag separately from the key procedure.
(define (sort-included/cached xs less-than? key)
  (sort xs less-than? #:key key #:cache-keys? #t))

;; sort-companion-assq : any/c list? -> any/c
;;   Keep re-exported bindings alongside sort's generated helpers in its import group.
(define (sort-companion-assq key entries)
  (assq key entries))

;; sort-companion-filter : procedure? list? -> list?
;;   Cover the mixed import group present in the web-easy mock backend.
(define (sort-companion-filter predicate xs)
  (filter predicate xs))
