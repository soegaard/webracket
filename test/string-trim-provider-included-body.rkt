;; Keep the require in an included body to exercise host keyword expansion
;; before WebRacket selects the runtime provider.
(require racket/string)
(provide trim-included trim-included/options native-trim)

;; trim-included : string? -> string?
;;   Reproduce the generated five-argument helper for a plain public call.
(define (trim-included str)
  (string-trim str))

;; trim-included/options : string? (or/c string? regexp?) any/c any/c any/c -> string?
;;   Exercise the host helper with explicit separator and keyword values.
(define (trim-included/options str sep left? right? repeat?)
  (string-trim str sep #:left? left? #:right? right? #:repeat? repeat?))

;; native-trim is the public procedure value, distinct from its internal helper.
(define native-trim string-trim)
