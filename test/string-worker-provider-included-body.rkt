;; An included require retains native keyword-worker identity during expansion.
(require racket/string)
(provide split-class-tokens split-options split-default join-class-tokens join-options)

;; split-class-tokens : string? -> (listof string?)
;;   Reproduce the disabled menu item's ordinary separator call.
(define (split-class-tokens text)
  (string-split text " "))

;; split-options : string? string? any/c any/c -> (listof string?)
;;   Keep both option values dynamic to verify the worker's argument order.
(define (split-options text separator trim? repeat?)
  (string-split text separator #:trim? trim? #:repeat? repeat?))

;; split-default : string? any/c -> (listof string?)
;;   Exercise the host worker's omitted separator and trimming option.
(define (split-default text trim?)
  (string-split text #:trim? trim?))

;; join-class-tokens : (listof string?) -> string?
;;   Reproduce the disabled menu item's join after splitting its class tokens.
(define (join-class-tokens tokens)
  (string-join tokens " "))

;; join-options : (listof string?) string? string? string? string? -> string?
;;   Distinguish the three keyword strings from the positional list and separator.
(define (join-options tokens separator before-first before-last after-last)
  (string-join tokens separator #:before-first before-first
               #:before-last before-last #:after-last after-last))
