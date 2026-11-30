#lang webracket/base
(provide next-value)
(define state (box 40))
;; next-value : -> exact-integer?
;;   Exercise an exported closure and its shared mutable GC state.
(define (next-value)
  (set-box! state (+ (unbox state) 1))
  (unbox state))
