;; Adapted from Racket shootout/hash.rkt (see LICENSE-MIT.txt).

;; hash-lookup : exact-nonnegative-integer? -> exact-nonnegative-integer?
;;   Insert hexadecimal keys and count hits among the decimal spellings.
(define (hash-lookup n)
  (let* ([hash (make-hash)]
         [accum 0]
         [false (lambda () #f)])
    (let loop ([i 1])
      (unless (> i n)
        (hash-set! hash (number->string i 16) i)
        (loop (add1 i))))
    (let loop ([i n])
      (unless (zero? i)
        (when (hash-ref hash (number->string i) false)
          (set! accum (+ accum 1)))
        (loop (sub1 i))))
    accum))
