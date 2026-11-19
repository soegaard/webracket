;; key : -> list?
;;   Return a quoted list used as an identity-based hash key.
(define (key) '(x))
(define table (make-hasheq))
(hash-set! table (key) 'found)
(displayln (hash-ref table (key) 'missing))
