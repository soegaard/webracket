#lang webracket/base

(require racket/flonum)

(define v (read (open-input-string "#fl(1.0 -0.0 3.5)")))
(define port (open-output-string))
(write v port)
(displayln (list (flvector? v)
                 (equal? v (flvector 1.0 -0.0 3.5))
                 (equal? (get-output-string port) "#fl(1.0 -0.0 3.5)")))
