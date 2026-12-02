;; Both repros use only bootstrap primitives and hygienic local macros.
(displayln
 (list
  (list 'if-binding
        (let ([x (box 1)])
          (define-syntax-rule (outer) x)
          (let ([x (box 2)])
            (define (choose flag) (unbox (if flag x (outer))))
            (list (choose #t) (choose #f)))))
  (list 'string-binding
        (let ([x "a"])
          (define-syntax-rule (outer) x)
          (let ([x "b"])
            (string=? (string-copy x) (string-copy (outer))))))))
