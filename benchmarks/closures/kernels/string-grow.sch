;; grow-string : integer? -> list?
;;   Double and rotate an evolving string, checking length and content.
(define (grow-string rounds)
  (let grow ([s "abcdef"] [left rounds])
    (if (zero? left)
        (let ([n (string-length s)])
          (list n (substring s 0 16) (substring s (- n 16) n)))
        (let* ([next (string-append "123" s "456" s "789")]
               [n (string-length next)]
               [mid (quotient n 2)])
          (grow (string-append (substring next mid n) (substring next 0 (+ mid 1)))
                (- left 1))))))
