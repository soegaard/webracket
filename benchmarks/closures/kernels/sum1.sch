;; sum-input : string? -> flonum?
;;   Read decimal numbers through EOF, accumulating in input order.
(define (sum-input text)
  (define port (open-input-string text))
  (let loop ([sum 0.0])
    (define x (read port))
    (if (eof-object? x) sum (loop (+ sum x)))))
