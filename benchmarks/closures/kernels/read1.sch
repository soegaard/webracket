;; read-datums : string? -> list?
;;   Read through EOF, retaining only the count and the last datum.
(define (read-datums text)
  (define port (open-input-string text))
  (let loop ([count 0] [last #f])
    (define x (read port))
    (if (eof-object? x)
        (list count last)
        (loop (+ count 1) x))))
