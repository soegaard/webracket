;; reverse-lines : string? -> string?
;;   Read all lines before writing them in reverse order, including empty lines.
(define (reverse-lines text)
  (define in (open-input-string text))
  (define out (open-output-string))
  (let loop ([lines '()])
    (define line (read-line in))
    (cond
      [(eof-object? line)
       (for-each (lambda (s) (write-string s out) (newline out)) lines)
       (get-output-string out)]
      [else (loop (cons line lines))])))
