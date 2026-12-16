;; copy-text : string? -> string?
;;   Copy the input character by character between fresh string ports.
(define (copy-text text)
  (define in (open-input-string text))
  (define out (open-output-string))
  (let loop ()
    (define ch (read-char in))
    (cond
      [(eof-object? ch) (get-output-string out)]
      [else (write-char ch out) (loop)])))
