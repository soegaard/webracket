;; word-count : string? -> list?
;;   Count newlines, words and characters using the R7RS space and LF delimiters.
(define (word-count text)
  (define in (open-input-string text))
  (let loop ([lines 0] [words 0] [chars 0] [inside? #f])
    (define ch (read-char in))
    (cond
      [(eof-object? ch) (list lines words chars)]
      [(char=? ch #\space) (loop lines words (+ chars 1) #f)]
      [(char=? ch #\newline) (loop (+ lines 1) words (+ chars 1) #f)]
      [else (loop lines (if inside? words (+ words 1)) (+ chars 1) #t)])))
