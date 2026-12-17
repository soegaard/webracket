;; Adapted from Racket shootout/strcat.rkt (see LICENSE-MIT.txt).
(define hello (string->bytes/utf-8 "hello\n"))

;; strcat : natural? -> natural?
;;   Append the same six bytes n times and report the output position.
(define (strcat n)
  (define p (open-output-bytes))
  (let loop ([n n])
    (unless (zero? n)
      (display hello p)
      (loop (sub1 n))))
  (file-position* p))
