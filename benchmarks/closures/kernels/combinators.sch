;; literal : char? -> procedure?
;;   Match one character and pass the next position to the continuation.
(define (literal ch)
  (lambda (text i accept)
    (and (< i (string-length text))
         (char=? (string-ref text i) ch)
         (accept (+ i 1)))))

;; followed-by : procedure? procedure? -> procedure?
;;   Run the second parser at each successful end of the first.
(define (followed-by p q)
  (lambda (text i accept)
    (p text i (lambda (j) (q text j accept)))))

;; either : procedure? procedure? -> procedure?
;;   Retry at the original position if the entire first alternative fails.
(define (either p q)
  (lambda (text i accept)
    (or (p text i accept) (q text i accept))))

;; many : procedure? -> procedure?
;;   Repeat a parser that consumes at least one character on success.
(define (many p)
  (define (repeat text i accept)
    (or (accept i)
        (p text i (lambda (j) (repeat text j accept)))))
  repeat)

;; words : natural? -> list?
;;   Construct every word of the given length over the four-letter alphabet.
(define (words n)
  (let build ([left n] [suffix '()] [result '()])
    (if (zero? left)
        (cons (list->string suffix) result)
        (let loop ([i 0] [acc result])
          (if (= i 4)
              acc
              (loop (+ i 1) (build (- left 1) (cons (string-ref "abcd" i) suffix) acc)))))))

;; combinators : list? -> natural?
;;   Count complete matches of (ab|ac)*d. The alternatives share a prefix.
(define (combinators input)
  (define a (literal #\a))
  (define pair (either (followed-by a (literal #\b)) (followed-by a (literal #\c))))
  (define parse (followed-by (many pair) (literal #\d)))
  (let loop ([xs input] [hits 0])
    (if (null? xs)
        hits
        (let* ([text (car xs)]
               [matched? (parse text 0 (lambda (end) (= end (string-length text))))])
          (loop (cdr xs) (if matched? (+ hits 1) hits))))))
