;; candidates : natural? natural? -> list?
;;   Build the inclusive range of candidate integers eagerly.
(define (candidates lo hi)
  (if (> lo hi) '() (cons lo (candidates (+ lo 1) hi))))

;; sieve : list? -> list?
;;   Keep each prime and recursively filter its multiples from the tail.
(define (sieve xs)
  (define (remove-multiples p rest)
    (cond
      [(null? rest) '()]
      [(zero? (remainder (car rest) p)) (remove-multiples p (cdr rest))]
      [else (cons (car rest) (remove-multiples p (cdr rest)))]))
  (if (null? xs)
      '()
      (cons (car xs) (sieve (remove-multiples (car xs) (cdr xs))))))

;; primes : natural? -> list?
;;   Return every prime up to and including n.
(define (primes n)
  (sieve (candidates 2 n)))
