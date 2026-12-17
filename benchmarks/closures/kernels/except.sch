;; Adapted from Racket shootout/except.rkt (see LICENSE-MIT.txt).
(define HI 0)
(define LO 0)

(define (hi-excp? x) (eq? x 'Hi_Exception))
(define (lo-excp? x) (eq? x 'Lo_Exception))
(define (true? x) (if (boolean? x) x #t))

(define (some_fun n)
  (with-handlers
      ([true? (lambda (exn) #f)])
    (hi_fun n)))

(define (hi_fun n)
  (with-handlers
      ([hi-excp? (lambda (exn) (set! HI (+ HI 1))) ])
    (lo_fun n)))

(define (lo_fun n)
  (with-handlers
      ([lo-excp? (lambda (exn) (set! LO (+ LO 1))) ])
    (blowup n)))

(define (blowup n)
  (if (= 0 (modulo n 2))
      (raise 'Hi_Exception)
      (raise 'Lo_Exception)))

;; exceptions : exact-nonnegative-integer? -> list?
;;   Reset both counters so every batch observes just its own handler calls.
(define (exceptions n)
  (set! HI 0)
  (set! LO 0)
  (do ((i 0 (+ i 1)))
      ((= i n) (list HI LO))
    (some_fun i)))
