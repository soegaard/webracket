;; Reducer transformations with both immutable and per-fold mutable captures.

;; mapping : procedure? -> procedure?
;;   Apply f before sending a value downstream.
(define (mapping f)
  (lambda (next) (lambda (acc x) (next acc (f x)))))

;; filtering : procedure? -> procedure?
;;   Skip inputs that fail the predicate.
(define (filtering keep?)
  (lambda (next) (lambda (acc x) (if (keep? x) (next acc x) acc))))

;; indexed : -> procedure?
;;   Allocate a private one-based counter for the accepted values of a fold.
(define (indexed)
  (lambda (next)
    (let ((i 0))
      (lambda (acc x)
        (set! i (+ i 1))
        (next acc (* i x))))))

;; pipeline : integer? -> procedure?
;;   Compose a shift, an even filter, and an index-weighted reduction.
(define (pipeline offset)
  (let ((shift (mapping (lambda (x) (+ x offset))))
        (keep (filtering even?))
        (weight (indexed)))
    (lambda (next) (shift (keep (weight next))))))

;; transduce : procedure? vector? -> integer?
;;   Construct a fresh reducer and process a vector without intermediate lists.
(define (transduce xf input)
  (let ((step (xf (lambda (acc x) (+ acc x)))))
    (let loop ((i 0) (acc 0))
      (if (= i (vector-length input)) acc
          (loop (+ i 1) (step acc (vector-ref input i)))))))

;; make-input : integer? -> vector?
;;   Prepare consecutive integers outside the timed interval.
(define (make-input n)
  (let ((v (make-vector n)))
    (do ((i 0 (+ i 1))) ((= i n) v)
      (vector-set! v i i))))

;; run-pipelines : vector? -> list?
;;   Reuse one transformation twice to exercise counter isolation.
(define (run-pipelines v)
  (let ((a (pipeline 1)) (b (pipeline 3)))
    (list (transduce a v) (transduce b v) (transduce a v))))
