;; Hoot preamble for the sequence forms used by Racket's meteor.
;; The same kernel supplies the board geometry, search and pruning on all hosts.

(define null '())
(define (add1 x) (+ x 1))
(define (sub1 x) (- x 1))
(define (bitwise-bit-set? n i) (not (zero? (bitwise-and n (arithmetic-shift 1 i)))))
(define (list->bytes xs) (apply bytevector xs))

;; bytes<? : bytevector? bytevector? -> boolean?
;;   Compare the two fixed-width color boards lexicographically.
(define (bytes<? a b)
  (let next ((i 0))
    (and (< i (bytevector-length a))
         (let ((x (bytevector-u8-ref a i)) (y (bytevector-u8-ref b i)))
           (if (= x y) (next (+ i 1)) (< x y))))))
(define (bytes>? a b) (bytes<? b a))

(define-syntax for
  (syntax-rules (in-range in-list in-vector in-naturals)
    ((_ ((x (in-range n))) body ...)
     (let ((limit n))
       (do ((x 0 (+ x 1))) ((= x limit)) body ...)))
    ((_ ((x (in-list xs))) body ...)
     (for-each (lambda (x) body ...) xs))
    ((_ ((x (in-list xs)) (i (in-naturals))) body ...)
     (do ((rest xs (cdr rest)) (i 0 (+ i 1)))
         ((null? rest))
       (let ((x (car rest))) body ...)))
    ((_ ((x (in-vector xs))) body ...)
     (for ((i (in-naturals)) (x (in-vector xs))) body ...))
    ((_ ((i (in-naturals)) (x (in-vector xs))) body ...)
     (let ((v xs))
       (for ((i (in-range (vector-length v))))
         (let ((x (vector-ref v i))) body ...))))))

(define-syntax for*
  (syntax-rules ()
    ((_ () body ...) (begin body ...))
    ((_ (#:when test rest ...) body ...)
     (when test (for* (rest ...) body ...)))
    ((_ (binding rest ...) body ...)
     (for (binding) (for* (rest ...) body ...)))))

(define-syntax for/fold
  (syntax-rules (in-range in-list)
    ((_ ((a init) ...) ((i (in-range n))) body)
     (let ((limit n))
       (let loop ((i 0) (a init) ...)
         (if (= i limit)
             (values a ...)
             (let-values (((a ...) body)) (loop (+ i 1) a ...))))))
    ((_ ((a init)) ((x (in-list xs))) body)
     (let loop ((rest xs) (a init))
       (if (null? rest) a
           (let ((x (car rest))) (loop (cdr rest) body)))))))

(define-syntax for*/fold
  (syntax-rules (in-range)
    ((_ ((a init)) (first (i (in-range 0 n))) body)
     (for/fold ((a init)) (first)
       (for/fold ((a a)) ((i (in-range n))) body)))))

(define-syntax for/list
  (syntax-rules ()
    ((_ (binding) body)
     (reverse (for/fold ((acc '())) (binding) (cons body acc))))))

(define-syntax for/or
  (syntax-rules (in-range)
    ((_ ((i (in-range n))) body) (for/or ((i (in-range 0 n))) body))
    ((_ ((i (in-range start n))) body)
     (let ((limit n))
       (let loop ((i start)) (and (< i limit) (or body (loop (+ i 1)))))))))
