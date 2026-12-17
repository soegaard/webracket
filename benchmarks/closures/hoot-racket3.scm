;; Scheme spellings for the sequence and local macro forms used by racket3.
(define-syntax define-syntax-rule
  (syntax-rules ()
    ((_ (name . args) body)
     (define-syntax name (syntax-rules () ((_ . args) body))))))

(define-syntax for
  (syntax-rules (in-range)
    ((_ ((i (in-range n))) body ...)
     (let ((limit n))
       (do ((i 0 (+ i 1))) ((= i limit)) body ...)))))

(define-syntax for/fold
  (syntax-rules (in-range)
    ((_ ((acc initial)) ((i (in-range n))) body)
     (let ((limit n))
       (do ((i 0 (+ i 1)) (acc initial body)) ((= i limit) acc))))))

(define-syntax for/list
  (syntax-rules (in-range)
    ((_ ((i (in-range start end step))) body ...)
     (let ((limit end))
       (let loop ((i start) (xs '()))
         (if (>= i limit) (reverse xs)
             (loop (+ i step) (cons (let () body ...) xs))))))))
