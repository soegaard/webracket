;; A small relational search in the style of the Racket kanren benchmark.
;; Variables are fresh vectors. Streams are empty, a substitution followed
;; by more answers, or a suspended search. The problem uses finite terms.

;; walk : term substitution -> term
;;   Resolve a variable through the current branch's bindings.
(define (walk term subst)
  (let ((binding (and (vector? term) (assq term subst))))
    (if binding (walk (cdr binding) subst) term)))

;; unify : term term substitution -> (or/c substitution #f)
;;   Extend an immutable substitution or fail this branch.
(define (unify left right subst)
  (let ((a (walk left subst)) (b (walk right subst)))
    (cond ((eqv? a b) subst)
          ((vector? a) (cons (cons a b) subst))
          ((vector? b) (cons (cons b a) subst))
          ((and (pair? a) (pair? b))
           (let ((next (unify (car a) (car b) subst)))
             (and next (unify (cdr a) (cdr b) next))))
          (else #f))))

;; same : term term -> goal
;;   Yield the unique successful unification, if any.
(define (same x y)
  (lambda (s)
    (let ((next (unify x y s)))
      (if next (list next) '()))))

;; interleave : stream stream -> stream
;;   Give the other branch a turn whenever a search suspends.
(define (interleave a b)
  (cond ((null? a) b)
        ((procedure? a) (lambda () (interleave b (a))))
        (else (cons (car a) (interleave (cdr a) b)))))

;; bind-stream : stream goal -> stream
;;   Continue the search for every successful substitution.
(define (bind-stream stream goal)
  (cond ((null? stream) '())
        ((procedure? stream) (lambda () (bind-stream (stream) goal)))
        (else (interleave (goal (car stream)) (bind-stream (cdr stream) goal)))))

;; both : goal goal -> goal
;;   Conjoin two goals.
(define (both a b)
  (lambda (s) (bind-stream (a s) b)))

;; either : goal goal -> goal
;;   Search both alternatives from the same state.
(define (either a b)
  (lambda (s) (interleave (a s) (b s))))

;; fresh : (term -> goal) -> goal
;;   Delay a goal with a new variable for each branch.
(define (fresh f)
  (lambda (s) (lambda () ((f (vector #f)) s))))

;; selecto : term term term -> goal
;;   Relate a list to one selected element and the remaining list.
(define (selecto xs x rest)
  (either (same xs (cons x rest))
          (fresh (lambda (a)
            (fresh (lambda (d)
              (fresh (lambda (tail)
                (both (same xs (cons a d))
                      (both (same rest (cons a tail))
                            (selecto d x tail)))))))))))

;; permuteo : term term -> goal
;;   Relate a ground input list to each permutation.
(define (permuteo xs result)
  (either (both (same xs '()) (same result '()))
          (fresh (lambda (x)
            (fresh (lambda (rest)
              (fresh (lambda (tail)
                (both (selecto xs x rest)
                      (both (same result (cons x tail))
                            (permuteo rest tail)))))))))))

;; digits : term substitution -> integer?
;;   Read a reified permutation as a decimal integer.
(define (digits q s)
  (let loop ((xs (walk q s)) (n 0))
    (if (null? xs) n
        (loop (walk (cdr xs) s) (+ (* 10 n) (walk (car xs) s))))))

;; search-permutations : -> list?
;;   Force the entire answer stream and check every digit.
(define (search-permutations)
  (let ((q (vector #f)))
    (let loop ((stream ((permuteo '(1 2 3 4 5) q) '())) (count 0) (sum 0))
      (cond ((null? stream) (list count sum))
            ((procedure? stream) (loop (stream) count sum))
            (else (loop (cdr stream) (+ count 1) (+ sum (digits q (car stream)))))))))
