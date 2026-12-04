#lang racket

(require rackunit
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  parse unexpand simplify-LFE unparse-all unparse-LFE current-simplify-profile-stats)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

;; simplify : any/c -> any/c
;;   Return printable simplified IR for comparison with an independent expression.
(define (simplify expression)
  (unparse-all (unparse-LFE (simplify-LFE (parse (unexpand (topexpand (datum->syntax #f expression))))))))

(test-case "wide bitwise subset reproducer preserves every nonconstant operand"
  (define n 8000)
  (check-equal?
   (simplify `(lambda (x) (bitwise-ior ,@(append* (make-list n '(0 (if x 1 2)))))))
   (simplify `(lambda (x) (bitwise-ior ,@(make-list n '(if x 1 2)))))))

(test-case "long left-associative runs keep prefix, interleaved operands and suffix in order"
  (define n 2000)
  (check-equal?
   (simplify `(lambda (x y) (- ,@(make-list n 1) (if x 1 2) (if y 3 4) ,@(make-list n 2) (if x 5 6))))
   (simplify `(lambda (x y) (- ,(- 2 n) (if x 1 2) (if y 3 4) ,(* 2 n) (if x 5 6)))))
  (define original (append* (make-list n '(1 2 (if x 3 4)))))
  (define folded   (append* (make-list n '(3 (if x 3 4)))))
  (check-equal?
   (simplify `(lambda (x) (- (if x 5 6) ,@original)))
   (simplify `(lambda (x) (- (if x 5 6) ,@folded))))
  (check-equal?
   (simplify '(lambda (x y) (/ 100 2 (if x 1 2) 2 3 (if y 3 4) 1)))
   (simplify '(lambda (x y) (/ 50 (if x 1 2) 6 (if y 3 4))))))

(test-case "single-value and numeric proof work grows with nodes, not nesting squared"
  (define (proof-count n)
    (define body (for/fold ([body 0]) ([i (in-range n)]) `(+ 0 (if x 1 ,body))))
    (define stats (make-hasheq (list (cons 'rule-fires (make-hasheq)) (cons 'rule-deltas (make-hasheq)))))
    (define result
      (parameterize ([current-simplify-profile-stats stats]) (simplify `(lambda (x) ,body))))
    (check-false (member '+ (flatten result)))
    (check-equal? (count (lambda (x) (eq? x 'if)) (flatten result)) n)
    (define requests (hash-ref stats 'expression-proof-requests))
    (define computations (hash-ref stats 'expression-proof-computations))
    (check-true (> requests computations))
    ;; An operation bound avoids machine-dependent wall-clock assertions.
    (check-true (< computations (* 20 n)))
    computations)
  (define small (proof-count 200))
  (define large (proof-count 800))
  (printf "expression proof computations: depth 200 ~a; depth 800 ~a\n" small large)
  (check-true (< large (* 5 small))))

(test-case "proof caches are fresh for each pass and retain binding identity"
  (define stx #'(lambda (x) (+ 0 (if x 1 2))))
  (define parsed (parse (unexpand (topexpand stx))))
  (define counts
    (for/list ([i (in-range 2)])
      (define stats (make-hasheq (list (cons 'rule-fires (make-hasheq)) (cons 'rule-deltas (make-hasheq)))))
      (parameterize ([current-simplify-profile-stats stats]) (simplify-LFE parsed))
      (hash-ref stats 'expression-proof-computations)))
  (check-true (positive? (car counts)))
  (check-equal? (first counts) (second counts))
  (define shadowed (simplify '(lambda (x add1) (+ 0 (add1 (if x 1 2))))))
  (define primitive (simplify '(lambda (x) (+ 0 (add1 (if x 1 2))))))
  (check-not-false (member '+ (flatten shadowed)))
  (check-false (member '+ (flatten primitive))))
