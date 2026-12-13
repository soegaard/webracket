;; records : natural? -> list?
;;   Give each key sixteen occurrences with distinct input positions at n=512.
(define (records n)
  (let loop ([left n] [xs '()])
    (if (= left 0)
        xs
        (let ([i (- left 1)])
          (loop i (cons (cons (modulo (* i 13) 32) i) xs))))))

;; merge-sorted : list? list? procedure? -> list?
;;   Prefer the earlier run on ties and share the unconsumed suffix.
(define (merge-sorted a b less?)
  (cond
    [(null? a) b]
    [(null? b) a]
    [(less? (car b) (car a)) (cons (car b) (merge-sorted a (cdr b) less?))]
    [else (cons (car a) (merge-sorted (cdr a) b less?))]))

;; sort-records : list? procedure? -> list?
;;   Consume consecutive runs through a shared cursor as the recursion splits.
(define (sort-records xs less?)
  ;; run : positive-integer? -> list?
  ;;   Sort the next n input records. Consume the left half first.
  (define (run n)
    (if (= n 1)
        (let ([record (car xs)])
          (set! xs (cdr xs))
          (list record))
        (let* ([half (quotient n 2)]
               [left (run half)]
               [right (run (- n half))])
          (merge-sorted left right less?))))
  (if (null? xs) '() (run (length xs))))

;; check-merge : list? -> boolean?
;;   Verify all 512 keys and their stable ordering. 5 inverts 13 modulo 32.
(define (check-merge xs)
  (let check ([sorted (sort-records xs (lambda (a b) (< (car a) (car b))))] [i 0])
    (if (null? sorted)
        (= i 512)
        (let ([key (quotient i 16)] [rank (modulo i 16)])
          (and (= (caar sorted) key)
               (= (cdar sorted) (+ (modulo (* key 5) 32) (* rank 32)))
               (check (cdr sorted) (+ i 1)))))))
