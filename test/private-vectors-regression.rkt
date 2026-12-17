#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/system
         "../benchmarks/closures/run.rkt")

(define-runtime-path root "..")

;; check-program : path? string? datum? datum? -> string?
;;   Execute the generated program with the ordinary runtime and inspect its workers.
(define (check-program work name source expected)
  (call-with-output-file (build-path work (string-append name ".rkt"))
    (lambda (p) (write source p)))
  (parameterize ([current-directory root]) (compile! work name))
  (define out
    (parameterize ([current-directory work])
      (with-output-to-string
        (lambda () (check-true (system* (find-executable-path "node") (string-append name ".js")))))))
  (check-equal? (read (open-input-string out)) expected name)
  (file->string (build-path work (string-append name ".wat"))))

;; tree-program : datum? datum? -> datum?
;;   Vary the final use independently of the recursive construction.
(define (tree-program project result)
  `(let ()
     (define (grow d)
       (if (zero? d) (vector 7) (vector 1 (grow (sub1 d)))))
     (define (walk v)
       (if (= (vector-length v) 1) (vector-ref v 0)
           (+ 1 (walk ,project))))
     (define (run d)
       (define root (grow d))
       ,result)
     (format "~s" (run 6))))

;; list-program : datum? datum? -> datum?
;;   Check that list demand and payload effects are independent.
(define (list-program seed consumer)
  `(let ()
     (define log (box '()))
     (define (generate n)
       (let loop ([i n] [acc ,seed])
         (if (zero? i) acc
             (let ([v (begin (set-box! log (cons i (unbox log))) (vector i))])
               (cons v (loop (sub1 i) acc))))))
     (define (product n) (vector (generate n)))
     (define (count n)
       (define result (product n))
       ,consumer)
     (format "~s" (list (count 3) (count 0) (vector-ref (product 1) 0) (unbox log)))))

(module+ test
  (define local (build-path root "local"))
  (make-directory* local)
  (define work (make-temporary-file "private-vectors-~a" 'directory local))
  (dynamic-wind
    void
    (lambda ()
      (define counted
        (check-program work "counted"
                       (list-program ''() '(length (vector-ref result 0)))
                       '(3 0 (#(1)) (1 1 2 3))))
      (check-true (regexp-match? #rx"scalar[.]count" counted))
      (define observed
        (check-program work "observed"
                       (list-program ''() '(list (length (vector-ref result 0))
                                                 (vector-ref result 0)))
                       '((3 (#(3) #(2) #(1))) (0 ()) (#(1)) (1 1 2 3))))
      (check-false (regexp-match? #rx"scalar[.]count" observed))
      (define seeded
        (check-program work "seeded"
                       (list-program ''(9) '(length (vector-ref result 0)))
                       '(4 1 (#(1) 9) (1 1 2 3))))
      (check-false (regexp-match? #rx"scalar[.]count" seeded))
      (define filled
        (check-program
         work "filled"
         '(let ()
            (define (fill d node)
              (when (> d 0)
                (vector-set! node 0 (vector #f))
                (fill (sub1 d) (vector-ref node 0)))
              node)
            (define (depth node) (if node (+ 1 (depth (vector-ref node 0))) 0))
            (define (run d) (depth (fill d (vector #f))))
            (format "~s" (run 6)))
         7))
      (check-true (regexp-match? #rx"scalar[.]private" filled))
      (define leaves
        (check-program
         work "leaves"
         '(let ()
            (define (grow x d)
              (if (zero? d) (vector x) (vector 0 (grow x (sub1 d)))))
            (define (walk v)
              (if (= (vector-length v) 1) (vector-ref v 0)
                  (let ([r (walk (vector-ref v 1))]) (cons 0 r))))
            (define (run x d) (walk (grow x d)))
            (define payload (vector 10))
            (format "~s" (list (run #f 1) (eq? payload (cdr (run payload 1))))))
         '((0 . #f) #t)))
      (check-true (regexp-match? #rx"ref.test [(]ref [$]Array[)]" leaves))
      (define end-marker
        (check-program
         work "terminal"
         '(let ()
            (define (grow d)
              (if (zero? d) (vector #f 7) (vector (grow (sub1 d)) 8)))
            (define (depth v) (if v (+ 1 (depth (vector-ref v 0))) 0))
            (define (run d) (depth (grow d)))
            (format "~s" (list (run 0) (run 4))))
         '(1 5)))
      (check-true (regexp-match? #rx"scalar[.]private" end-marker))
      (define child '(vector-ref v 1))
      (define positive (check-program work "chain" (tree-program child '(walk root)) 13))
      (check-true (regexp-match? #rx"scalar[.]private" positive))
      (check-false
       (regexp-match? #rx"scalar[.]private"
                      (check-program work "escape"
                                     (tree-program child '(list (walk root) (vector? root))) '(13 #t))))
      (check-false
       (regexp-match? #rx"scalar[.]private"
                      (check-program work "observe"
                                     (tree-program '(begin (vector-set! v 0 4) (vector-ref v 1))
                                                   '(walk root)) 13))))
    (lambda () (delete-directory/files work))))
