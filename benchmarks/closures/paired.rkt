#lang racket/base

;; Build the same benchmark sources with two WebRacket installations. Each
;; compiler keeps its own provider caches and expansion batch.
(require json racket/file racket/list racket/runtime-path rackunit "run.rkt")

(define-runtime-path repo "../..")
(define initial-count 4)
(define repeat-count 16)
(define threshold 3)

;; build-pairs! : path? path? -> void?
;;   Warm both compilers, alternate order and independently recheck slow builds.
(define (build-pairs! baseline work)
  (define runner (build-path baseline "benchmarks" "closures" "run.rkt"))
  (define old-compile! (dynamic-require runner 'compile!))
  (define old-batch (dynamic-require runner 'call-with-webracket-expansion-batch))
  (define base (build-path work "base"))
  (define final (build-path work "final"))
  (make-directory* work)
  (make-directory base)
  (make-directory final)
  (define jobs (selected-jobs (or (getenv "CLOSURE_CASES") "all")))
  (define cases (for/list ([job jobs]) (prepare! job base #:batches 36)))
  (define names (map (lambda (c) (hash-ref c 'name)) cases))
  (for ([n names])
    (define file (string-append n ".rkt"))
    (copy-file (build-path base file) (build-path final file)))

  ;; measure : (listof string?) natural? -> hash?
  ;;   Keep adjacent builds paired. Rotate workloads without changing the order balance.
  (define (measure group rounds)
    (define rows (make-hash))
    (unless (null? group)
      (for ([i (in-range rounds)])
        (define offset (modulo (* 13 (quotient i 2)) (length group)))
        (for ([n (append (drop group offset) (take group offset))] [index (in-naturals)])
          (define first? (even? (+ index i)))
          (define pair
            (if first?
                (list (old-compile! base n) (compile! final n))
                (reverse (list (compile! final n) (old-compile! base n)))))
          (hash-update! rows (string->symbol n) (lambda (xs) (cons pair xs)) '()))
        (printf "Build round ~a/~a, ~a programs\n" (add1 i) rounds (length group))
        (flush-output)))
    (for/hash ([(key rev) (in-hash rows)]) (values key (reverse rev))))

  ;; middle : (listof real?) -> real?
  ;;   Take the median of an even number of observations.
  (define (middle xs)
    (define sorted (sort xs <))
    (define mid (quotient (length xs) 2))
    (/ (+ (list-ref sorted (sub1 mid)) (list-ref sorted mid)) 2))

  (define-values (initial repeats)
    (old-batch
     (lambda ()
       (call-with-webracket-expansion-batch
        (lambda ()
          (for ([n (remove-duplicates (filter values (list (first names) (findf reader-job? names))))])
            (old-compile! base n)
            (compile! final n))
          (define first-pass (measure names initial-count))
          (define slow
            (for/list ([n names]
                       #:do [(define pairs (hash-ref first-pass (string->symbol n)))]
                       #:when (> (* 100 (middle (map second pairs)))
                                 (* (+ 100 threshold) (middle (map first pairs)))))
              n))
          (values first-pass (measure slow repeat-count)))))))
  (check-equal? (hash-count initial) (length names))
  (call-with-output-file (build-path work "builds.json")
    (lambda (out)
      (write-json (hash 'cases cases 'initial initial 'repeats repeats 'racket (version)
                        'initial_count initial-count 'repeat_count repeat-count 'threshold threshold)
                  out))))

(module+ test
  (when (getenv "WEBRACKET_BASELINE")
    (parameterize ([current-directory repo])
      (define parent (build-path repo "local" "closure-benchmarks"))
      (make-directory* parent)
      (define work (make-temporary-file "paired-~a" 'directory parent))
      (printf "Paired builds in ~a\n" (simplify-path work))
      (flush-output)
      (build-pairs! (path->complete-path (getenv "WEBRACKET_BASELINE")) work))))
