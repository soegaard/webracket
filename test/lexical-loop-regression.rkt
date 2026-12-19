#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require racket/file racket/port racket/runtime-path racket/system rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

(define program
  `(let ()
     (define log '())
     (define (record v) (set! log (cons v log)) v)
     (define (contract thunk)
       (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (thunk)))
     ;; An oversized function keeps its loop separate. The nested function
     ;; still has its own budget and should lower its own loop.
     (define (large x)
       (if x
           (let oversized ([n 2])
             (if (zero? n)
                 (lambda (k) (let small ([i k]) (if (zero? i) 8 (small (sub1 i)))))
                 (oversized (sub1 n))))
           (list ,@(for/list ([i (in-range 1100)]) 'x))))
     (list
      ;; Direct letrec entries. Widen every negative case except narrow so
      ;; the width guard alone cannot hide a missed escape or non-tail use.
      (let ([x (record 2)] [y (record 3)] [z (record 4)] [a (record 5)])
        (list
         (letrec ([spin (lambda (n acc)
                          (if (zero? n) acc (spin (sub1 n) (+ acc x y z a))))])
           (spin (record 20) (record 1)))
         (letrec ([narrow (lambda (n) (if (zero? n) (+ x y z) (narrow (sub1 n))))])
           (narrow 4))
         (letrec ([via-arg (lambda (n f)
                             (if (zero? n) (list (+ x y z a) (procedure? (f)))
                                 (via-arg (sub1 n) f)))])
           (via-arg 3 (lambda () via-arg)))
         (letrec ([pending-add (lambda (n)
                                 (if (zero? n) (+ x y z a) (+ 1 (pending-add (sub1 n)))))])
           (pending-add 5))
         (letrec ([expose (lambda (n)
                            (if (zero? n) (list (+ x y z a) (procedure? expose))
                                (expose (sub1 n))))])
           (expose 2))
         (let ([count 0])
           (letrec ([step (lambda (n)
                            (if (zero? n) count
                                (begin (set! count (+ count x y z a)) (step (sub1 n)))))])
             (step 3)))))
      log
      ((large #t) 3)
      ;; Parallel updates, left-to-right effects and a pending continuation.
      (+ 10 (let swap ([n 3] [a (record 1)] [b (record 2)])
              (if (zero? n) a (swap (sub1 n) (record b) (record a)))))
      log
      (let ([n 100000])
        (let again ()
          (unless (zero? n) (set! n (sub1 n)) (again)))
        n)
      ;; The step procedure differs from the initial procedure.
      (let change ([n 1] [f (lambda (x) (+ x 1))])
        (if (zero? n) (f 10) (change 0 (lambda (x) (* x 2)))))
      ;; Fresh mutable bindings and vector storage for escaping results.
      (let collect ([n 3] [fs '()])
        (if (zero? n)
            (map (lambda (f) (f)) fs)
            (let ([v (vector n)])
              (set! n (sub1 n))
              (collect n (cons (lambda () (list n (vector-ref v 0))) fs)))))
      (let-values ([(x y) (let two ([n 3])
                            (if (zero? n) (values 1 2) (two (sub1 n))))])
        (list x y))
      (let ([x (let single ([n 2]) (if (zero? n) 5 (single (sub1 n))))])
        (add1 x))
      ;; Leave two nested loops in one jump, swapping the enclosing formals.
      (let outer ([n 10001] [x 1] [y 2])
        (if (zero? n) (list x y)
            (let middle ([j 1])
              (if (zero? j)
                  (let inner ([k 1])
                    (if (zero? k) (outer (sub1 n) y x) (inner (sub1 k))))
                  (middle (sub1 j))))))
      (let shadow ([n 3])
        (if (zero? n)
            (let shadow ([m 7]) (if (zero? m) 19 (shadow (sub1 m))))
            (shadow (sub1 n))))
      ;; A pending addition prevents a jump out of the inner loop.
      (let parent ([n 3])
        (if (zero? n) 9
            (+ 1 (let child ([k 2])
                   (if (zero? k) (parent (sub1 n)) (child (sub1 k)))))))
      ;; A value use of the inner binding forces an ordinary function
      ;; boundary, even though its call to the outer binding is in tail position.
      (let rejected ([n 2])
        (if (zero? n) 7
            (let saved ([k 1])
              (if (zero? k) (rejected (sub1 n)) (apply saved '(0))))))
      (contract (lambda () (let bad-step ([n 1]) (if (zero? n) 5 (bad-step (values 0 1))))))
      (contract (lambda () (let bad-init ([n (values)]) (if (zero? n) 5 (bad-init 0)))))
      (contract (lambda () (let bad-arity ([n 1]) (if (zero? n) 5 (bad-arity)))))
      ;; Ordinary closures are required on these paths.
      ((let escape ([n 1]) (if (zero? n) 42 escape)) 0)
      (let pending ([n 5]) (if (zero? n) 1 (* n (pending (sub1 n)))))
      (let boundary ([n 2])
        (if (zero? n) 3 ((lambda () (boundary (sub1 n))))))
      (let marked ([n 2])
        (if (zero? n) 3 (with-handlers ([exn:fail? (lambda (_) 0)]) (marked (sub1 n))))))))

(module+ test
  (make-directory* (build-path repo "local"))
  (define work (make-temporary-file "lexical-loop-~a" 'directory (build-path repo "local")))
  (define source (build-path work "loops.rkt"))
  (define expected (eval program (make-base-namespace)))
  (dynamic-wind
    void
    (lambda ()
      (write-to-file (list 'format "~s" program) source)
      (parameterize ([current-directory repo])
        (check-equal?
         (run-webracket-cli-command
          (parse-webracket-cli
           (vector "--split-runtime" "--no-stdlib" "--no-io-format-provider"
                   "--no-expander-read-provider" "--no-expander-read-syntax-provider"
                   "--provider-cache-dir" (path->string (build-path work "providers"))
                   "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
                   "--dest" (path->string work) (path->string source))))
         0))
      (define wat (file->string (build-path work "loops.wat")))
      (for ([name '(spin step swap again change collect two single small bad-step bad-init outer middle inner shadow child)])
        (check-true (regexp-match? (regexp (format "[(]br [$][$]~a[.]" name)) wat) (symbol->string name)))
      (for ([name '(via-arg narrow pending-add expose escape pending bad-arity boundary marked parent rejected saved oversized)])
        (check-false (regexp-match? (regexp (format "[(]loop [$][$]~a[.]" name)) wat) (symbol->string name)))
      (define output
        (parameterize ([current-directory work])
          (with-output-to-string
            (lambda () (check-true (system* (find-executable-path "node") "loops.js"))))))
      (check-equal? output (format "~s\n" expected)))
    (lambda () (delete-directory/files work))))
