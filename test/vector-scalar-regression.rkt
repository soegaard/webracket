#lang racket/base

(require rackunit racket/file racket/list racket/port racket/system racket/runtime-path
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

;; program : exact-positive-integer? -> list?
;;   Exercise repeated and aliased inputs, signed zero, NaN and guard misses.
(define (program w)
  (define getters (take '(u v w h) w))
  ;; components : symbol? symbol? symbol? -> list?
  ;;   Apply the operator to each pair of projections.
  (define (components x y op)
    (for/list ([get getters]) (list op (list get x) (list get y))))
  `(let ()
     (define (coord ,@getters) (vector ,@getters))
     ,@(for/list ([get getters] [i (in-naturals)]) `(define (,get arg) (vector-ref arg ,i)))
     (define (offset a b) (coord ,@(components 'a 'b '-)))
     (define (projection a b) (+ ,@(components 'a 'b '*)))
     (define (distance a b)
       (let* ([tmp (offset a b)] [square (projection tmp tmp)])
         (sqrt square)))
     (define (project a b c)
       (let ([tmp (offset a b)])
         (projection tmp c)))
     (define (retain a b c limit)
       (let ([v (project a b c)])
         (if (>= v limit) limit (vector v v))))
     (define (discard a b c limit)
       (if (< (project a b c) limit) limit #f))
     (define (try a b c)
       (with-handlers ([exn:fail:contract? (lambda (_) 'invalid)]) (project a b c)))
     (define a (vector 3.0 -0.0 0.0 1.0))
     (define b (vector 0.0 4.0 0.0 1.0))
     (define c (vector 1.0 -2.0 1.0 1.0))
     (define zero (vector 0.0 0.0 0.0 0.0))
     (define neg (vector -0.0 -0.0 -0.0 -0.0))
     (define ones (vector 1.0 1.0 1.0 1.0))
     (define t (vector 1 2 3 4))
     (list (distance a b) (project a b c) (project a a a) (project a b a)
           (retain a b c 50.0) (retain a b c -20.0)
           (retain t t t 3.0) (retain a b c 1/2)
           (discard a b c +nan.0) (discard a b c 99.0) (discard t a c 1)
           (try a t c) (try t t t) (try neg zero ones)
           (try (vector #f 0.0 0.0 0.0) a c)
           (try (vector 3.0) b c) (try a (vector 2.0) c) (try a b (vector 1.0))
           (try #f b c) (try a 3 c) (try a b 'bad)
           (eqv? +nan.0 (project (vector +nan.0 0.0 0.0 0.0) b c)))))

(define escapes
 '(let ()
    (define (make a b c) (vector a b c))
    (define (x p) (vector-ref p 0))
    (define (y p) (vector-ref p 1))
    (define (z p) (vector-ref p 2))
    (define (inc a b) (make (+ (x a) (x b)) (+ (y a) (y b)) (+ (z a) (z b))))
    (define (prod a b) (+ (* (x a) (x b)) (* (y a) (y b)) (* (z a) (z b))))
    (define (save a b)
      (let ([t (inc a b)]) (list (prod t t) t)))
    (define (change a b)
      (let ([t (inc a b)]) (vector-set! t 0 99.0) (prod t t)))
    (define (send a b f)
      (let ([t (inc a b)]) (f t) (prod t t)))
    (define (get a b)
      (let ([t (inc a b)]) (lambda () t)))
    (define calls 0)
    (define (observe p) (set! calls (add1 calls)) (vector-set! p 1 7.0))
    (define c (vector 0.0 0.0 0.0))
    (define d (vector 1.0 2.0 3.0))
    (define reader (get c d))
    (list (save c d) (change c d) (send c d observe) calls (eq? (reader) (reader)))))

(define branches
 '(let ()
    (define (point x y z) (vector x y z))
    (define (x p) (vector-ref p 0))
    (define (y p) (vector-ref p 1))
    (define (z p) (vector-ref p 2))
    (define (sub a b) (point (- (x a) (x b)) (- (y a) (y b)) (- (z a) (z b))))
    (define (inner a b) (+ (* (x a) (x b)) (* (y a) (y b)) (* (z a) (z b))))
    (define (root a b c k)
      (let* ([tmp (sub a b)] [v (inner tmp c)] [s (sqrt v)])
        (+ s k)))
    (define (choose a b c k)
      (let* ([tmp (sub a b)] [v (inner tmp c)] [d (- (* v v) (inner tmp tmp))])
        (if (negative? d) +inf.0
            (let* ([u (sqrt d)] [r (+ u k)]) (if (positive? r) r v)))))
    (define a (point 1.0 0.0 0.0))
    (define b (point 0.0 0.0 0.0))
    (define c (point -1.0 0.0 0.0))
    (define d (point 2.0 0.0 0.0))
    (define bad (point 1.0 0.0 +nan.0))
    (list (root a b c 3.0) (root a b a 4.0)
          (choose a b b 1.0) (choose a b a 2.0) (choose a b a -2.0)
          (choose a b d -5.0) (choose a b c 2)
          (eqv? +nan.0 (choose a b bad 1.0)) (eqv? +nan.0 (root a b bad 1.0)))))

(module+ test
  (define root (build-path repo "local"))
  (make-directory* root)
  (define work (make-temporary-file "vector-scalar-~a" 'directory root))
  ;; run : list? boolean? [string?] -> void?
  ;;   Compare observable results with Racket and check for the guarded region.
  (define (run p optimized? [mode "--split-runtime"])
    (define source (build-path work "vectors.rkt"))
    (write-to-file (list 'format "~s" p) source #:exists 'replace)
    (parameterize ([current-directory repo])
      (check-equal?
       (run-webracket-cli-command
        (parse-webracket-cli
         (vector mode "--no-stdlib" "--no-io-format-provider"
                 "--no-expander-read-provider" "--no-expander-read-syntax-provider"
                 "--provider-cache-dir" (path->string (build-path work "providers"))
                 "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
                 "--dest" (path->string work) (path->string source))))
       0))
    (define wat (file->string (build-path work "vectors.wat")))
    (define regions (length (regexp-match* #rx"block [$]sra.slow" wat)))
    (check-equal? regions (if optimized? 2 0))
    (when (equal? p (program 3))
      (check-equal? (length (regexp-match* #rx"[(]func [^ ]+[.]try-f64 " wat))
                    (if optimized? 1 0))
      (when optimized?
        (check-equal? (length (regexp-match* #rx"[(]call [^ ]+[.]try-f64 " wat)) 3)))
    (define out
      (parameterize ([current-directory work])
        (with-output-to-string
          (lambda () (check-true (system* (find-executable-path "node") "vectors.js"))))))
    (check-equal? (read (open-input-string out)) (eval p (make-base-namespace))))
  (dynamic-wind
    void
    (lambda ()
      (for ([n (in-range 2 5)]) (run (program n) #t))
      (run escapes #f)
      (run branches #t)
      (run (program 3) #t "--no-split-runtime")
      (run (program 3) #f "--debug-allocations")
      (run (program 3) #f "--debug-procedures"))
    (lambda () (delete-directory/files work))))
