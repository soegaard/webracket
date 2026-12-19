#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require racket/file racket/list racket/string racket/port racket/runtime-path racket/system rackunit
         "../pkgs/webracket-lib/compiler/private/bounded-induction.rkt"
         "../pkgs/webracket-lib/compiler/private/bitwise.rkt"
         "../pkgs/webracket-lib/compiler/private/byte-access.rkt"
         "../pkgs/webracket-lib/compiler/private/fixnum-regions.rkt"
         "../pkgs/webracket-lib/compiler/private/flonum-loop-state.rkt"
         "../pkgs/webracket-lib/compiler/private/grouped-vector-reads.rkt"
         "../pkgs/webracket-lib/compiler/private/numeric-loops.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-debug-allocations? current-debug-procedures?)
         "../pkgs/webracket-lib/compiler/private/unboxed-arithmetic.rkt"
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

(define recursive-flonums
  '(let ()
     (define (tree n)
       (if (< n 2.0) n (+ (tree (- n 1.0)) (tree (- n 2.0)))))
     (define (product n)
       (if (> n 1.0) (* n (product (- n 1.0))) 1.0))
     (define (identity-check x) (eq? x (tree x)))
     (list (tree 12.0) (tree 4.5) (product 5.0) (product +nan.0)
           (identity-check (- 0.75 1.5)) (eqv? -0.0 (tree -0.0))
           (tree 0) (tree 1/2) (tree 4) (product 6)
           (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (tree 'bad)))))

(define arithmetic
  '(let ()
     (define (calc x y) (list (+ x y) (- x y) (* x y)))
     (define (contract? f)
       (with-handlers ([exn:fail:contract? (lambda (_) #t)]) (f) #f))
     (define (special x y)
       (list (eqv? (* x y) -0.0) (eqv? (- x 0.0) -0.0)
             (eqv? (+ x x) -0.0) (eqv? (* 0 y) 0)))
     (define (is-nan x) (not (= x x)))
     (define (nan-results a b)
       (list (is-nan (+ a b)) (is-nan (- a a)) (is-nan (* a 0.0))))
     (list (calc 1.25 -2.0) (calc 1.25 2) (calc -3 0.5)
           (calc 1/2 2.0) (calc 1+2i 2) (calc 536870911 1)
           (special -0.0 3.0) (nan-results +inf.0 -inf.0)
           (contract? (lambda () (+ 0.0 'bad)))
           (contract? (lambda () (* 'bad 0.0)))
           (contract? (lambda () (- 1.0 #f))))))

(define bitwise-integers
  '(let ()
     (define (bits x y)
       (list (bitwise-and x y) (bitwise-ior x y) (bitwise-xor x y)
             (bitwise-not x) (bitwise-not y)))
     (list (bits 0 -1) (bits 85 -43) (bits -7 -12)
           (bits -536870912 536870911)
           (bits -536870913 255) (bits -3 536870912)
           (bits 1099511627776 -1099511627777)
           (apply bitwise-xor '(536870911 -1 255)))))

(define bounded-shifts
  '(let ()
     (define (bits x)
       (list (arithmetic-shift 1 (bitwise-and x 28))
             (arithmetic-shift -1 (bitwise-and 29 x))
             (arithmetic-shift -2 (bitwise-and x 0))))
     (list (map bits '(0 28 29 -1 536870913 -1099511627777))
           (arithmetic-shift (bytes-ref #"\377" 0) 21))))

(define unbounded-shifts
  '(let ()
     (define (bits x)
       (define y (bitwise-and x 7))
       (set! y x)
       (list (arithmetic-shift 1 y)
             (arithmetic-shift 1 (bitwise-and x 29))
             (arithmetic-shift -2 (bitwise-and 29 x))
             (arithmetic-shift 1 (bitwise-and -1 x))))
     (list (map bits '(-3 29 31 32))
           (arithmetic-shift (bytes-ref #"\377" 0) 22))))

(define guarded-bits
  '(let ()
     (define (bits x)
       (list (bitwise-not x) (bitwise-ior -16 x) (bitwise-xor x 536870911)
             (bitwise-and (bytes-ref #"a" 0) x)
             (arithmetic-shift x -1) (arithmetic-shift x -3)
             (arithmetic-shift x -32) (arithmetic-shift x -65)))
     (define history '())
     (define (mark n) (set! history (cons n history)) n)
     (list (map bits '(-1099511627777 -536870913 -536870912 -3 -1 0 1 3
                       536870911 536870912 1099511627777))
           (bitwise-and (bytes-ref #"a" (mark 0)) (mark 7))
           (bitwise-xor (mark 536870912) 1)
           history)))

(define byte-loop
  '(let ()
     (define (clear a mask)
       (let loop ([i 0])
         (if (= i 2)
             (bytes-ref a 1)
             (begin
               (bytes-set! a i (bitwise-and (bytes-ref a i) mask))
               (loop (+ i 1))))))
     (map (lambda (m) (clear (make-bytes 2 255) m))
          '(-1099511627777 -1 0 128 255 256 1099511627777))))

(define many-byte-accesses
  `(let ([a (make-bytes 2 255)])
     (let loop ([i 0])
       (if (= i 2)
           (bytes-ref a 0)
           (begin
             ,@(for/list ([k (in-range 16)])
                 `(bytes-set! a i (bitwise-and (bytes-ref a i) ,(+ 128 k))))
             (loop (+ i 1)))))))

(define integer-shifts
  '(let ()
     (define (shifts x)
       (map (lambda (k) (arithmetic-shift x k))
            '(-536870913 -65 -64 -33 -32 -31 -30 -29 -2 -1 0 1 2 28 29 30 32 64)))
     (map shifts '(-536870913 -536870912 -268435456 -3 -1 0 1 3
                   268435455 268435456 536870911 536870912))))

(define moduli
  '(let ()
     (define (residue n m) (modulo n m))
     (list (residue 13 5) (residue -13 5) (residue 13 -5) (residue -13 -5)
           (residue 0 -7) (residue 12 -3) (residue -12 3)
           (residue -536870912 -1) (residue -536870912 536870911)
           (residue 1 -536870912) (residue 536870911 -536870912)
           (residue 536870912 -7) (residue -1 536870912)
           (residue -13.0 5) (residue 13 -5.0))))

(define vectors
  '(let ()
     (define (access v i)
       (define (checked f)
         (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (f)))
       (list (checked (lambda () (vector-ref v i)))
             (checked (lambda () (void? (vector-set! v i 'changed))))
             (checked (lambda () (vector-ref v i)))))
     (define v (vector 'first 'last))
     (list (access v 0) (access v 1) (access '#(immutable) 0)
           (access v -1) (access v 2) (access v #f) (access v #\a)
           (access v 0.0) (access v 1099511627776) (access v -1099511627776)
           (access v -536870912) (access v 536870911) (access v 1/2)
           (access (vector) 0) (access 'bad 0) (access 'bad #f) v)))

(define integer-loop
  '(let ()
     (define (inspect x y)
       (let loop ([i 0] [acc '()])
         (if (= i 2)
             acc
             (loop (+ i 1)
                   (cons (list (= x y) (< x y) (<= x y) (> x y) (>= x y)
                               (+ x 1) (+ x 2) (+ 1 y))
                         acc)))))
     (list (inspect -536870912 536870911) (inspect 536870911 -536870912)
           (inspect -3 -3) (inspect 536870912 536870911)
           (inspect 1/2 0.5) (inspect -0.0 0) (inspect +nan.0 1))))

(define countdown-loop
  '(let ()
     (define (walk x)
       (let loop ([n x] [remaining 2])
         (cond
           [(zero? n) (list 'end n)]
           [(equal? remaining 2) (loop n 1)]
           [(equal? remaining 0) (list 'cutoff n)]
           [else (loop (- n 1) (sub1 remaining))])))
     (define (attempt x)
       (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (walk x)))
     (list (walk 0) (walk 1) (walk -1)
           (walk -536870912) (walk -536870913) (walk 536870912)
           (walk 0.0) (walk -0.0) (walk 1.0) (walk 2.0) (walk 3/2)
           (attempt #f) (attempt #t) (attempt #\a) (attempt '(a b)))))

(define numeric-loop
  '(let ()
     (define (update v limit)
       (let loop ([i 0])
         (when (< i limit)
           (define x (vector-ref v i))
           (vector-set! v i (- (* x x) (+ x 1.25)))
           (loop (add1 i))))
       v)
     (define (attempt v)
       (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (update v 1)))
     (list (update (vector 1.5 2 3/2 0.0) 4)
           (attempt '#(2)) (attempt (vector)) (attempt (vector 'bad)))))

(define read-effects
  '(let ()
     (define (run v alias change!)
       (let loop ([i 0] [acc '()])
         (if (= i 2)
             acc
             (let* ([a (vector-ref v i)]
                    [b (vector-ref v i)])
               (vector-set! alias i (+ a b))
               (define c (vector-ref v i))
               (change! i)
               (loop (add1 i) (cons (list a b c (vector-ref v i)) acc))))))
     (define v (vector 5 7))
     (run v v (lambda (i) (vector-set! v i 42)))))

(define floating-state
  '(let ()
     (define (count a b)
       (let orbit ([x a] [y b] [i 0])
         (define xx (* x x))
         (define yy (* y y))
         (if (or (= i 12) (> (+ xx yy) 4.0))
             i
             (orbit (+ (- xx yy) a) (+ (* 2.0 (* x y)) b) (+ i 1)))))
     (define (attempt a b)
       (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (count a b)))
     (list (count 0.1 0.4) (count -0.75 0.21) (count 0.5 0.5)
           (count -0.0 0.0) (count +nan.0 1.0) (count +inf.0 -0.0)
           (count 1/2 0.5) (count 0.5 1/2) (count 1 1)
           (attempt 'bad 1.0) (attempt 1.0 'bad))))

(define observable-state
  '(let ()
     (define (previous a)
       (let history ([x a] [i 0])
         (define xx (* x x))
         (if (or (= i 2) (> xx 4.0))
             x
             (history (+ xx 0.25) (+ i 1)))))
     (define (record a)
       (define seen '())
       (let observe ([x a] [i 0])
         (set! seen (cons x seen))
         (if (= i 2) seen (observe (+ (* x x) 0.5) (+ i 1)))))
     (list (previous 3.0) (previous -0.5) (record 1.5))))

(define induction-boundaries
  '(let ()
     (define (negative-count a)
       (let negative ([x a] [i -3])
         (if (< i -1) (negative (+ (* x x) 1.0) (+ i 1)) i)))
     (define (upper-count a)
       (let upper ([x a] [i 536870909])
         (if (>= i 536870911) i (upper (+ (* x x) 1.0) (+ i 1)))))
     (define (zero-count a)
       (let empty ([x a] [i 7])
         (if (= i 7) i (empty (+ (* x x) 1.0) (+ i 1)))))
     (define (count a) (list (negative-count a) (upper-count a) (zero-count a)))
     ;; The equality limit is behind the start. Only the floating-point
     ;; exit stops this loop, after the counter has become a bignum.
     (define (overflow a)
       (let beyond ([x a] [i 536870911])
         (if (or (= i -1) (> x 3.0))
             i
             (beyond (+ (* x x) 1.0) (+ i 1)))))
     (list (count 1.0) (count 1/2) (overflow 2.0))))

(define affine-values
  '(let ()
     (define (sample start)
       (let loop ([i start] [n 2] [acc '()])
         (if (= n 0)
             acc
             (let ([x (+ -0.5 (* i 0.125))]
                   [y (+ -0.0 (* i +inf.0))]
                   [z (+ 2.0 (* i +nan.0))])
               (loop (+ i 1) (sub1 n)
                     (cons (list x (eqv? y -0.0) (= z 2.0)) acc))))))
     (list (sample -1) (sample 0) (sample 0.0) (sample -0.0)
           (sample -536870913) (sample 536870911) (sample 1/2))))

;; affine-calls : flonum? flonum? -> datum?
;;   Exercise both direct entries, mixed calls, skipped columns and checked sums.
(define (affine-calls offset scale)
  `(let ()
     (define (steps p q)
       (let recur ([a p] [b q] [round 0])
         (define aa (* a a))
         (define bb (* b b))
         (if (or (= round 9) (> (+ aa bb) 4.0))
             round
             (recur (+ (- aa bb) p) (+ (* 2.0 (* a b)) q) (+ round 1)))))
     (define (line start stop row seed)
       (let rows ([j row] [t seed])
         (if (= j (+ row 1)) t
             (let ([v (+ -0.125 (* j 0.125))])
               (let cols ([i start] [sum t])
                 (if (= i stop) (rows (+ j 1) sum)
                     (let ([u (+ ,offset (* i ,scale))])
                       (cols (+ i 1) (+ sum (steps u v))))))))))
     (list (line 0 0 1 11) (line 0 1 0 0) (line 0.0 1.0 0 0)
           (line -3 3 1 0) (line -3.0 3 1 0) (line -3 3 1.0 0)
           (line 1/2 7/2 1 0) (line 1/2 7/2 1/2 0)
           (line 536870910 536870914 0 0)
           (line -536870914 -536870910 0 0)
           (line -1 4 0 536870911) (line 0 2 0 1/3)
           (steps 1/2 0.5) (steps +nan.0 0.0))))

(define butterflies
  '(let ()
     (define (step v dst a b c d)
       (define t 0)
       (let loop ([i 0])
         (when (< i 1)
           (vector-set! dst 2 0.0)
           (set! t (- (* a b) (* c d)))
           (vector-set! dst 0 (- (vector-ref v 0) t))
           (vector-set! dst 1 (+ (vector-ref v 0) t))
           (set! t 17)
           (loop (+ i 1))))
       dst)
     (define same (vector 5.0 0 0))
     (list (step same same 1.0 2.0 3.0 4.0)
           (step (vector 0) (vector 0 0 0) -0.0 2.0 0.0 1.0)
           (step (vector 1/2) (vector 0 0 0) 2.0 0.5 0.5 0.25)
           (step (vector 1) (vector 0 0 0) 0 +inf.0 1 1/2)
           (step (vector 0.0) (vector 0 0 0) 1.0000000000000002 0.9999999999999998 1.0 1.0))))

(define products
  '(let ()
     (define (compute a b c d)
       (let loop ([i 0] [acc '()])
         (if (= i 2)
             acc
             (let* ([x (- (* a b) (* c d))]
                    [y (+ (* a d) (* b c))])
               (loop (add1 i) (cons (list x y (eqv? x -0.0) (+ y 0.25)) acc))))))
     (define (attempt a b)
       (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
         (compute a 2.0 b 3.0)))
     (list (compute 1.5 2.0 0.25 4.0) (compute -0.0 1.0 0.0 2.0)
           ;; The first product rounds to 1.0 before subtraction.
           (compute 1.0000000000000002 0.9999999999999998 1.0 1.0)
           (compute 1 2 3.0 4.0) (compute 1.0 2.0 1/2 4)
           (compute 1 2 3 4) (attempt 'bad 3.0) (attempt 1.0 'bad))))

;; raw-products : list? list? -> exact-nonnegative-integer?
;;   Count unboxed products with a chosen intervening statement sequence.
(define (raw-products private between)
  (define wat
    (optimize-numeric-loop
     `(block (local.set $x (struct.new $Flonum (i32.const 0) (f64.const 1.0)))
             (local.set $p (call $*/2 (local.get $x) (local.get $x)))
             ,@between
             (local.set $q (call $*/2 (local.get $x) (local.get $x)))
             (local.set $r (call $-/2 (local.get $p) (local.get $q))))
     (make-hasheq) (lambda () (for/hasheq ([x private]) (values x #t))) gensym))
  (length (regexp-match* #rx"[(]f64[.]mul " (format "~s" wat))))

;; count-reads : datum? ... -> exact-nonnegative-integer?
;;   Exercise the same copy and mutation patterns independently of ANF names.
(define (count-reads . middle)
  (define wat
    (optimize-numeric-loop
     `(block (local.set $x (call $vector-ref (local.get $v) (local.get $i)))
             ,@middle
             (local.set $y (call $vector-ref (local.get $v) (local.get $i))))
     (make-hasheq) make-hasheq gensym))
  (length (regexp-match* #rx"call [$]loop-vector-ref " (format "~s" wat))))

;; check-program : path? string? datum? [boolean?] -> string?
;;   Check Wasm against Racket and return the program WAT for inspection.
(define (check-program work name program [split? #t])
  (define source (build-path work (string-append name ".rkt")))
  (write-to-file (list 'format "~s" program) source)
  (parameterize ([current-directory repo])
    (check-equal?
     (run-webracket-cli-command
      (parse-webracket-cli
       (vector (if split? "--split-runtime" "--no-split-runtime")
               "--no-stdlib" "--no-io-format-provider"
               "--no-expander-read-provider" "--no-expander-read-syntax-provider"
               "--provider-cache-dir" (path->string (build-path work "providers"))
               "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
               "--dest" (path->string work) (path->string source))))
     0))
  (define output
    (parameterize ([current-directory work])
      (with-output-to-string
        (lambda () (check-true (system* (find-executable-path "node") (string-append name ".js")))))))
  (check-equal? output (format "~s\n" (eval program (make-base-namespace))))
  (file->string (build-path work (string-append name ".wat"))))

(module+ test
  (make-directory* (build-path repo "local"))
  (define work (make-temporary-file "numeric-fast-~a" 'directory (build-path repo "local")))
  (dynamic-wind
    void
    (lambda ()
      (test-case "small vector accessors preserve checks, mutation and single evaluation"
        (define program
          '(let ()
             (define (field v) (vector-ref v 2))
             (define (read-field v)
               (with-handlers ([exn:fail:contract? (lambda (_) 'caught)])
                 (list (field v))))
             (define v (vector 0 1 2))
             (define count 0)
             (define (source) (set! count (add1 count)) v)
             (list (read-field v) (begin (vector-set! v 2 'changed) (read-field v))
                   (read-field '#(0 1 ok)) (read-field '#(0 1)) (read-field 4)
                   (field (source)) count)))
        (define wat (check-program work "guarded-vector-accessor" program))
        (check-regexp-match #rx"block [$]projection[.]read" wat))
      (test-case "ascending copies and descending results preserve partial writes and empty exits"
        (define program
          '(let ()
             (define (copy-range src dst lo hi)
               (do ([i lo (+ i 1)]) ((= i hi) i)
                 (vector-set! dst i (vector-ref src i))))
             (define (backward v n)
               (define out (make-vector n))
               (do ([i (- n 1) (- i 1)]) ((< i 0) out)
                 (vector-set! out i (vector-ref v i))))
             (define (try a b start end)
               (list (with-handlers ([exn:fail:contract? (lambda (_) 'caught)])
                       (copy-range a b start end))
                     b))
             (define v (vector 1 2 3))
             (list (try v v 1 3) (try '#(1 2) (vector 0 0) 0 2)
                   (try '#(1 2) (vector 0 0 0) 0 3) (try v (vector 0) 0 2)
                   (try v '#(0 1 2) 1 2) (try #f #f 4 4)
                   (try v (vector 0 0) 1 0) (try v (vector 0) -1 1)
                   (try v (vector 0) 0 1.0) (try v (vector 0) 0.0 1)
                   (backward v 3) (backward #f 0))))
        (define wat (check-program work "range-copies" program))
        (check-regexp-match #rx"loop [$]range[.]up" wat)
        (check-regexp-match #rx"loop [$]range[.]down" wat))
      (test-case "range copies preserve unboxed products on the fast and fallback paths"
        (define program
          '(let ()
             (define (update! dst src factor)
               (do ([i 0 (+ i 1)]) ((= i 3) dst)
                 (vector-set! dst i (- (vector-ref dst i) (* factor (vector-ref src i))))))
             (define same (vector 3.0 2.0 1.0))
             (list (update! same same 0.5)
                   (update! (vector 1 2 3) '#(4 5 6) 2))))
        (define wat (check-program work "range-products" program))
        (check-regexp-match #rx"loop [$]range[.]up" wat)
        (check-equal? (length (regexp-match* #rx"call [$]chain-mul" wat)) 2))
      (test-case "descending vector passes guard both arrays and preserve effects on fallback"
        (define program
          '(let ()
             (define (accumulate src dst start)
               (do ([i start (- i 1)])
                   ((< i 0))
                 (vector-set! dst i (+ (vector-ref src i) (vector-ref dst i))))
               dst)
             (define (try src dst start)
               (with-handlers ([exn:fail:contract? (lambda (_) (list 'caught dst))])
                 (accumulate src dst start)))
             (define same (vector 1 2 3))
             (list (try '#(1 2 3) (vector 5 6 7) 2)
                   (try same same 2)
                   (try '#(536870911) (vector 1) 0)
                   (try #f #f -1)
                   (try '#(3) (vector 5 6) 1)
                   (try '#(3 4) (vector 5) 1)
                   (try '#(3) '#(5) 0)
                   (try '#(3) (vector 5) 0.0)
                   (try '#(1 bad 3) (vector 5 6 7) 2))))
        (define wat (check-program work "descending-arrays" program))
        (check-regexp-match #rx"loop [$]range[.]down" wat)
        (check-regexp-match #rx"call [$]loop-vector-set!" wat))
      (test-case "a private accumulator materializes even when its loop runs zero times"
        (define program
          '(let ()
             (define (dot xs ys) (reduce (vector-length xs) xs ys))
             (define (reduce n xs ys)
               (let loop ([i 0] [s -0.0])
                 (if (= i n) s
                     (loop (+ i 1) (+ s (* (vector-ref xs i) (vector-ref ys i)))))))
             (list (dot (vector) (vector))
                   (dot (vector -0.0) (vector 1.0))
                   (dot (vector 3.0 -2.0 0 1.5) (vector 2.0 0.5 +nan.0 1.25))
                   (dot (vector +inf.0) (vector 0.0))
                   (dot (vector 3.0 1/2 4.0 1+2i -2.0) (vector 2.0 0.25 -1.0 4 3.0)))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "raw" "raw-core") program split?))
          (check-true (string-contains? wat "$carry.slow"))))
      (test-case "a hoisted vector length between initialization and the loop uses the original path"
        (define program
          '(let ()
             (define (dot xs ys)
               (let loop ([i 0] [s -0.0])
                 (if (= i (vector-length xs)) s
                     (loop (+ i 1) (+ s (* (vector-ref xs i) (vector-ref ys i)))))))
             (list (dot (vector) (vector))
                   (dot (vector -0.0) (vector 1.0))
                   (dot (vector 3.0 -2.0 0 1.5) (vector 2.0 0.5 +nan.0 1.25))
                   (dot (vector +inf.0) (vector 0.0))
                   (dot (vector 3.0 1/2 4.0 1+2i -2.0) (vector 2.0 0.25 -1.0 4 3.0)))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "hoist" "hoist-core") program split?))
          (check-true (string-contains? wat "$product.slow"))))
      (test-case "two accumulators fall back independently without replaying callbacks"
        (define program
          '(let ()
             (define (work xs ys)
               (define calls 0)
               (define (read k)
                 (set! calls (+ calls 1))
                 (vector-ref xs k))
               (define (run f)
                 (let loop ([i 0] [a 0.0] [b 1.0])
                   (if (= i (vector-length ys)) (list a b calls)
                       (let ([x (f i)] [y (vector-ref ys i)])
                         (loop (+ i 1) (+ a (* x y)) (- (* y y) b))))))
               (run read))
             (list (work (vector 2.0 1/2 4.0) (vector 2.0 0.25 -1.0))
                   (work (vector 3.0 -2 1.0) (vector 3.0 0 5.0)))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "two" "two-core") program split?))
          (check-true (>= (length (regexp-match* #rx"[(]block [$]carry[.]slow" wat)) 2))))
      (test-case "a boxed sum can reenter a flonum update only after all guards succeed"
        (define program
          '(let ()
             (define (reduce n xs ys)
               (let loop ([i 0] [s -0.0])
                 (if (= i n) s
                     (loop (+ i 1) (+ s (* (vector-ref xs i) (vector-ref ys i)))))))
             (define ys (vector 1.0 2.0 3.0 4.0 5.0))
             (list (reduce 5 (vector 0 1.0 1/2 4.0 5.0) ys)
                   (reduce 5 (vector 1.0 1+2i 2.0 4.0 5.0) ys)
                   (reduce 5 (vector 1.0 2.0 0 1/2 1.0) ys)
                   (reduce 1 (vector 0) ys))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "resume" "resume-core") program split?))
          ;; The recovery store extracts a payload directly into the raw sum.
          (check-true (regexp-match? #rx"[(]local.set [$]carry[.][^ ]+ [(]struct.get [$]Flonum " wat))))
      (test-case "an extra use of a running sum defeats carrying it raw"
        (define program
          '(let ()
             (define seen (make-vector 3))
             (define (loop-sums xs)
               (let loop ([i 0] [s 2.0])
                 (if (= i 3) s
                     (let ([x (vector-ref xs i)])
                       (vector-set! seen i s)
                       (loop (+ i 1) (+ s (* x x)))))))
             (list (loop-sums (vector 1.0 2.0 3.0)) seen)))
        (define wat (check-program work "published" program))
        (check-false (string-contains? wat "$carry.slow")))
      (test-case "single-use intermediates retain exact zero, fallback and operand order"
        (define program
          '(let ()
             (define (weight i j)
               (define s (+ i j))
               (/ 3.75 (+ (* -0.5 s (+ s 1)) i 7)))
             (define (one x) (list (weight x 0) (weight 0 x) (weight x 1)))
             (map one '(0 1 -1 -2 5 -536870912 536870911 -536870913 536870912
                          1/2 -5/3 -0.0 0.0 1.25 +nan.0 +inf.0 -inf.0))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "chain" "chain-core") program split?))
          (check-true (string-contains? wat "$mixed.slow"))))
      (test-case "literal product workers reuse an existing checked increment"
        (define program
          '(let ()
             (define (scale x)
               (define next (+ x 1))
               (* 0.5 next))
             (define (try x)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (scale x)))
             (define (collect xs n)
               (let loop ([i 0] [out '()])
                 (if (= i n) out
                     (loop (+ i 1) (cons (try (vector-ref xs i)) out)))))
             (define xs (vector -536870912 -1 536870910 536870911 536870912 1/2 -1.5 #f 'bad))
             (collect xs (vector-length xs))))
        (define wat (check-program work "shared-increment" program))
        (check-equal? (length (regexp-match* #rx"[(]func [$]loop-fx-inc " wat)) 1)
        (check-equal? (length (regexp-match* #rx"[(]call [$]loop-fx-inc " wat)) 2))
      (test-case "standalone unit steps check endpoints and evaluate nested operands once"
        (define program
          '(let ()
             (define seen '())
             (define (record x) (set! seen (cons x seen)) x)
             (define (down x) (- x 1))
             (define (up x) (+ x 1))
             (define (both x) (- (+ (record x) 1) 1))
             (define xs '(-536870913 -536870912 0 536870911 536870912 -1/2 0.25 1+2i))
             (list (map down xs) (map up xs) (map both xs) seen)))
        (define wat (check-program work "unit-steps" program))
        (for ([suffix '("inc" "dec")])
          (define helper (string-append "[$]loop-fx-" suffix " "))
          (check-equal? (length (regexp-match* (regexp (string-append "func " helper)) wat)) 1)
          (check-regexp-match (regexp (string-append "return_call " helper)) wat)))
      (test-case "single local steps inline independently and preserve generic fallbacks"
        (define program
          '(let ()
             (define (steps x y) (list (+ x 1) (- y 1)))
             (define (try x y)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (steps x y)))
             (list (map (lambda (x) (steps x x))
                        '(-536870913 -536870912 -536870911 0 536870910 536870911
                          536870912 1/2 -1.5 1+2i))
                   (try #f 0) (try 0 #f) (try 'bad 0) (try 0 'bad))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "inline-steps" "inline-steps-core") program split?))
          (check-false (regexp-match? #rx"[$]loop-fx-(inc|dec) " wat))
          (check-regexp-match #rx"[(]br [$]done [(]ref.i31 [(]i32.add [(]i31.get_s " wat)
          (check-regexp-match #rx"[(]br [$]done [(]ref.i31 [(]i32.sub [(]i31.get_s " wat)))
      (test-case "late unit steps share across workers and retain existing helpers and tail calls"
        (define one '(ref.i31 (i32.const 2)))
        (define add `(call $+/2 (local.get $x) ,one))
        (define sub `(call $-/2 (local.get $x) ,one))
        ;; lower : list? [hash?] -> list?
        ;;   Run discovery before testing the surviving step calls.
        (define (lower forms [used (make-hasheq)])
          (specialize-late-arithmetic (specialize-recursive-arithmetic forms used) used))
        (define existing (make-hasheq))
        (hash-set! existing '$loop-fx-dec #t)
        (check-equal? (lower `((func $f ,sub)) existing)
                      '((func $f (call $loop-fx-dec (local.get $x)))))
        (define shared
          (lower `((func $f ,add) (func $g (return_call $+/2 (local.get $y) ,one)))))
        (check-equal? (map cadr shared) '($loop-fx-inc $f $g))
        (check-equal? (cdr shared) '((func $f (call $loop-fx-inc (local.get $x)))
                                     (func $g (return_call $loop-fx-inc (local.get $y)))))
        (define tail (lower `((func $f (return_call $-/2 (local.get $x) ,one)))))
        (check-equal? (map cadr tail) '($loop-fx-dec $f))
        (check-equal? (last tail) '(func $f (return_call $loop-fx-dec (local.get $x)))))
      (test-case "late steps respect instrumentation and visit only surviving calls"
        (define used (make-hasheq))
        (define step '(return_call $-/2 (call $+/2 (call $read) (ref.i31 (i32.const 2)))
                                   (ref.i31 (i32.const 2))))
        (define forms `((func $f ,step)))
        (for ([debug? (list current-debug-allocations? current-debug-procedures?)])
          (parameterize ([debug? #t])
            (specialize-recursive-arithmetic forms used)
            (check-equal? (specialize-late-arithmetic forms used) forms)))
        (specialize-recursive-arithmetic forms used)
        (define gone '((func $f (call $read))))
        (check-equal? (specialize-late-arithmetic gone used) gone)
        (define out (specialize-late-arithmetic forms used))
        (check-equal? (map cadr out) '($loop-fx-inc $loop-fx-dec $f))
        (check-equal? (last out) '(func $f (return_call $loop-fx-dec (call $loop-fx-inc (call $read))))))
      (test-case "checked binary sums and differences preserve order and both range limits"
        (define program
          '(let ()
             (define seen '())
             (define (record x) (set! seen (cons x seen)) x)
             (define (calc x y)
               (list (+ x 1) (+ x y) (- x y) (- (record x) (record y))))
             (list (calc -536870912 1) (calc 536870911 1) (calc 536870911 -536870912)
                   (calc -536870912 536870911) (calc 1/2 4) (calc 1+2i 2.0)
                   (calc -0.0 0) (calc 536870912 1) seen)))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "binary-steps" "binary-steps-core") program split?))
          (for ([op '("add" "sub")])
            (check-regexp-match (regexp (string-append "call [$]loop-fx-" op " ")) wat))))
      (test-case "multiple-result stores can take their operands from the stack"
        (define forms
          '((func $f (call $values) (local.set $y) (local.set $x)
                  (return_call $+/2 (local.get $x) (ref.i31 (i32.const 4))))))
        (define used (make-hasheq))
        (define fs (specialize-recursive-arithmetic forms used))
        (check-equal? (last (specialize-late-arithmetic fs used))
                      '(func $f (call $values) (local.set $y) (local.set $x)
                             (return_call $loop-fx-add (local.get $x) (ref.i31 (i32.const 4))))))
      (test-case "an integer consumer selects its own sum inside a mixed worker"
        (define used (make-hasheq))
        (define x '(local.get $x))
        (define y '(local.get $y))
        (define init '(local.set $z (struct.new $Flonum (i32.const 0) (f64.const 0.5))))
        (define step '(call $loop-fx-inc (local.get $s)))
        (define mixed `(call $+/2 (local.get $z) ,x))
        (define tail `(return_call $-/2 (local.get $s) ,x))
        (define forms `((func $f ,init (local.set $s (call $+/2 ,x ,y)) ,step ,mixed ,tail)))
        (define fs (specialize-recursive-arithmetic forms used))
        (define out (specialize-late-arithmetic fs used))
        (check-equal? (map cadr out) '($loop-fx-add $loop-fx-sub $f))
        (check-equal? (last out)
                      `(func $f ,init (local.set $s (call $loop-fx-add ,x ,y)) ,step ,mixed
                             (return_call $loop-fx-sub (local.get $s) ,x))))
      (test-case "guarded product terms preserve signed bounds, overflow and mixed operands"
        (define program
          '(let ()
             (define seen '())
             (define (record x) (set! seen (cons x seen)) x)
             (define (term x y z)
               (define a (record x))
               (define b (record y))
               (define p (* a b))
               (list (+ z 1) (+ p z) p))
             (list (term 268435456 -2 0) (term -536870912 1 1)
                   (term 536870911 1 0) (term -536870912 -1 4)
                   (term 268435456 2 0) (term -536870912 2 1)
                   (term 536870911 536870911 4) (term -536870912 -536870912 1)
                   (term -7 0 1) (term 0 +inf.0 0) (term -0.0 1 0)
                   (term 2 1/2 4) (term 3 1+2i 2) seen)))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "terms" "terms-core") program split?))
          (check-equal? (length (regexp-match* #rx"[(]func [$]loop-fx-mul " wat)) 1)
          (check-regexp-match #rx"[(]call [$]loop-fx-mul " wat)))
      (test-case "a product used as an index evaluates its arguments once in order"
        (define used (make-hasheq))
        (define read '(return_call $vector-ref (local.get $v) (local.get $i)))
        (define forms `((func $f (local.set $i (call $*/2 (call $left) (call $right))) ,read)))
        (define out (specialize-late-arithmetic (specialize-recursive-arithmetic forms used) used))
        (check-equal? (map cadr out) '($loop-fx-mul $f))
        (check-equal? (last out)
                      `(func $f (local.set $i (call $loop-fx-mul (call $left) (call $right))) ,read)))
      (test-case "a product used only by a unit step stays generic"
        (define product '(local.set $p (call $*/2 (ref.i31 (i32.const 6)) (local.get $x))))
        (define step '(return_call $+/2 (local.get $p) (ref.i31 (i32.const 2))))
        (define used (make-hasheq))
        (define forms `((func $f ,product ,step)))
        (define out (specialize-late-arithmetic (specialize-recursive-arithmetic forms used) used))
        (check-equal? (map cadr out) '($loop-fx-inc $f))
        (check-equal? (last out) `(func $f ,product (return_call $loop-fx-inc (local.get $p)))))
      (test-case "late increments preserve tail calls and protected fallback trees"
        (define one '(ref.i31 (i32.const 2)))
        (define x '(local.get $x))
        (define add `(call $+/2 ,x ,one))
        (define tail `(return_call $+/2 ,x ,one))
        (define protected (list 'call '$+/2 x one))
        (define other '(call $+/2 (local.get $a) (local.get $b)))
        (define body `((func $f ,add ,protected ,other ,tail) (func $g ,add)))
        (define used (make-hasheq))
        (hash-set! used 'late-arithmetic (hasheq '$f 'binary))
        (hash-set! used 'numeric-fallbacks (hasheq protected #t))
        (define fresh (specialize-late-arithmetic body used))
        (check-equal? (map cadr fresh) '($loop-fx-inc $f $g))
        (check-false (hash-has-key? used '$loop-fx-inc))
        (hash-set! used '$loop-fx-inc #t)
        (check-equal? (specialize-late-arithmetic body used)
                      `((func $f (call $loop-fx-inc ,x) ,protected ,other
                               (return_call $loop-fx-inc ,x))
                        (func $g ,add))))
      (test-case "uniform fixnum literals keep reference parameters and all numeric fallbacks"
        (define program
          '(let ()
             (define (product x)
               (let loop ([i 0] [a x])
                 (if (= i 1) a
                     (let ([p (* a -3)]) (loop (+ i 1) (list (+ p 2) p))))))
             (define (difference x)
               (let loop ([i 1] [a x])
                 (if (= i 0) a (loop (- i 1) (- 4 a)))))
             (define (compare x)
               (let loop ([i 0] [a x])
                 (if (= i 1) a
                     (loop (+ i 1) (list (= a 0) (< a 1) (>= a -3) (> a -1) (<= a 3))))))
             (define seen 0)
             (define (bad f x)
               (with-handlers ([exn:fail:contract? (lambda (_) 'caught)])
                 (f (begin (set! seen (add1 seen)) x))))
             (list (map (lambda (x) (list (product x) (difference x) (compare x)))
                        '(-536870912 536870911 -536870913 536870912 -2 0 3 1/2 -1.5 3.0))
                   (bad product #f) (bad difference #\a) (bad compare 'bad) seen
                   (compare +nan.0) (compare +inf.0) (eqv? -0.0 (cadr (product 0.0))))))
        (define wat (check-program work "uniform-fixnums" program))
        (for ([name '(mul eq lt ge gt le)])
          (define start (format "(func $loop-fx-~a (param $x (ref eq)) (param $y (ref eq))" name))
          (check-true (string-contains? wat start) start)
          (define helper (car (string-split (cadr (string-split wat start)) "(func ")))
          (check-equal? (length (regexp-match* #rx"ref.test \\(ref i31\\)" helper)) 1)
          (check-true (string-contains? helper "(ref.test (ref i31) (local.get $x))"))))
      (test-case "uniform fixnum proofs intersect direct, tail, initializer and fallback calls"
        (define helpers (numeric-loop-helpers (hasheq '$loop-fx-sub #t)))
        (define x '(local.get $x))
        (define y '(local.get $y))
        (define left  `(call $loop-fx-sub (ref.i31 (i32.const 0)) ,x))
        (define right `(return_call $loop-fx-sub ,x (ref.i31 (i32.const -6))))
        (define dynamic `(call $loop-fx-sub ,x ,y))
        (define forms (append helpers `((func $worker (block) ,left))))
        ;; lower : [list?] [list?] [list?] -> list?
        ;;   Keep helper definitions separate from module and entry uses.
        (define (lower [ds forms] [ms '()] [entry '()])
          (specialize-uniform-fixnums ds ms entry))
        (define result
          (lower forms (list `(call $loop-fx-sub (ref.i31 (i32.const -1073741824)) ,y))
                 (list `(return_call $loop-fx-sub (ref.i31 (i32.const 1073741822)) ,x))))
        (check-equal? (map cadr result) (map cadr forms))
        (check-eq? (cadr result) (cadr forms))
        (define body (format "~s" (car result)))
        (check-false (string-contains? body "(ref.test (ref i31) (local.get $x))"))
        (check-true (string-contains? body "(ref.test (ref i31) (local.get $y))"))
        (check-true (string-contains? body "(return_call $-/2 (local.get $x) (local.get $y))"))
        (define both '(call $loop-fx-sub (ref.i31 (i32.const 0)) (ref.i31 (i32.const 2))))
        (define right-only (format "~s" (car (lower helpers (list both) (list right)))))
        (check-true (string-contains? right-only "(ref.test (ref i31) (local.get $x))"))
        (check-false (string-contains? right-only "(ref.test (ref i31) (local.get $y))"))
        (check-equal? (lower forms (list right)) forms)
        (check-equal? (lower forms '() (list dynamic)) forms)
        (check-equal? (lower forms '() '((ref.func $loop-fx-sub))) forms)
        (check-equal? (lower forms '() '((call $loop-fx-sub))) forms)
        (check-equal? (lower forms `((block $fx.done ,dynamic))) forms)
        (check-equal? (lower helpers `((block $fx.done ,left))) helpers)
        (check-equal? (lower helpers) helpers)
        (for ([tag '(1 -1 1073741824 -1073741826 2.0)])
          (check-equal? (lower forms `((call $loop-fx-sub (ref.i31 (i32.const ,tag)) ,y))) forms))
        (for ([debug (list current-debug-allocations? current-debug-procedures?)])
          (parameterize ([debug #t]) (check-equal? (lower) forms))))
      (test-case "checked fixnum regions retain overflow, numeric fallback and effect order"
        (define program
          '(let ()
             (define (product x z)
               (let loop ([i 1] [a x])
                 (if (= i 0) a (loop (- i 1) (+ (* a 2) z)))))
             (define (sum x z)
               (let loop ([i 1] [a x])
                 (if (= i 0) a (loop (- i 1) (+ a 3 z)))))
             (define (difference x y)
               (let loop ([i 1] [a x])
                 (if (= i 0) a (loop (- i 1) (- a (* y 3))))))
             (define seen 0)
             (define (effect x)
               (let loop ([i 1] [a x])
                 (if (= i 0) a (loop (- i 1) (+ (* a 2) (begin (set! seen (+ 1 seen)) 1))))))
             (list (product 13 -6) (product 268435456 -1) (product -268435456 -1)
                   (product -536870912 536870912) (product 536870911 1)
                   (sum 536870911 -3) (sum -536870912 -4) (sum 536870911 1)
                   (difference -536870912 1) (difference 536870911 -1)
                   (difference 536870911 268435456)
                   (product 1/2 3) (product 0.25 1) (sum 0.25 1)
                   (effect 0.25) (effect 268435456) seen)))
        (define wat (check-program work "fixnum-regions" program))
        (check-equal? (length (regexp-match* #rx"block [$]fx.done " wat)) 3))
      (test-case "fixnum regions require adjacent private stores and retain tail fallbacks"
        (define product '(call $loop-fx-mul (local.get $x) (ref.i31 (i32.const 6))))
        (define tail '(return_call $loop-fx-add (local.get $t) (local.get $x)))
        ;; lower : datum? [hash?] -> string?
        ;;   Run discovery and late lowering with optional protected subtrees.
        (define (lower body [protected (hasheq)])
          (define used (make-hasheq))
          (hash-set! used 'numeric-fallbacks protected)
          (define fs (specialize-recursive-arithmetic `((func $f (result (ref eq)) ,body)) used))
          (format "~s" (last (specialize-late-arithmetic fs used))))
        ;; store : datum? -> datum?
        ;;   Put the product immediately before its possible consumer.
        (define (store rest)
          `(block (result (ref eq)) (block (local.set $t ,product)) ,rest))
        (define out (lower (store tail)))
        (check-equal? (length (regexp-match* #rx"ref.test" out)) 1)
        (for ([text '("$fx.done" "i64.ge_u" "i32.ne" "(return (ref.i31" "return_call $loop-fx-add")])
          (check-true (string-contains? out text)))
        (for ([other (list '(return_call $loop-fx-add (local.get $t) (local.get $t))
                           '(return_call $loop-fx-add (local.get $t) (call $read))
                           `(block (result (ref eq)) (call $tick) ,tail)
                           `(block (result (ref eq)) (block (local.set $t (local.get $x))) ,tail)
                           `(block (result (ref eq)) (block (local.set $t)) ,tail))])
          (check-false (string-contains? (lower (store other)) "$fx.done")))
        (for ([protected (list product tail)])
          (check-false (string-contains? (lower (store tail) (hasheq protected #t)) "$fx.done")))
        (for ([debug? (list current-debug-allocations? current-debug-procedures?)])
          (parameterize ([debug? #t])
            (check-false (string-contains? (lower (store tail)) "$fx.done")))))
      (test-case "fixnum regions accept only known capture loads and bounded chains"
        ;; lower : datum? [list?] -> string?
        ;;   Feed already lowered arithmetic to the region pass.
        (define (lower expr [locals null])
          (format "~s" (fuse-fixnum-regions `(func $f (result (ref eq)) ,@locals ,expr) (hasheq))))
        ;; chain : datum? integer? -> datum?
        ;;   Form a left-associated chain with a known fixnum operand.
        (define (chain x n)
          (for/fold ([v x]) ([_ (in-range n)]) `(call $loop-fx-add ,v (ref.i31 (i32.const 4)))))
        (for ([leaf '((array.get $Free (local.get $free) (i32.const 0))
                      (struct.get $Closure2 $free1 (ref.cast (ref $Closure2) (local.get $clos))))])
          (check-true (string-contains? (lower (chain leaf 2)) "$fx.done")))
        (for ([leaf '((ref.i31 (i32.const 79))
                      (array.get $Free (local.get $free) (local.get $i))
                      (struct.get $Closure1 $free0 (ref.cast (ref $Closure2) (local.get $clos))))])
          (check-false (string-contains? (lower (chain leaf 2)) "$fx.done")))
        (define x '(local.get $x))
        (check-false (string-contains? (lower (chain x 2) '((local $fx.i32.0 i32))) "$fx.done"))
        (check-equal? (length (regexp-match* #rx"i32.ne" (lower (chain x 50)))) 10))
      (test-case "fixnum fusion needs two saved validations and evidence of integer use"
        ;; lower : datum? -> string?
        ;;   Check the policy after helper selection.
        (define (lower body)
          (format "~s" (fuse-fixnum-regions `(func $f (result (ref eq)) ,body) (hasheq))))
        (define x '(local.get $x))
        (define y '(local.get $y))
        (define product `(call $loop-fx-mul ,x ,y))
        (define sum `(call $loop-fx-add (call $loop-fx-add (ref.i31 (i32.const 0)) ,x) ,y))
        (define chain `(call $loop-fx-add ,product ,x))
        ;; Each independent condition must hold, even for nested calls.
        (for ([body (list sum chain `(call $loop-fx-inc ,product)
                          `(call $loop-fx-add ,x (ref.i31 (i32.const 6))))])
          (check-false (string-contains? (lower body) "$fx.done")))
        (define early `(return_call $loop-fx-add ,x (ref.i31 (i32.const 6))))
        (check-false (string-contains? (lower `(call $loop-fx-sub ,early ,x)) "$fx.done"))
        (for ([op '($modulo $quotient $remainder)])
          (define tail `(return_call ,op (local.get $t) (ref.i31 (i32.const 10))))
          ;; store : datum? -> datum?
          ;;   Place the result immediately before its integer consumer.
          (define (store expr) `(block (result (ref eq)) (block (local.set $t ,expr)) ,tail))
          (check-true (string-contains? (lower (store chain)) "$fx.done"))
          (check-false (string-contains? (lower (store `(call $loop-fx-inc ,product))) "$fx.done")))
        (check-true (string-contains? (lower `(call $loop-fx-sub ,product (ref.i31 (i32.const 6))))
                                      "$fx.done")))
      (test-case "fixnum code growth is bounded per function, including nested operations"
        ;; repeat : integer? -> string?
        ;;   Give one worker six independent regions of the same size.
        (define (repeat size)
          (define chain
            (for/fold ([v '(ref.i31 (i32.const 6))]) ([i (in-range size)])
              `(call $loop-fx-add ,v (local.get ,(string->symbol (format "$x~a" i))))))
          (define body (append (make-list 5 `(drop ,chain)) (list chain)))
          (format "~s" (fuse-fixnum-regions `(func $f (result (ref eq)) ,@body) (hasheq))))
        (check-equal? (length (regexp-match* #rx"block [$]fx.done" (repeat 2))) 4)
        (define large (repeat 10))
        (define checks (length (regexp-match* #rx"i32.ne" large)))
        (check-true (<= 10 checks 15))
        (check-equal? (length (regexp-match* #rx"call [$]loop-fx-add " large)) 60))
      (test-case "mixed arithmetic requires private temporaries and pure adjacent consumers"
        (define product '(call $*/2 (local.get $x) (struct.new $Flonum (i32.const 0) (f64.const -0.5))))
        ;; lower : datum? -> datum?
        ;;   Exercise both discovery and late specialization.
        (define (lower body)
          (define used (make-hasheq))
          (define fs (specialize-recursive-arithmetic `((func $f (result (ref eq)) ,body)) used))
          (format "~s" (last (specialize-late-arithmetic fs used))))
        ;; sample : datum? -> datum?
        ;;   Put one literal product before the given consumer.
        (define (sample tail)
          `(block (result (ref eq)) (block (local.set $t ,product)) ,tail))
        (define tail '(return_call $-/2 (local.get $x) (local.get $t)))
        (check-true (string-contains? (lower (sample tail)) "f64.sub"))
        (for ([other (list '(return_call $+/2 (local.get $t) (local.get $t))
                           '(return_call $+/2 (local.get $t) (call $read))
                           '(return_call $+/2 (local.get $x) (local.get $y))
                           `(block (result (ref eq)) (call $tick) ,tail))])
          (check-false (string-contains? (lower (sample other)) "$mixed.slow")))
        (for ([debug? (list current-debug-allocations? current-debug-procedures?)])
          (parameterize ([debug? #t])
            (check-false (string-contains? (lower (sample tail)) "$mixed.slow")))))
      (test-case "products round before summing and effects run once even on guard misses"
        (define program
          '(let ()
             (define (run f xs)
               (define calls 0)
               (define (read k)
                 (set! calls (+ calls 1))
                 (f k))
               (define result
                 (let next ([i 0] [sum -1.0])
                   (if (= i (vector-length xs)) sum
                       (next (+ i 1) (+ sum (* (read i) (vector-ref xs i)))))))
               (list result calls))
             (list (run (lambda (k) 1.0000000000000002) (vector 0.9999999999999998))
                   (run (lambda (k) (if (= k 1) 0 +inf.0)) (vector 1.0 +nan.0))
                   (run (lambda (k) 1.0) (vector -0.0 -1.0 2 3/4 1.25)))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "update" "update-core") program split?))
          (check-true (regexp-match? #rx"[$](product|carry)[.]slow" wat))))
      (test-case "product updates preserve both subtraction orders"
        (define program
          '(let ()
             (define (differences xs ys)
               (let loop ([i 0] [a 1.0] [b 1.0])
                 (if (= i (vector-length xs))
                     (list a b)
                     (let ([x (vector-ref xs i)] [y (vector-ref ys i)])
                       (loop (+ i 1) (- a (* x y)) (- (* y x) b))))))
             (list (differences (vector 2.0) (vector 3.0))
                   (differences (vector 2.0 0 1.0 -0.0) (vector 3.0 +inf.0 7/2 4.0)))))
        (define wat (check-program work "product-sub" program))
        (check-true (regexp-match? #rx"[$](product|carry)[.]slow" wat)))
      (test-case "shared temporaries and intervening effects terminate a region"
        ;; sample : list? datum? -> datum?
        ;;   Put a possible effect or an extra read beside the product.
        (define (sample gap last)
          `((func $f (result (ref eq))
                  (local.set $s (struct.new $Flonum (i32.const 0) (f64.const 0.0)))
                  (block (block (local.set $p (call $*/2 (local.get $x) (local.get $y))))
                         ,@gap
                         (block (block (local.set $s (call $+/2 (local.get $s) (local.get $p))))
                                (return ,last))))))
        ;; rewrite : list? -> list?
        ;;   Run discovery and the late arithmetic pass.
        (define (rewrite x)
          (define used (make-hasheq))
          (specialize-late-arithmetic (specialize-recursive-arithmetic x used) used))
        (define ok (sample '() '(local.get $s)))
        (check-true (string-contains? (format "~s" (rewrite ok)) "$product.slow"))
        (for ([debug? (list current-debug-allocations? current-debug-procedures?)])
          (parameterize ([debug? #t]) (check-equal? (rewrite ok) ok)))
        (for ([stop (list (sample '((call $tick)) '(local.get $s))
                          (sample '() '(local.get $p))
                          (sample '() '(local.tee $p (local.get $s))))])
          (check-equal? (rewrite stop) stop)))
      (test-case "mixed arithmetic keeps operand order, exact zero and signed zero"
        (define program
          '(let ()
             (define (both x y)
               (list (+ x y) (+ y x) (- x y) (- y x) (* x y) (* y x)))
             (define (sample n)
               (list (both n -0.75) (both n -0.0) (both n +inf.0) (both n +nan.0)))
             (map sample '(0 -1 1 -536870912 536870911 -536870913 536870912 1/2))))
        (for ([split? '(#t #f)])
          (void (check-program work (if split? "mixed-ops" "mixed-ops-core") program split?))))
      (test-case "literal products preserve exact and signed zero on either side"
        (define program
          '(let ()
             (define (products x)
               (list (* 0.75 x) (* x -1.25) (* +inf.0 x) (* x +nan.0)
                     (* -0.0 x) (* x 0.0)))
             (map products '(0 -1 1 -536870912 536870911 -536870913 536870912
                              1/2 -5/3 1+2i -0.0 0.0 1.25 +nan.0 +inf.0 -inf.0))))
        (for ([split? '(#t #f)])
          (define wat
            (check-program work (if split? "literal-mul" "literal-mul-core") program split?))
          (for ([side '("left" "right")])
            (define target (string-append "[$]mul-literal-" side " "))
            (check-equal? (length (regexp-match* (regexp (string-append "[(]func " target)) wat)) 1)
            (check-true (regexp-match? (regexp (string-append "[(]call " target)) wat)))))
      (test-case "literal products require fresh constants and retain the original call kind"
        (define lit '(struct.new $Flonum (i32.const 0) (f64.const 3.25)))
        (define x '(local.get $x))
        (define effect `(call $*/2 ,lit (call $read)))
        (define dynamic `(call $*/2 (struct.new $Flonum (i32.const 0) (local.get $raw)) ,x))
        (define ops `((func $f ,effect ,dynamic (call $loop-fl-mul ,lit ,x)
                            (return_call $*/2 ,x ,lit))))
        ;; lower : list? -> list?
        ;;   Run the shared discovery scan and the final rewrite.
        (define (lower forms)
          (define used (make-hasheq))
          (specialize-late-arithmetic (specialize-recursive-arithmetic forms used) used))
        (for ([debug? (list current-debug-allocations? current-debug-procedures?)])
          (parameterize ([debug? #t]) (check-equal? (lower ops) ops)))
        (define out (lower ops))
        (check-equal? (map cadr out) '($mul-literal-left $mul-literal-right $f))
        (check-equal? (last out)
                      `(func $f ,effect ,dynamic (call $mul-literal-left (f64.const 3.25) ,x)
                             (return_call $mul-literal-right ,x (f64.const 3.25)))))
      (test-case "numeric reductions hoist invariant captures and preserve guard failures"
        (define program
          '(let ()
             (define (curve a b) (lambda (x) (- (* a x) b)))
             (define (weighted f n)
               (let ([step (/ 2.0 n)])
                 (let loop ([i 1] [total (+ (f -1.0) (f 2.0))])
                   (if (= i n)
                       total
                       (let ([weight (if (odd? i) 0.5 -1.0)])
                         (loop (+ i 1) (- total (* weight (f (* step i))))))))))
             (define (attempt a b n)
               (with-handlers ([exn:fail:contract? (lambda (_) 'invalid)])
                 (weighted (curve a b) n)))
             (list (attempt 1.0 0.5 1) (attempt -2.0 0.25 4)
                   (attempt 2 3 4) (attempt 0.0 -0.0 3.0)
                   (attempt 0.5 2.0 0) (attempt 3.0 2.0 #f)
                   (attempt 'bad 1.5 4) (attempt 2.0 1/2 4))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "weighted" "weighted-full") program split?))
          (check-equal? (length (regexp-match* #rx"[(]loop [$]reduce[.]loop" wat)) 1)
          (check-equal? (length (regexp-match* #rx"[(]func [^ ]+[.]capture-f64 " wat)) 1)))
      (test-case "checked applications use the current closure and preserve skipped iterations"
        (define program
          '(let ()
             (define (affine a b) (lambda (x) (+ (* a x) b)))
             (define (sum f n)
               (let loop ([i 1] [s 0.0])
                 (if (= i n) s (loop (+ i 1) (+ s (f (* 0.5 i)))))))
             (define fs (make-vector 3))
             (vector-set! fs 0 (affine 2.0 0.5))
             (vector-set! fs 1 (affine -1.0 2.0))
             (vector-set! fs 2 (affine 'unused 0.0))
             (list (sum (vector-ref fs 0) 4) (sum (vector-ref fs 1) 4)
                   (sum (vector-ref fs 2) 1))))
        (define wat (check-program work "checked-reduction" program))
        (check-equal? (length (regexp-match* #rx"[(]loop [$]reduce[.]loop" wat)) 1)
        (check-equal? (length (regexp-match* #rx"[(]call [^ ]+[.]capture-f64 " wat)) 2))
      (test-case "loop effects cannot be replayed and an exact callback argument stays exact"
        (define program
          '(let ()
             (define seen 0)
             (define (curve a) (lambda (x) (+ (* a x) a)))
             (define (run f n)
               (let loop ([i 1] [s 0.0])
                 (if (= i n) s
                     (begin (set! seen (+ seen 1))
                            (loop (+ i 1) (+ s (f (* 0.25 i))))))))
             (define (exact-input f n)
               (let loop ([i 1] [s 0.0])
                 (if (= i n) s (loop (+ i 1) (+ s (f i))))))
             (list (run (curve 2.0) 4) seen (exact-input (curve 1.5) 3))))
        (check-false (string-contains? (check-program work "effectful-loop" program) "$reduce.loop")))
      (test-case "builder indices are exact even when the arithmetic uses flonums"
        (define program
          '(let ()
             (define (indices a b)
               (list (build-list 4 (lambda (i) (+ (* a b) i)))
                     (build-vector 3 (lambda (i) (- (* i a) b)))))
             (indices 1.5 2.0)))
        (check-false (string-contains? (check-program work "index-leaves" program) ".capture-f64")))
      (test-case "captured arithmetic keeps the boxed interface and checks every operand"
        (define program
          '(let ()
             (define (affine a) (lambda (x) (- (* x a) a)))
             (define (quadratic a b c) (lambda (x) (+ (* (+ (* a x) b) x) c)))
             (define fs (vector (quadratic 2.0 3.0 -1.0) (quadratic 2 3 4)
                                (quadratic 0 1.0 2.0) (affine -2.0)))
             (define (at i x) ((vector-ref fs i) x))
             (define (bad f x)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (f x)))
             (list (at 0 1.5) (at 0 3) (at 1 4) (at 1 1/2) (at 2 3.0)
                   (at 3 -0.0) (eqv? +nan.0 (at 0 +nan.0))
                   (bad (quadratic 2.0 'bad 4.0) 3.0) (bad (affine 1.5) 'bad))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "leaf" "leaf-full") program split?))
          (check-equal? (length (regexp-match* #rx"[(]func [^ ]+[.]capture-f64 " wat)) 2)))
      (test-case "effects and mutable captured cells stay on the generic path"
        (define program
          '(let ()
             (define (counter a)
               (lambda (x) (set! a (+ a x)) (* a x)))
             (define f (counter 1.0))
             (list (f 2.0) (f 3.0))))
        (check-false (string-contains? (check-program work "mutable-leaf" program) ".capture-f64")))
      (test-case "recursive f64 workers preserve boxed entry semantics in both module layouts"
        (for ([split? '(#t #f)])
          (define wat
            (check-program work (if split? "recursive-fl" "recursive-fl-standalone")
                           recursive-flonums split?))
          (check-equal? (length (regexp-match* #rx"[(]func [^ ]+[.]rec-f64 " wat)) 2)
          ;; Each entry delegates once, and the two recurrences have three self calls.
          (check-equal? (length (regexp-match* #rx"[(]call [^ ]+[.]rec-f64 " wat)) 5)))
      (test-case "recursive effects, captured values and exact base results keep the boxed path"
        (define program
          '(let ()
             (define visits 0)
             (define (count n)
               (set! visits (add1 visits))
               (if (< n 1.0) n (+ n (count (- n 1.0)))))
             (define (mixed n)
               (if (< n 1.0) 0 (* n (mixed (- n 1.0)))))
             (define (offset d)
               (define (walk n) (if (< n 1.0) n (+ d (walk (- n 1.0)))))
               (walk 4.0))
             (list (count 4.0) visits (exact? (mixed 5.0)) (offset 1.5))))
        (check-false (string-contains? (check-program work "recursive-boxed" program) ".rec-f64")))
      (test-case "vector storage is fresh in loops and allocated only on the chosen branch"
        (define program
          `(let ()
             (define seen '())
             (define (mark x) (set! seen (cons x seen)) x)
             (define (make n)
               (if (zero? n)
                   (vector (mark 0) (mark 1))
                   (vector-immutable (mark 2) (mark 3))))
             (define (large n)
               (if n (vector ,@(range 64) (mark n)) (vector)))
             (define (collect i acc)
               (if (= i 0) acc (collect (- i 1) (cons (vector i) acc))))
             (define xs (collect 3 '()))
             (define a (make 0))
             (define b (make 1))
             (define c (large 42))
             (vector-set! (car xs) 0 99)
             (list xs a b (immutable? a) (immutable? b)
                   (large #f) (vector-ref c 64) (vector-length (vector-immutable))
                   (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)])
                     (vector (values 1 2) (mark 'skipped)))
                   seen)))
        (define wat (check-program work "vector-storage" program))
        (check-regexp-match #rx"array.new_fixed [$]Array 2 " wat)
        (check-regexp-match #rx"array.new_fixed [$]Array 0[)]" wat)
        (check-equal? (length (regexp-match* #rx"call [$]make-array " wat)) 1)
        (check-regexp-match #rx"block [(]result [(]ref [$]Array[)][)] [(]local.set .*?[(]call [$]make-array " wat))
      (test-case "binary numeric dispatch preserves primitive identity, contracts and fallback"
        (define program
          '(let ()
             (define (tail f x y) (f x y))
             (define (normal f x y) (list (f x y)))
             (define (shadow + - <) (list (tail + 1 2) (normal - 3 4) (tail < 5 6)))
             (define (bad f x y)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (tail f x y)))
             (list (tail + 536870911 1) (normal - -536870912 1)
                   (tail + 1+2i 3) (normal - 1/2 0.25) (tail < 1/3 1/2)
                   (tail < +nan.0 0) (eqv? (tail + -0.0 -0.0) -0.0)
                   (bad + 'bad 2) (bad - 2 'bad) (bad < 1+2i 2)
                   (shadow (lambda (a b) b) (lambda (a b) a) (lambda (a b) 'mine))
                   (tail (lambda args args) 'left 'right)
                   (normal (procedure-rename + 'renamed) 4 5))))
        (define wat (check-program work "numeric-dispatch" program))
        (check-regexp-match #rx"return_call [$]dispatch-binary " wat)
        (check-regexp-match #rx"call [$]dispatch-binary " wat)
        (for ([op '("+" "-" "<")])
          (check-regexp-match
           (regexp (regexp-quote (string-append "return_call $" op "/2 "))) wat)))
      (test-case "unreferenced arithmetic primitives add no binary dispatch guards"
        (define wat (check-program work "no-numeric-guards"
                                   '(let () (define (call f) (f 10 5)) (call cons))))
        (check-false (regexp-match? #rx"global.get [$]prim:[+<-][)]" wat)))
      (test-case "mixed division boxes only the result when the denominator is floatable"
        (define program
          '(let ()
             (define (divide x y) (/ x y))
             (define (attempt y)
               (with-handlers ([exn:fail:contract:divide-by-zero? (lambda (_) 'zero)]
                               [exn:fail:contract? (lambda (_) 'contract)])
                 (divide 3.0 y)))
             (list (divide 6.0 3) (divide 3.0 -2) (divide 3.0 3/2)
                   (divide 1073741824.0 536870912)
                   (eqv? (divide 0.0 -3) -0.0) (eqv? (divide -0.0 -2) 0.0)
                   (= (divide +inf.0 -1) -inf.0) (not (= (divide +nan.0 2) 0))
                   (attempt 0) (attempt 'bad))))
        (define wat (check-program work "mixed-division" program #f))
        (define helper
          (findf (lambda (s) (regexp-match? #rx"^[$]mixed-flonum-exact-div/2 " s))
                 (regexp-split #rx"[(]func " wat)))
        (check-regexp-match #rx"f64.div [(]local.get [$]x[)] [(]call [$]exact-rational->f64 " helper)
        (check-equal? (length (regexp-match* #rx"struct.new [$]Flonum " helper)) 1))
      (test-case "literal division shares one helper and preserves zero, fallback and evaluation"
        (define program
          '(let ()
             (define touched 0)
             (define (mark y) (set! touched (add1 touched)) y)
             (define (divide y) (/ 1.0 (mark y)))
             (define (attempt y)
               (with-handlers ([exn:fail:contract:divide-by-zero? (lambda (_) 'zero)]
                               [exn:fail:contract? (lambda (_) 'contract)])
                 (divide y)))
             (define (negative y) (/ -2.0 y))
             (list (divide 4) (negative -8) (negative 0.5)
                   (divide -536870912) (divide 536870911)
                   (divide 536870912) (divide 1/2) (divide 1+1i)
                   (attempt 0) (attempt #f) (attempt 'bad)
                   (eqv? (divide 0.0) +inf.0) (eqv? (divide -0.0) -inf.0)
                   (eqv? (divide -inf.0) -0.0)
                   (let ([x (divide +nan.0)]) (not (= x x)))
                   (eqv? (/ -0.0 (mark 3)) -0.0) touched)))
        (define wat (check-program work "literal-division" program))
        (check-equal? (length (regexp-match* #rx"[(]func [$]literal-flonum-div " wat)) 1)
        (check-regexp-match #rx"call [$]literal-flonum-div [(]f64.const " wat)
        (check-regexp-match #rx"return_call [$]/2 [(]struct.new [$]Flonum " wat))
      (test-case "constant fixnum divisors use signed payloads without a helper"
        (define wat (check-program work "literal-denominator"
                                   '(list (/ 1.0 -8) (/ -0.0 -2) (/ 2.0 536870911))))
        (check-false (regexp-match? #rx"[$]literal-flonum-div" wat))
        (check-regexp-match #rx"f64.div [(]f64.const 1.0[)] [(]f64.const -8.0[)]" wat))
      (test-case "branch-only identity tests preserve case, short circuit and value results"
        (define program
          '(let ()
             (define seen '())
             (define (record x) (set! seen (cons x seen)) x)
             (define (pick x)
               (case (record x) [(low high) 'symbol] [(0 1) 'axis] [else 'other]))
             (define (join x y)
               (define v (if x (equal? y 'low) #t))
               (list v (if v 'yes 'no)))
             (list (pick 'high) (pick 'low) (pick 0) (pick 1) (pick 1.0) (pick #f)
                   (join #f 'other) (join #t 'other) (join #t 'low) seen)))
        (define wat (check-program work "identity-branch" program))
        (check-regexp-match #rx"[(]i32.eqz [(]ref.eq " wat))
      (test-case "boolean forwarding needs one adjacent producer and one read"
        (define c '(ref.eq (local.get $x) (global.get $sym)))
        (define store `(local.set $t (select (result (ref eq)) (global.get $true)
                                             (global.get $false) ,c)))
        (define test '(ref.eq (local.get $t) (global.get $false)))
        (define use `(if (result (ref eq)) ,test (then (call $no)) (else (call $yes))))
        (define body `(block (result (ref eq)) (block ,store) ,use))
        ;; lower : list? -> list?
        ;;   Exercise selection and forwarding without frontend simplification.
        (define (lower forms)
          (specialize-recursive-arithmetic forms (make-hasheq)))
        (check-equal? (lower `((func $f ,body)))
                      `((func $f (if (result (ref eq)) (i32.eqz ,c)
                                     (then (call $no)) (else (call $yes))))))
        (for ([other '((drop (local.get $t)) (local.set $t (global.get $true))
                       (drop (local.tee $t (global.get $false))))])
          (define forms `((func $f ,other ,body)))
          (check-equal? (lower forms) forms))
        (define separated `((func $f (block (result (ref eq)) (block ,store)
                                            (call $effect) ,use))))
        (check-equal? (lower separated) separated))
      (test-case "scalar callback workers inline only exact eq? calls in operand order"
        (define callback '(drop (call_ref $BinaryClosureCode (local.get $code))))
        (define args '((call $first) (call $second)))
        (define value `(select (result (ref eq)) (global.get $true) (global.get $false)
                               (ref.eq ,@args)))
        (define body `((drop (call $eq? ,@args)) (drop (call $eqv? ,@args))
                       (return_call $eq? ,@args)))
        (define forms `((func $worker ,callback ,@body) (func $other ,@body)))
        ;; lower : hash? -> list?
        ;;   Register the scalar workers independently of function names.
        (define (lower entries)
          (specialize-recursive-arithmetic forms (make-hasheq) entries))
        (define entries (hasheq '$worker 1 '$other 1))
        (check-equal? (lower entries)
                      `((func $worker ,callback (drop ,value) (drop (call $eqv? ,@args))
                              (return ,value))
                        (func $other ,@body)))
        (check-equal? (lower (hasheq)) forms)
        (for ([debug? (list current-debug-allocations? current-debug-procedures?)])
          (parameterize ([debug? #t]) (check-equal? (lower entries) forms))))
      (test-case "loop over exact self calls only with stable environment and safe local moves"
        (define header '(func $walk (param $env (ref eq)) (param $x (ref eq)) (param $y (ref eq))
                              (result (ref eq)) (local $next (ref eq))))
        (define init '(local.set $next (call_ref $BinaryClosureCode (local.get $code))))
        (define args '((local.get $env) (local.get $next) (local.get $y)))
        ;; lower : list? -> list?
        ;;   Put the worker through the same candidate scan as generated code.
        (define (lower forms)
          (specialize-recursive-arithmetic forms (make-hasheq) (hasheq '$walk 1)))
        (define forms `((,@header ,init (return_call $walk ,@args))))
        (check-equal? (lower forms)
                      `((,@header (loop $scalar-again (result (ref eq)) ,init
                                    (block (result (ref eq))
                                      (local.set $x (local.get $next)) (br $scalar-again))))))
        (for ([other '(((local.get $next) (local.get $x) (local.get $y))
                       ((local.get $env) (local.get $y) (local.get $x))
                       ((local.get $env) (call $effect) (local.get $y))
                       ((local.get $env) (local.get $next)))])
          (define unsafe `((,@header ,init (return_call $walk ,@other))))
          (check-equal? (lower unsafe) unsafe))
        (for ([extra '((local $i i32) (local $n (ref null eq)) (block $scalar-again (nop)))])
          (define unsafe `((,@header ,extra ,init (return_call $walk ,@args))))
          (check-equal? (lower unsafe) unsafe))
        (define plain `((,@header (local.set $next (local.get $x)) (return_call $walk ,@args))))
        (check-equal? (lower plain) plain)
        (parameterize ([current-debug-procedures? #t]) (check-equal? (lower forms) forms)))
      (test-case "nested sequence comparators loop in both the closure and captured helper"
        ;; Keep the comparator polymorphic so the binary call is still indirect.
        (define kernel (file->list (build-path repo "benchmarks/closures/kernels/lattice2.sch")))
        (define wat (check-program work "callback-workers" `(let () ,@kernel (run))))
        ;; The two generated callbacks also use the binary calling convention.
        (check-false (regexp-match? #rx"[(](return_)?call [$]eq[?] " wat))
        (define workers
          (filter (lambda (f) (regexp-match? #rx"[(]loop [$]scalar-again " f))
                  (regexp-split #rx"[(]func " wat)))
        (check-equal? (length workers) 2)
        (for ([worker (in-list workers)])
          (check-regexp-match #rx"[(]call_ref [$]BinaryClosureCode " worker)
          (check-false (regexp-match? #rx"[(](return_)?call [$]eq[?] " worker))))
      (test-case "non-tail recursion shares checked indexed reads in split and standalone modules"
        (define program
          '(let ()
             (define (walk v w i)
               (if (< i 0) '()
                   (cons (cons (vector-ref v i) (vector-ref w i))
                         (walk v w (- i 1)))))
             (list (walk '#(a b c) (vector #f 2 #t) 2)
                   (walk '#() '#() -1))))
        (for ([split? '(#t #f)])
          (define wat
            (check-program work (if split? "recursive-reads" "recursive-reads-full") program split?))
          (check-equal? (length (regexp-match* #rx"[(]func [$]loop-vector-ref " wat)) 1)
          (check-equal? (length (regexp-match* #rx"[(]call [$]loop-vector-ref " wat)) 2)))
      (test-case "recursive vector selection needs two dynamic reads and a registered worker"
        (define read '(call $vector-ref (local.get $v) (local.get $i)))
        (define literal '(call $vector-ref (local.get $v) (ref.i31 (i32.const 0))))
        (define forms
          `((func $walk ,read ,read (call $walk))
            (func $once ,read ,literal (call $once))
            (func $plain ,read ,read (call $other))))
        (define entries (hasheq '$walk 0 '$once 0 '$plain 0))
        (define used (make-hasheq))
        (check-equal? (specialize-recursive-arithmetic forms used) forms)
        (for ([debug? (list current-debug-allocations? current-debug-procedures?)])
          (parameterize ([debug? #t])
            (check-equal? (specialize-recursive-arithmetic forms used entries) forms)))
        (check-true (hash-empty? used))
        (define fast `(call $loop-vector-ref ,@(cddr read)))
        (check-equal? (specialize-recursive-arithmetic forms used entries)
                      `((func $walk ,fast ,fast (call $walk)) ,@(cdr forms)))
        (check-true (hash-ref used '$vector-ref)))
      (test-case "recursive indexed arithmetic preserves overflow, exactness and contracts"
        (define program
          '(let ()
             (define (step v i x)
               (define a (vector-ref v i))
               (define b (vector-ref v (+ i 1)))
               (define twice (* 2 x))
               (define next (+ x 1))
               (if (>= i 1)
                   (list a b twice next (< twice next) (>= next twice))
                   (step v (+ i 1) x)))
             (define (try x)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                 (step '#(a b c) 0 x)))
             (map try '(-536870912 -268435457 -268435456 -1 0 1 268435455
                        268435456 536870911 536870912 1/2 0.25 -0.0 +nan.0 #f bad))))
        (for ([split? '(#t #f)])
          (define wat
            (check-program work (if split? "indexed-tail" "indexed-tail-core") program split?))
          (for ([suffix '("inc" "twice" "lt" "ge")])
            (define helper (string-append "[$]loop-fx-" suffix " "))
            (check-equal? (length (regexp-match* (regexp (string-append "[(]func " helper)) wat)) 1)
            (check-true (regexp-match? (regexp (string-append "[(]call " helper)) wat)))))
      (test-case "indexed tail calls need a unit step, two dynamic reads and a scalar entry"
        (define read '(call $vector-ref (local.get $v) (local.get $i)))
        (define shared '(call $loop-vector-ref (local.get $w) (local.get $j)))
        (define inc '(call $+/2 (local.get $i) (ref.i31 (i32.const 2))))
        (define twice '(call $*/2 (ref.i31 (i32.const 4)) (local.get $i)))
        (define effect '(call $*/2 (ref.i31 (i32.const 4)) (call $effect)))
        (define forms
          `((func $step ,read ,shared ,inc ,twice ,effect (return_call $step))
            (func $once ,read ,inc ,twice (return_call $once))
            (func $idle ,read ,shared ,twice (return_call $idle))
            (func $other ,read ,shared ,inc ,twice (return_call $step))))
        (define entries (hasheq '$step 0 '$once 0 '$idle 0 '$other 0))
        (define used (make-hasheq))
        (check-equal? (specialize-recursive-arithmetic forms used) forms)
        ;; Discovery can flag a later pass without requesting any loop helpers.
        (check-equal? (hash-keys used) '(late-arithmetic))
        (check-equal? (numeric-loop-helpers used) '())
        (for ([debug? (list current-debug-allocations? current-debug-procedures?)])
          (define debug-used (make-hasheq))
          (parameterize ([debug? #t])
            (check-equal? (specialize-recursive-arithmetic forms debug-used entries) forms)
            (check-true (hash-empty? debug-used))))
        (check-equal? (specialize-recursive-arithmetic forms used entries)
                      `((func $step ,read ,shared (call $loop-fx-inc (local.get $i))
                              (call $loop-fx-twice (local.get $i)) ,effect (return_call $step))
                        ,@(cdr forms)))
        (check-equal? (map cadr (numeric-loop-helpers used)) '($loop-fx-inc $loop-fx-twice)))
      (test-case "recursive element comparisons guard both operands and preserve errors"
        (define program
          '(let ()
             (define (step v i x)
               (define a (vector-ref v i))
               (define b (vector-ref v (+ i 1)))
               (if (< i 1)
                   (step v (+ i 1) x)
                   (list (< a b) (< x a) (< a x) (< x b))))
             (define (try a b x)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                 (step (vector #f a b) 0 x)))
             (list (try 0.25 0.5 0.75) (try -0.0 0.0 0)
                   (try +nan.0 1.0 -inf.0) (try -inf.0 +inf.0 +nan.0)
                   (try 0 0.25 -1/2) (try 0.25 0 1/2)
                   (try 536870912 536870913 1.0)
                   (try #f 1.0 0) (try 1.0 'bad 0) (try 0.25 0.5 #f))))
        (for ([split? '(#t #f)])
          (define wat
            (check-program work (if split? "element-lt" "element-lt-core") program split?))
          (check-equal? (length (regexp-match* #rx"[(]func [$]loop-fl-lt " wat)) 1)
          ;; Only a is bound directly to a read. The block computing b's
          ;; index leaves (< x b) on the guarded integer comparison path.
          (check-equal? (length (regexp-match* #rx"[(]call [$]loop-fx-lt " wat)) 1)
          (check-equal? (length (regexp-match* #rx"[(]call [$]loop-fl-lt " wat)) 3)))
      (test-case "comparison hints stay local to the worker and keep index checks distinct"
        (define read '(call $loop-vector-ref (local.get $v) (local.get $i)))
        (define inc '(call $+/2 (local.get $i) (ref.i31 (i32.const 2))))
        (define cmp '(call $</2 (local.get $x) (local.get $y)))
        (define forms
          `((func $first (local.set $x ,read) ,read ,inc ,cmp (return_call $first))
            (func $second ,read ,read ,inc ,cmp (return_call $second))))
        (define used (make-hasheq))
        (define result (specialize-recursive-arithmetic forms used (hasheq '$first 0 '$second 0)))
        (check-equal? (cadr (sixth (first result))) '$loop-fl-lt)
        (check-equal? (cadr (sixth (second result))) '$loop-fx-lt)
        (check-false (hash-has-key? used 'f64.lt)))
      (test-case "unit decrements preserve overflow, fractions and inexact results"
        (define program
          '(let ()
             (define (walk v i x)
               (if (< i 0) '()
                   (cons (list (vector-ref v i) (vector-ref v i) (- x 1) (- x 2))
                         (walk v (- i 1) x))))
             (list (walk '#(a b) 1 -536870912) (walk '#(c) 0 -536870911)
                   (walk '#(d) 0 0) (walk '#(e) 0 1/2) (walk '#(f) 0 1.5))))
        (define wat (check-program work "recursive-decrement" program))
        (check-equal? (length (regexp-match* #rx"[(]func [$]loop-fx-dec " wat)) 1)
        (check-equal? (length (regexp-match* #rx"[(]call [$]loop-fx-dec " wat)) 2)
        ;; The non-unit subtraction has its own checked binary fallback.
        (check-equal? (length (regexp-match* #rx"[(]return_call [$]-/2 " wat)) 2)
        (check-equal? (length (regexp-match* #rx"[(]call [$]loop-fx-sub " wat)) 1))
      (test-case "grouped reads check each length and keep the original ordered fallback"
        ;; read-slot : symbol? natural? symbol? -> datum?
        ;;   Build one captured vector read in a worker's entry block.
        (define (read-slot dst slot index)
          `(block (local.set ,dst (call $loop-vector-ref
                                       (array.get $Free (local.get $free) (i32.const ,slot))
                                       (local.get ,index)))))
        (define a (read-slot '$a 4 '$i))
        (define b (read-slot '$b 3 '$i))
        (define c (read-slot '$c 1 '$i))
        ;; worker : datum? datum? datum? -> datum?
        ;;   Reserve a generated name and keep a following effect in the body.
        (define (worker x y z)
          `(func $walk (result (ref eq)) (local $group-index.0 i32)
                 (block (result (ref eq)) ,x ,y ,z (call $effect))))
        (define grouped (group-vector-reads (worker a b c)))
        (define block (caddr (last grouped)))
        (check-equal? (cdddr block) (list a b c))
        (check-equal? (last (last grouped)) '(call $effect))
        (define fast (format "~s" (caddr block)))
        (check-equal? (length (regexp-match* #rx"[(]i31.get_s " fast)) 1)
        (check-equal? (length (regexp-match* #rx"[(]i32.ge_u " fast)) 3)
        (check-equal? (length (regexp-match* #rx"[(]array.get [$]Array " fast)) 3)
        (check-regexp-match #rx"[$]group-index[.]1" fast)
        (for ([unsafe (list (worker a b (read-slot '$c 1 '$j))
                            (worker a b (read-slot '$i 1 '$i))
                            (worker a b a)
                            (worker a '(call $effect) c))])
          (check-eq? (group-vector-reads unsafe) unsafe)))
      (test-case "captured vector reads observe aliases and writes across recursive calls"
        (define program
          '(let ()
             (define (collect x y z lo hi)
               (define (walk i)
                 (let ([a (vector-ref x i)] [b (vector-ref y i)] [c (vector-ref z i)])
                   (vector-set! x i hi)
                   (cons (list a b c (vector-ref z i))
                         (if (= i lo) '() (walk (- i 1))))))
               (walk hi))
             (define v (vector 'x 'y 'z))
             (collect v '#(1 2 3 4 5) v 0 2)))
        (define wat (check-program work "aliased-tables" program))
        (check-regexp-match #rx"[(]block [$]group-done[.]" wat))
      (test-case "triangle shares the index only for its three leading table reads"
        (define kernel (file->list (build-path repo "benchmarks/closures/kernels/triangle.sch")))
        (define wat (check-program work "triangle" `(let () ,@kernel (triangle 22))))
        (check-equal? (length (regexp-match* #rx"[(]block [$]group-done[.]" wat)) 1)
        (check-regexp-match #rx"[(]call [$]loop-fx-dec " wat)
        (check-false (regexp-match? #rx"[(]func [$]loop-fx-(eq|inc) " wat)))
      (test-case "binary multiplication widens signed fixnums and preserves mixed arithmetic"
        (define program
          '(let ()
             (define (product x y) (* x y))
             (list (product -536870912 -536870912) (product 536870911 536870911)
                   (product -536870912 536870911) (product -536870912 -1)
                   (product 268435456 -2) (product 268435456 2)
                   (product 0 -536870912) (product -7 0) (product -11 31)
                   (product 536870912 -3) (product 1/2 3) (product 2 3+4i)
                   (eqv? (product 0 +nan.0) 0) (eqv? (product -0.0 2) -0.0))))
        (for ([split? '(#t #f)])
          (check-program work (if split? "fixnum-product" "fixnum-product-standalone")
                         program split?)))
      (test-case "short sums fold locals, literal fixnums and both capture layouts"
        (define wat
          (check-program work "short-sums"
            '(let ()
               (define (small x) (lambda (a) (+ a x 1)))
               (define (large x y z w) (lambda (a) (+ x y z w a)))
               (define (four a b c d) (+ a b c d))
               (list ((small 7) 10) ((large 1 2 3 4) 5)
                     (four 1e20 -1e20 1.0 2.0) (four 536870911 1 -2 5)))))
        (check-regexp-match #rx"struct.new [$]ArrayClosure " wat)
        (check-regexp-match #rx"call [$][+]/2 " wat)
        (check-false (regexp-match? #rx"call [$][+] " wat)))
      (test-case "short sums evaluate every operand before arithmetic and leave longer sums alone"
        (define wat
          (check-program work "sum-order"
            '(let ([seen '()])
               (define (record x) (set! seen (cons x seen)) x)
               (define (six a b c d e f) (+ a b c d e f))
               (list (with-handlers ([exn:fail? (lambda (_) seen)])
                       (+ (record 'bad) (record 2) (record 3)))
                     (six 1 2 3 4 5 6)))))
        (check-regexp-match #rx"call [$][+] " wat))
      (test-case "three-local products retain numeric promotion and operand order"
        (define wat
          (check-program work "local-product"
            '(let ([seen '()])
               (define (record v) (set! seen (cons v seen)) v)
               (define (product a b c) (* a b c))
               (list (product 536870911 3 -2) (product 3 2.5 4)
                     (product 1/2 4 5)
                     (with-handlers ([exn:fail? (lambda (_) seen)])
                       (product (record 'bad) (record 2) (record 3)))))))
        (check-regexp-match #rx"call [$][*]/2 " wat)
        (check-false (regexp-match? #rx"call [$][*] " wat)))
      (test-case "short products fold a leading flonum, locals and both capture layouts"
        (define wat
          (check-program work "short-products"
            '(let ()
               (define (scale a b) (* 0.5 a b))
               (define (four a b c d) (* a b c d))
               (define (small x) (lambda (a) (* a x 2)))
               (define (large x y z w) (lambda (a) (* x y z w a)))
               (list (scale 3 4) (scale 1/2 4) (scale 3+4i 2)
                     (four 536870911 3 -2 1/2)
                     ((small 7) 10) ((large 1 2 3 4) 5)))))
        (check-regexp-match #rx"struct.new [$]ArrayClosure " wat)
        (check-regexp-match #rx"call [$][*]/2 " wat)
        (check-false (regexp-match? #rx"call [$][*] " wat)))
      (test-case "short products evaluate later operands once in source order"
        (check-program work "product-order"
          '(let ([seen '()])
             (define (record v) (set! seen (cons v seen)) v)
             (define result (* 0.5 (record 2) (record 3) (record 4)))
             (list result seen))))
      (test-case "leading fixnums, later allocations and long products keep the variadic path"
        (define wat
          (check-program work "other-products"
            '(let ()
               (define (scale a b) (* 2 a b))
               (define (late a b) (* a 0.5 b))
               (define (six a b c d e f) (* a b c d e f))
               (list (scale 3 4) (late 3 4) (six 1 2 3 4 5 6)))))
        (check-equal? (length (regexp-match* #rx"call [$][*] " wat)) 3))
      (test-case "finite literal seeds skip exactly the initial arithmetic operation"
        (define program
          '(let ()
             (define (scale a b) (* 0.5 a b))
             (define (neg a b) (* -0.0 a b))
             (define (large a b) (* 1e200 a b))
             (define (offset a b) (+ 1 a b))
             (define (shift a b) (+ 0.5 a b))
             (list (scale 3 4) (scale 0 +nan.0)
                   (eqv? (neg 2 1.0) -0.0)
                   (eqv? (large 1e200 1e-200) +inf.0)
                   (offset 536870911 1) (shift 1/2 4))))
        (define wat (check-program work "literal-seeds" program))
        ;; Three first products call the literal helper. Three second products
        ;; retain ordinary dispatch. Exclude the literal helper's fallback.
        (check-equal? (length (regexp-match* #rx"[(]call [$]mul-literal-left " wat)) 3)
        (check-equal? (length (regexp-match* #rx"[(](return_)?call [$][*]/2 " wat)) 4)
        (check-equal? (length (regexp-match* #rx"[(]return_call [$][*]/2 [(]struct.new [$]Flonum " wat)) 1)
        ;; The integer seed feeds two checked additions. The floating seed
        ;; keeps both generic calls, plus one fallback in the checked helper.
        (check-equal? (length (regexp-match* #rx"call [$]loop-fx-add " wat)) 2)
        (check-equal? (length (regexp-match* #rx"call [$][+]/2 " wat)) 3)
        (void (check-program work "literal-seeds-full" program #f)))
      (test-case "short products guard a local first operand and keep the checked fallback"
        (define program
          '(let ()
             (define (three a b c) (* a b c))
             (define (four a b c d) (* a b c d))
             (define (five a b c d e) (* a b c d e))
             (define (nan? x) (not (= x x)))
             (list (three 1.5 2 3) (three 1/3 3 4) (three 3+4i 2 1)
                   (three 536870911 3 -2)
                   (eqv? (three -0.0 2 3.0) -0.0)
                   (eqv? (three +inf.0 0 2) 0)
                   (eqv? (four +nan.0 1 0 2) 0)
                   (nan? (three +nan.0 2 3.0))
                   (nan? (four +inf.0 0.0 1 1))
                   (eqv? (five 1e200 1e200 1e-200 1 1) +inf.0)
                   (five 1.25 2 3 4 5))))
        (define wat (check-program work "guarded-products" program))
        (define guard #rx"[(]if [(]result [(]ref eq[)][)] [(]ref.test [(]ref [$]Flonum[)] [(]local.get ")
        (check-equal? (length (regexp-match* guard wat)) 3)
        (check-equal? (length (regexp-match* #rx"[(]else [(]call [$][*]/2 " wat)) 3)
        (check-false (regexp-match? #rx"call [$][*] " wat))
        (void (check-program work "guarded-products-full" program #f)))
      (test-case "nonfinite literals and non-flonum locals retain the exact identity"
        (define wat
          (check-program work "checked-seeds"
            '(let ()
               (define (infinite a b) (* +inf.0 a b))
               (define (nan a b) (+ +nan.0 a b))
               (define (unknown a b c) (* a b c))
               (list (infinite 0 3) (nan 2 3) (unknown 1/3 3 4)))))
        (check-equal? (length (regexp-match* #rx"call [$][*]/2 " wat)) 6)
        (check-equal? (length (regexp-match* #rx"call [$][+]/2 " wat)) 3))
      (test-case "loop sums use signed modulo with a guarded numeric fallback"
        (define program
          '(let ()
             (define (reduce x y)
               (let loop ([i 0] [acc x])
                 (if (= i 2) acc
                     (loop (+ i 1) (modulo (+ acc y) 17)))))
             (list (reduce -536870912 0) (reduce -18 1) (reduce -17 0)
                   (reduce 536870911 1) (reduce -536870912 -1)
                   (reduce 1 16) (reduce -21.0 2))))
        (define wat (check-program work "sum-modulo" program))
        (check-regexp-match #rx"[(]i32.rem_s " wat)
        (check-regexp-match #rx"[(]call [$]modulo " wat))
      (test-case "modulo specialization requires a single sum and a positive fixnum literal"
        ;; inline? : symbol? datum? [list?] -> boolean?
        ;;   Check the folded loop independently of frontend rewrites.
        (define (inline? op divisor [extra '()])
          (define wat
            (optimize-numeric-loop
             `(block (local.set $i (call $+/2 (local.get $i) (ref.i31 (i32.const 2))))
                     (local.set $v (call ,op (local.get $a) (local.get $b)))
                     ,@extra
                     (call $modulo (local.get $v) ,divisor))
             (make-hasheq) make-hasheq gensym))
          (regexp-match? #rx"i32.rem_s" (format "~s" wat)))
        (define two '(ref.i31 (i32.const 4)))
        (check-true (inline? '$+/2 two))
        (check-true (inline? '$+/2 '(ref.i31 (i32.const 1073741822))))
        (check-false (inline? '$*/2 two))
        (check-false (inline? '$+/2 two '((local.set $v (local.get $a)))))
        (check-false (inline? '$+/2 '(local.get $m)))
        (for ([p '(0 -2 31 1073741824)])
          (check-false (inline? '$+/2 `(ref.i31 (i32.const ,p))))))
      (test-case "direct scalar recursion compares signed fixnums and keeps the numeric fallback"
        (define wat
          (check-program work "recursive-literal"
            '(let ()
               (define (sum n)
                 (if (< n 2) n (+ n (sum (- n 1)))))
               (list (sum -536870912) (sum -536870913) (sum 1) (sum 2)
                     (sum 6) (sum 5/2) (sum 3.5)))))
        (check-regexp-match #rx"[(]i32.lt_s [(]i31.get_s " wat)
        (check-regexp-match #rx"[(]call [$]</2 " wat))
      (test-case "inline only a single stable comparison in an uninstrumented scalar recurrence"
        (define x '(local.get $x))
        (define one '(ref.i31 (i32.const 2)))
        (define test `(call $</2 ,x ,one))
        ;; inline? : datum? [list? hash?] -> boolean?
        ;;   Run discovery and the late rewrite with a configurable comparison.
        (define (inline? condition [extra '()] [entries (hasheq '$walk 1)])
          (define used (make-hasheq))
          (define forms
            `((func $walk (result (ref eq))
                (local.set $flag ,condition) ,@extra
                (local.set $next (call $-/2 ,x ,one))
                (local.set $r (call $walk (local.get $next)))
                (return_call $+/2 ,x (local.get $r)))))
          (define fs (specialize-recursive-arithmetic forms used entries))
          (regexp-match? #rx"[(]i32.lt_s " (format "~s" (specialize-late-arithmetic fs used))))
        (check-true (inline? test))
        (check-false (inline? test '() (hasheq)))
        (check-false (inline? test `((drop ,test))))
        (check-false (inline? `(call $</2 (call $effect) ,one)))
        (check-false (inline? `(call $</2 ,x (local.get $limit))))
        (for ([bits '(31 1073741824 -1073741826)])
          (check-false (inline? `(call $</2 ,x (ref.i31 (i32.const ,bits))))))
        (for ([debug (list current-debug-allocations? current-debug-procedures?)])
          (parameterize ([debug #t]) (check-false (inline? test)))))
      (test-case "checked arithmetic on recursive results preserves overflow and non-fixnums"
        (define wat
          (check-program work "recursive-results"
            '(let ()
               (define (sum n x)
                 (if (< n 1) x (+ (sum (- n 1) x) (sum (- n 1) x))))
               (define (difference n x y)
                 (if (< n 1) x (- (difference (- n 1) x y) (difference (- n 1) y x))))
               (list (sum 4 3) (sum 2 536870911) (sum 1 -536870912)
                     (sum 3 1/3) (sum 2 0.125)
                     (difference 3 7 2) (difference 1 -536870912 1)
                     (difference 1 536870911 -1) (difference 1 1/2 0.25)))))
        (check-regexp-match #rx"[(]return_call [$]loop-fx-add " wat)
        (check-regexp-match #rx"[(]return_call [$]loop-fx-sub " wat)
        (check-regexp-match #rx"[(]return_call [$][+]/2 " wat)
        (check-regexp-match #rx"[(]return_call [$]-/2 " wat))
      (test-case "a single recursive comparison with a literal needs no helper"
        (define wat
          (check-program work "recursive-arithmetic"
            '(let ()
               (define (run n start step)
                 (define (walk i x k)
                   (if (< i 1)
                       (k x)
                       (walk (- i 1) (- x step) (lambda (v) (k (+ v step))))))
                 (walk n start (lambda (v) v)))
               (define (attempt n x step)
                 (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (run n x step)))
               (list (run -536870912 7 1) (run 1.5 7 1) (run 1/2 7 1)
                     (run 2 -536870912 1) (run 2 536870911 -1)
                     (run 2 536870912 1) (run 2 1/2 0.25)
                     (attempt #f 1 1) (attempt 1 #\a 1) (attempt 1 0 'bad)))))
        (check-false (regexp-match? #rx"[$]loop-fx-lt " wat))
        (check-regexp-match #rx"[(]call [$]</2 " wat)
        (check-regexp-match #rx"[(]i32.lt_s [(]i31.get_s " wat)
        (for ([op '("sub" "add")])
          (define name (string-append "[$]loop-fx-" op " "))
          (check-equal? (length (regexp-match* (regexp (string-append "[(]func " name)) wat)) 1)
          (check-regexp-match (regexp (string-append "[(]call " name)) wat)))
      (test-case "two local operands preserve signed order, numeric fallback and evaluation order"
        (define program
          '(let ()
             (define (compare a b)
               (define (walk x y k)
                 (if (< x y) (k #t)
                     (walk -1 0 (lambda (v) (k (not v))))))
               (walk a b (lambda (v) v)))
             (define log '())
             (define (record x) (set! log (cons x log)) x)
             (list (compare -536870912 536870911) (compare 536870911 -536870912)
                   (compare -1 -1) (compare 536870911 536870912)
                   (compare -536870913 -536870912) (compare 1/2 1)
                   (compare 1 1.25) (compare +nan.0 0) (compare 0 -0.0)
                   (compare (record 1) (record 2)) log)))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "lt-local" "lt-standalone") program split?))
          (check-false (regexp-match? #rx"[$]loop-fx-lt " wat))
          (check-regexp-match #rx"[(]i32.lt_s [(]i31.get_s " wat)))
      (test-case "recursive comparisons keep shared helpers and never duplicate effectful reads"
        (define x '(local.get $x))
        (define y '(local.get $y))
        (define cmp `(call $</2 ,x ,y))
        ;; lower : datum? list? boolean? -> datum?
        ;;   Exercise the worker and its reachable callback with optional prior loop use.
        (define (lower expr [callback '()] [prior? #f])
          (define used (make-hasheq))
          (when prior? (hash-set! used '$</2 #t))
          (define functions
            (specialize-recursive-arithmetic
             `((func $walk ,expr (return_call_ref $ContinuationCode)
                     (return_call $walk (struct.new $Continuation (ref.func $cb))))
               (func $cb ,@callback (ref.func $walk)))
             used))
          (append (numeric-loop-helpers used) functions))
        (define shared `(call $loop-fx-lt ,x ,y))
        (check-equal? (caddr (second (lower cmp '() #t))) shared)
        (define two (lower cmp (list cmp)))
        (check-equal? (caddr (second two)) shared)
        (check-equal? (caddr (third two)) shared)
        (for ([rhs '((call $read) (global.get $v) (ref.i31 (i32.const 31))
                     (ref.i31 (i32.const 1073741824)))])
          (define result (lower `(call $</2 (local.get $x) ,rhs)))
          (check-equal? (caddr (second result)) `(call $loop-fx-lt ,x ,rhs)))
        (define reversed (lower `(call $</2 (ref.i31 (i32.const -1073741824)) ,y)))
        (check-equal? (cadr (first reversed)) '$walk)
        (check-regexp-match #rx"i32.lt_s [(]i32.const -1073741824[)] [(]i31.get_s" (format "~s" reversed)))
      (test-case "invariant lengths and guarded comparisons preserve mixed numbers and NaNs"
        (define wat
          (check-program work "ordered-comparisons"
            '(let ()
               (define (count v y)
                 (let walk ([i 0] [n 0])
                   (if (= i (vector-length v)) n
                       (let ([x (vector-ref v i)])
                         (walk (+ i 1) (if (eq? (> x y) (< x y)) (+ n 1) n))))))
               (list (count '#(1.0 0.0 -0.0 -1 +inf.0 +nan.0) -0.0)
                     (count '#(0.5 1/2 4.0) 1/2)
                     (with-handlers ([exn:fail:contract? (lambda (_) 'bad)]) (count '#(1 a) 2))))))
        (check-regexp-match #rx"f64[.]gt " wat)
        (check-regexp-match #rx"f64[.]lt " wat)
        (check-false (regexp-match? #rx"call [$]eq[?] " wat))
        (check-regexp-match #rx"call [$]vector-length .*[(]loop [$][$]walk" wat))
      (test-case "do not hoist conditional lengths or lengths of rebound vectors"
        (define len '(local.set $len (call $vector-length (local.get $v))))
        (for ([forms (in-list (list (list '(call $effect) len)
                                    (list len '(local.set $v (local.get $other)))
                                    (list `(if (local.get $guard) (then ,len)))))])
          (define body `(loop $l ,@forms (drop (call $vector-ref (local.get $v) (local.get $i)))))
          (check-equal? (car (optimize-numeric-loop body (make-hasheq) make-hasheq gensym)) 'loop)))
      (test-case "guard complete comparison trees without evaluating a skipped arm"
        (define wat
          (check-program work "tree"
            '(let ()
               (define (count v x y d)
                 (let loop ([i 0] [n 0])
                   (if (= i (vector-length v)) n
                       (if (and (> y x)
                                (let ([z (vector-ref v i)])
                                  (< x (+ z (/ (* (- y z) (- y x)) d)))))
                           (loop (+ i 1) (+ n 1))
                           (loop (+ i 1) n)))))
               (list (count '#(1.0 2.0 +nan.0) 0.0 2.0 1.0)
                     (count '#(1.0 1.0) 0.0 2.0 -0.0)
                     (count '#(1 1/2 4.0) 0 2 3)
                     (count '#(bad) 1 0 0)
                     (with-handlers ([exn:fail:contract? (lambda (_) 'bad)]) (count '#(bad) 0 1 1))
                     (with-handlers ([exn:fail:contract? (lambda (_) 'zero)]) (count '#(1) 0 1 0))))))
        (check-regexp-match #rx"f64[.]lt .*f64[.]add .*f64[.]div .*f64[.]mul " wat)
        (check-regexp-match #rx"call [$]/2 " wat))
      (test-case "strided reductions resume at the first mixed element and check both ranges"
        (define wat
          (check-program work "strided"
            '(let ()
               (define (dot a b n offset stride)
                 (let loop ([k 0] [sum 0.0])
                   (if (= k n) sum
                       (loop (+ k 1)
                             (+ sum (* (vector-ref a k)
                                       (vector-ref b (+ (* k stride) offset))))))))
               (define (probe a b n offset stride)
                 (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                   (dot a b n offset stride)))
               (define v '#(2.0 3.0 5.0 7.0))
               (list (dot v v 2 1 2) (dot v v 4 0 0)
                     (dot v '#(1.0 2 3.0 4.0) 4 0 1)
                     (dot '#(1.0 1/2 4.0) v 3 0 1)
                     (dot 'bad 'bad 0 -1 536870911)
                     (probe v '#(1.0 bad) 2 0 1)
                     (probe v v 3 0 2) (probe v v 2 -1 1)
                     (probe v v 2 1 -1) (probe v v 10 0 536870911)
                     (probe v v 2 #t 1) (probe 'bad v 2 0 1)))))
        (check-regexp-match #rx"loop [$]range[.]reduce" wat)
        ;; The fallback still specializes the strided index, never the sum.
        (check-equal? (length (regexp-match* #rx"call [$]loop-fx-add " wat)) 1)
        (check-regexp-match #rx"i64[.]mul " wat))
      (test-case "partition handles self-swaps, duplicate keys, mixed keys and failing writes"
        (define kernel (file->list (build-path repo "benchmarks/closures/kernels/quicksort.sch")))
        (define wat
          (check-program work "partitions"
            `(let ()
               ,@kernel
               (define (sort-copy xs)
                 (define v (list->vector xs))
                 (quicksort! v <)
                 (vector->list v))
               (define (attempt v)
                 (with-handlers ([exn:fail:contract? (lambda (_) (vector->list v))])
                   (quicksort! v <)))
               (list (check-sort 97) (check-sort 0) (check-sort 1)
                     (sort-copy '(2 2 2 2)) (sort-copy '(1 2 3 4))
                     (sort-copy '(4 2.0 1 4.0 3 2 1))
                     (attempt '#(2 1)) (attempt (vector 4 1 'bad 3))))))
        (check-regexp-match #rx"loop [$]range[.]partition" wat))
      (test-case "partition must preserve comparator effects"
        (define kernel (file->list (build-path repo "benchmarks/closures/kernels/quicksort.sch")))
        (define wat
          (check-program work "partition-callback"
            `(let ()
               ,@(take kernel 3)
               (define seen '())
               (define v (vector 4 1 2 5 3))
               (quicksort! v (lambda (x y)
                               (set! seen (cons x seen))
                               (when (= x 4) (vector-set! v 1 6))
                               (< x y)))
               (list seen (vector->list v)))))
        (check-false (regexp-match? #rx"loop [$]range[.]partition" wat)))
      (test-case "a swap with extra observable effects is not a plain exchange"
        (define kernel (file->list (build-path repo "benchmarks/closures/kernels/quicksort.sch")))
        (define wat
          (check-program work "observable-swap"
            `(let ()
               (define calls 0)
               (define (exchange! v i j)
                 (set! calls (+ calls 1))
                 (let ([x (vector-ref v i)])
                   (vector-set! v i (vector-ref v j))
                   (vector-set! v j x)))
               ,@(cdr kernel)
               (list (check-sort 21) calls))))
        (check-false (regexp-match? #rx"loop [$]range[.]partition" wat)))
      (test-case "sqrt handles nonnegative fixnums before exact rational dispatch"
        (define program
          '(let ()
             (define (root x)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                 (define r (sqrt x))
                 (list (exact? r) (if (exact? r) r (eqv? r (sqrt (* 1.0 x)))))))
             (list (map root '(0 1 2 3 4 5 536848899 536848900 536848901 536870911
                               1073741824 9/16 -4 -1/4 #f bad))
                   (eqv? (sqrt -0.0) -0.0) (eqv? (sqrt +nan.0) +nan.0))))
        (define wat (check-program work "sqrt-dispatch" program #f))
        (define start (caar (regexp-match-positions #rx"[(]func [$]sqrt " wat)))
        (define body (substring wat start (+ start 1500)))
        (check-regexp-match #rx"f64[.]sqrt .*call [$]exact-rational[?]/i32" body))
      (test-case "zero? distinguishes fixnums, other immediates and boxed numbers"
        (void
         (check-program
          work "zero-predicate"
          '(let ()
             (define (check x)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (zero? x)))
             (list (check 0) (check -1) (check -536870912) (check 536870911)
                   (check -536870913) (check 536870912) (check 1/2)
                   (check -0.0) (check +0.0) (check +nan.0) (check +inf.0)
                   (check 0.0+0.0i) (check 0+1i) (check 1+0.0i)
                   (check #f) (check #\nul) (check 'bad) (check (vector 0)))))))
      (test-case "binary comparisons preserve signed order, mixed numbers and contracts"
        (void
         (check-program
          work "binary-comparison-boundaries"
          '(let ()
             (define (compare x y)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                 (list (= x y) (< x y) (> x y) (<= x y) (>= x y))))
             (list (compare -536870912 536870911) (compare -1 -1) (compare 0 -1)
                   (compare -536870913 -536870912) (compare 536870911 536870912)
                   (compare 1/2 0.5) (compare -0.0 0) (compare 3 +nan.0)
                   (= 1+2i 1+2i) (compare 1+2i 1) (compare #f 0)
                   (compare 0 #t) (compare 'bad 2) (compare 2 'bad))))))
      (test-case "binary character equality rejects other immediates and heap objects"
        (void
         (check-program
          work "binary-character-equality"
          '(let ()
             (define (same? x y)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                 (char=? x y)))
             (list (same? #\nul #\nul) (same? #\λ #\Λ) (same? #\😀 #\😀)
                   (same? #\a #\A) (same? #f #f) (same? #\a 97)
                   (same? 15 #\nul) (same? 'x #\x) (same? #\x "x"))))))
      (test-case "binary arithmetic widens signed limits and validates before zero identities"
        (void
         (check-program
          work "binary-arithmetic-boundaries"
          '(let ()
             (define (calc x y) (list (+ x y) (- x y) (* x y)))
             (define (invalid? f)
               (with-handlers ([exn:fail:contract? (lambda (_) #t)]) (f) #f))
             (list (calc -536870912 1) (calc 536870911 1) (calc -536870912 -1)
                   (calc -536870912 -536870912) (calc 536870911 -536870912)
                   (calc -4 1/2) (calc 1+2i 2) (calc 536870912 0.5)
                   (invalid? (lambda () (+ #f 0))) (invalid? (lambda () (- 0 #t)))
                   (invalid? (lambda () (* 0 'bad))) (invalid? (lambda () (* #\a 0))))))))
      (test-case "bounded exact powers become literals after primitive resolution"
        (define wat
          (check-program work "bounded-powers"
            '(list (expt 2 50) (expt 2 100) (expt 640320 3)
                   (expt -3 13) (expt 0 0) (expt 0 10) (expt 2 128)
                   (let ([expt (lambda (x y) (- x y))]) (expt 2 100)))))
        (check-false (regexp-match? #rx"call [$]expt " wat)))
      (test-case "dynamic powers, non-integer cases and large powers keep their runtime calls"
        (define wat
          (check-program work "runtime-powers"
            '(let ([v (vector 3 4)])
               (list (expt (vector-ref v 0) 3) (expt 2 (vector-ref v 1))
                     (expt 2 -3) (expt 2.0 3) (expt 9 1/2)
                     (expt 2 129) (expt 16 60)))))
        (check-equal? (length (regexp-match* #rx"call [$]expt " wat)) 7))
      (test-case "exact powers dispatch both products through binary multiplication"
        (define program
          '(let ()
             (define (powers x)
               (map (lambda (k)
                      (with-handlers ([exn:fail:contract:divide-by-zero? (lambda (_) 'zero)])
                        (expt x k)))
                    '(-4 -3 -2 -1 0 1 2 3 4 5 8 13)))
             (map powers '(0 1 -1 2 -2 17 536870911 536870912 -536870912 -536870913
                           4294967296 18446744073709551617 2/3 -5/7 -536870913/17))))
        (void (check-program work "exact-powers-split" program))
        (define wat (check-program work "exact-powers-full" program #f))
        (define body
          (car (string-split (cadr (string-split wat "(func $exact-rational-expt/integer ")) "(func ")))
        (check-equal? (length (regexp-match* #rx"[(]call [$][*]/2 " body)) 2)
        (check-false (string-contains? body "$exact-rational-mul/2")))
      (test-case "exact comparison uses canonical bignum signs without boxing fixnums"
        (define program
          '(let ()
             (define (compare x y)
               (list (< x y) (<= x y) (= x y) (>= x y) (> x y)))
             (define (boundary lo hi)
               (define xs
                 (list -18446744073709551616 (sub1 lo) lo -1 0 1 hi (add1 hi)
                       18446744073709551616 (- lo) (- (add1 hi))
                       (+ (sub1 lo) 1) (- (add1 hi) 1)))
               (map (lambda (x) (map (lambda (y) (compare x y)) xs)) xs))
             (boundary -536870912 536870911)))
        (define wat (check-program work "integer-comparisons" program #f))
        (define body
          (car (string-split (cadr (string-split wat "(func $integer-compare/i32 ")) "(func ")))
        (check-false (string-contains? body "$nonzero-fixnum->bignum"))
        (check-true (string-contains? body "$bignum-compare/i32")))
      (test-case "two flonums and generic arithmetic fallbacks"
        (void (check-program work "arithmetic" arithmetic)))
      (test-case "bitwise operations preserve signed fixnum bits and mixed bignum results"
        (void (check-program work "bitwise-integers" bitwise-integers)))
      (test-case "unsigned state survives a non-tail recursion, fallback and sibling effects"
        (define program
          '(let ()
             (define count 0)
             (define (clear? bits pos) (not (bitwise-bit-set? bits pos)))
             (define (walk xs word)
               (cond
                 [(null? xs)
                  (list (= word #xffffffffffffffff) (= 1.0 word)
                        (bitwise-bit-set? word 63) (bitwise-bit-set? word 64)
                        (clear? word 0) (= word -1))]
                 [else
                  (define mask (car xs))
                  (set! count (add1 count))
                  (define child (walk (cdr xs) (bitwise-ior word mask)))
                  (cons (list (clear? word 63) (zero? (bitwise-and mask word))) child)]))
             (list (walk (list #x8000000000000000 #x7fffffffffffffff) 0)
                   (walk (list #x10000000000000000) #xffffffffffffffff)
                   (walk (list #x20000000 #x80000000 #x100000000) 1)
                   (walk (list 42) -1)
                   (walk (list -1) #x8000000000000000)
                   (walk (list 1) #x10000000000000000)
                   (walk (list 1) #x8000000000000000)
                   (walk (list 1) 0)
                   (with-handlers ([exn:fail:contract? (lambda (_) 'caught)])
                     (walk (list 1 #f) 0))
                   count)))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "recursive-word" "word-full") program split?))
          (for ([op '("bitwise-ior/2" "bitwise-disjoint?" "bitwise-bit-set?" "=/2")])
            (check-true (string-contains? wat (string-append "call $u64.$" op)) op))
          (check-equal? (length (regexp-match* #rx"[(]func [$]u64[.]unpack " wat)) 1)))
      (test-case "word equality takes priority over flonum guards only for the recursive state"
        (define program
          '(let ()
             (define (walk xs word limit)
               (if (null? xs)
                   (list (= word 1.0) (= 1.0 word) (< limit 3.125))
                   (walk (cdr xs) (bitwise-ior word (car xs)) limit)))
             (list (walk '(1) 0 2.5)
                   (walk '(1) #x8000000000000000 4)
                   (walk '(1) -2 1/2)
                   (walk '() 1.0 +nan.0))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "word-guards" "word-guards-full") program split?))
          (check-true (string-contains? wat "call $u64.$bitwise-ior/2 "))
          (check-true (string-contains? wat "call $u64.$=/2 "))
          (check-true (string-contains? wat "call $u64.$=/2.right "))
          (check-true (string-contains? wat "(f64.const 3.125)"))
          (check-true (string-contains? wat "f64.lt"))))
      (test-case "escaping word state still allows guarded flonum equality"
        (define wat
          (check-program work "escaping-word-comparison"
            '(let ()
               (define (walk xs word)
                 (if (null? xs)
                     (list word (= word 1.0))
                     (walk (cdr xs) (bitwise-ior word (car xs)))))
               (list (walk '(1) 0) (walk '(2) #x8000000000000000) (walk '() 1.0)))))
        (check-false (string-contains? wat "$u64.unpack"))
        (check-true (string-contains? wat "f64.eq")))
      (test-case "word updates work in either operand order and outside the last argument"
        (define program
          '(let ()
             (define (toggle word xs)
               (if (null? xs)
                   (= word 1)
                   (toggle (bitwise-xor (car xs) word) (cdr xs))))
             (define (retain word xs)
               (if (null? xs)
                   (bitwise-bit-set? word 63)
                   (retain (bitwise-and word (car xs)) (cdr xs))))
             (list (toggle #x8000000000000000 (list #x8000000000000000 1))
                   (toggle -1 (list -2))
                   (retain #xffffffffffffffff (list #x8000000000000000 -1))
                   (retain #xffffffffffffffff (list 1))
                   (with-handlers ([exn:fail:contract? (lambda (_) 'caught)])
                     (toggle 1 (list #f))))))
        (define wat (check-program work "recursive-word-order" program))
        (check-true (string-contains? wat "call $u64.$bitwise-xor/2.right"))
        (check-true (string-contains? wat "call $u64.$bitwise-and/2")))
      (test-case "escaping state and effectful bit-test wrappers keep the ordinary entry"
        (define program
          '(let ()
             (define calls 0)
             (define (test bits pos)
               (set! calls (add1 calls))
               (not (bitwise-bit-set? bits pos)))
             (define (walk xs word)
               (if (null? xs) (test word 63)
                   (walk (cdr xs) (bitwise-ior word (car xs)))))
             (define (escape xs word)
               (if (null? xs) (lambda () word)
                   (escape (cdr xs) (bitwise-ior word (car xs)))))
             (list (walk (list 1) 0) calls ((escape (list 2 4) 1)))))
        (define wat (check-program work "escaping-word" program))
        (check-false (string-contains? wat "$u64.unpack")))
      (test-case "bitwise-and normalizes disjoint, short and sparse multi-limb results"
        ;; Compare every pair with Racket, including both signs around the fixnum
        ;; boundary, bit 31 of a limb, and runs of zero limbs above and below it.
        (define masks
          (cons 0 (for*/list ([bit '(0 28 29 30 31 32 49 50 63 64 96 128 257)]
                              [delta '(-1 0 1)]
                              [sign '(1 -1)])
                    (* sign (+ (arithmetic-shift 1 bit) delta)))))
        (define program
          `(let ([masks ',masks])
             (define (row x ys)
               (if (null? ys) '()
                   (cons (list (bitwise-and x (car ys))
                               (zero? (bitwise-and x (car ys))))
                         (row x (cdr ys)))))
             (map (lambda (x) (row x masks)) masks)))
        (define wat (check-program work "and-limbs" program))
        (check-true (string-contains? wat "call $bitwise-and/2 "))
        (check-true (string-contains? wat "call $bitwise-disjoint? ")))
      (test-case "disjointness respects argument order, errors and independent uses of the mask"
        (define program
          '(let ()
             (define trace 0)
             (define (record x) (set! trace (+ (* 10 trace) x)) x)
             (define (test x y) (zero? (bitwise-and x y)))
             (define (both x y)
               (let ([mask (bitwise-and x y)]) (list (zero? mask) mask)))
             (define (bad x y)
               (with-handlers ([exn:fail:contract? (lambda (_) 'invalid)]) (test x y)))
             (list (zero? (bitwise-and (record 1) (record 2))) trace
                   (test 1099511627776 549755813888) (both 1099511627777 549755813889)
                   (bad #f 0) (bad 0 'symbol)
                   (let ([zero? list]) (zero? (bitwise-and 3 2)))
                   (let ([bitwise-and +]) (zero? (bitwise-and 1 -1))))))
        (define wat (check-program work "disjoint" program))
        (check-equal? (length (regexp-match* #rx"[(]func [$]bitwise-disjoint[?] " wat)) 1)
        (define bounded
          (check-program work "small-and" '(let () (define (f n) (zero? (bitwise-and n 7))) (f 8))))
        (check-false (string-contains? bounded "$bitwise-disjoint?")))
      (test-case "nonnegative mask and byte bounds prove signed shifts fit"
        (define wat (check-program work "bounded-shifts" bounded-shifts))
        (check-regexp-match #rx"i32.shl [(]i32.const 2[)] [(]i32.shr_u " wat)
        (check-false (regexp-match? #rx"call [$]arithmetic-shift " wat)))
      (test-case "AND takes the tighter bound of either operand temporary"
        (define program
          '(let ()
             (define (bits x)
               (list (arithmetic-shift (bitwise-and x (bytes-ref #"\377" 0)) 21)
                     (arithmetic-shift (bitwise-and (bytes-ref #"\377" 0) x) 21)
                     (arithmetic-shift 1 (bitwise-and (bytes-ref #"a" 0) (bitwise-and x 7)))
                     (arithmetic-shift 1 (bitwise-and (bitwise-and x 0) (bytes-ref #"a" 0)))))
             (map bits '(-1099511627777 -1 0 7 255 256 536870913))))
        (define wat (check-program work "bounded-and" program))
        (check-false (regexp-match? #rx"call [$]arithmetic-shift " wat)))
      (test-case "bounded leaf results justify zero tests and signed complements"
        (define program
          '(let ()
             (define (flag n) (arithmetic-shift 2 (bitwise-and n 3)))
             (define (bits n)
               (list (zero? (bitwise-and 8 (flag n)))
                     (zero? (bitwise-not (flag n)))
                     (bitwise-and (bitwise-not (flag n)) 255)
                     (arithmetic-shift 16 (bitwise-not (flag n)))))
             (list (bits -1) (bits 536870912) (bits 2)
                   (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (bits #f)))))
        (define wat (check-program work "bounded-leaf" program))
        (check-false (regexp-match? #rx"call [$]zero[?] " wat))
        (check-false (regexp-match? #rx"call [$]bitwise-not " wat))
        (check-regexp-match #rx"call [$]arithmetic-shift " wat))
      (test-case "unknown returns and out-of-range shifts preserve generic zero tests"
        (define wat
          (check-program work "unknown-leaf"
            '(let ()
               (define (big n) (arithmetic-shift 1 (bitwise-and n 31)))
               (define (mixed x) (if x (bitwise-and x 7) 0.0))
               (list (zero? (big 29)) (zero? (mixed #f)) (zero? (mixed 42))))))
        (check-regexp-match #rx"call [$]zero[?] " wat)
        (check-false (integer-result-fact 'arithmetic-shift 1 29))
        (check-equal? (integer-result-fact 'arithmetic-shift 1 28) 268435456)
        (check-false (operand-limit '(local.get $x) (hasheq '$x 'signed-fixnum))))
      (test-case "unproven shifts retain overflow, sign and mutation semantics"
        (define wat (check-program work "unbounded-shifts" unbounded-shifts))
        (check-equal? (length (regexp-match* #rx"call [$]arithmetic-shift " wat)) 5))
      (test-case "guarded bitwise operations preserve bignums, signed shifts and evaluation order"
        (define wat (check-program work "guarded-bits" guarded-bits))
        (check-regexp-match #rx"i32.shr_s [(]i31.get_s .*[(]i32.const 30[)]" wat)
        (check-regexp-match #rx"i32.xor [(]i31.get_s " wat)
        (check-regexp-match #rx"i32.or [(]i32.const -32[)]" wat)
        (check-regexp-match #rx"i32.and [(]i31.get_s [(]ref.cast .*[(]i31.get_s " wat))
      (test-case "only a single unknown plain local can require a bitwise guard"
        (define call '(call $bitwise-and/2 (local.get $x) (local.get $y)))
        (check-equal? (specialize-bitwise call (hasheq)) call)
        (define guarded (specialize-bitwise call (hasheq '$x 255)))
        (check-equal? (length (regexp-match* #rx"ref.test " (format "~s" guarded))) 1)
        (check-equal? (last guarded) `(else ,call))
        (check-false (regexp-match? #rx"ref.test " (format "~s" (specialize-bitwise call (hasheq '$x 255 '$y 0)))))
        (for ([form '((call $bitwise-not (call $read))
                      (call $bitwise-xor/2 (global.get $x) (ref.i31 (i32.const 2)))
                      (call $bitwise-ior/2 (local.get $x) (ref.i31 (i32.const 31)))
                      (call $arithmetic-shift (local.get $x) (ref.i31 (i32.const 2))))])
          (check-equal? (specialize-bitwise form (hasheq)) form)))
      (test-case "byte loops check the array and index but reuse a masked byte proof"
        (define wat (check-program work "byte-loop" byte-loop))
        (check-equal? (length (regexp-match* #rx"block [$]byte-ok " wat)) 3)
        (check-regexp-match #rx"array.get_u [$]I8Array " wat)
        (check-regexp-match #rx"array.set [$]I8Array " wat)
        (check-regexp-match #rx"struct.get [$]Bytes [$]immutable " wat)
        (check-false (regexp-match? #rx"br_if [$]byte-slow [(]i32.gt_u " wat)))
      (test-case "byte access guards preserve effects, mutable bindings and unsigned byte values"
        (define program
          '(let ()
             (define history '())
             (define (mark id v) (set! history (cons id history)) v)
             (define (fill a x)
               (let loop ([i 0] [r 0])
                 (if (= i 2)
                     (list r history)
                     (begin
                       (bytes-set! (mark 1 a) (mark 2 i) (mark 3 x))
                       (let ([v (bytes-ref a i)])
                         (set! a (make-bytes 2 0))
                         (loop (+ i 1) (+ r v)))))))
             (map (lambda (x) (fill (make-bytes 2 0) x)) '(0 127 128 255))))
        (define wat (check-program work "byte-effects" program))
        (check-regexp-match #rx"br_if [$]byte-slow [(]i32.gt_u " wat)
        (check-regexp-match #rx"call [$]bytes-set! " wat))
      (test-case "byte guards keep the runtime call for unstable or invalid operands"
        (for ([form '((call $bytes-ref (call $get) (local.get $i))
                      (call $bytes-ref (local.get $b) (ref.i31 (i32.const -2)))
                      (call $bytes-set! (local.get $b) (local.get $i) (call $get))
                      (call $bytes-set! (local.get $b) (local.get $i) (ref.i31 (i32.const 512))))])
          (check-equal? (specialize-byte-access form (hasheq) (make-hasheq) form) form)))
      (test-case "the byte access limit counts distinct sites and keeps helpers generic"
        (define used (make-hasheq))
        (define read '(call $bytes-ref (local.get $b) (local.get $i)))
        (define write '(call $bytes-set! (local.get $b) (local.get $i) (local.get $v)))
        (define bounds (hasheq '$i 7 '$v 255))
        (for* ([pass (in-range 2)] [site '(first second third)])
          (check-equal? (car (specialize-byte-access read bounds used site)) 'block))
        (check-equal? (byte-access-helpers used) '())
        (check-equal? (cadr (specialize-byte-access write bounds used 'fourth)) '$byte-write)
        (define helpers (byte-access-helpers used))
        (check-equal? (map cadr helpers) '($byte-write))
        (check-regexp-match #rx"i32.gt_u " (format "~s" helpers))
        (check-regexp-match #rx"ref.test [(]ref i31[)] [(]local.get [$]i[)]" (format "~s" helpers)))
      (test-case "many byte accesses share one checked reader and writer"
        (define wat (check-program work "shared-bytes" many-byte-accesses))
        (check-equal? (length (regexp-match* #rx"block [$]byte-ok " wat)) 5)
        (for ([name '("byte-read" "byte-write")])
          (check-equal? (length (regexp-match* (regexp (string-append "func [$]" name " ")) wat)) 1)
          (check-regexp-match (regexp (string-append "call [$]" name " ")) wat)))
      (test-case "arithmetic shifts saturate right counts and promote left overflow"
        (void (check-program work "integer-shifts" integer-shifts)))
      (test-case "modulo preserves divisor sign, fixnum boundaries and generic fallbacks"
        (void (check-program work "moduli" moduli)))
      (test-case "checked loop comparisons and increment preserve numeric fallbacks"
        (define wat (check-program work "integer-loop" integer-loop))
        (for ([name '("eq" "lt" "le" "gt" "ge" "inc")])
          (define pattern (regexp (string-append "[(]func [$]loop-fx-" name " ")))
          (check-equal? (length (regexp-match* pattern wat)) 1 name))
        (check-equal? (length (regexp-match* #rx"call [$]loop-fx-inc " wat)) 2))
      (test-case "only integer uses of the sum or both operands justify guarded addition"
        ;; guarded? : datum? ... -> boolean?
        ;;   Check both the selected call and demand for the shared helper.
        (define (guarded? . body)
          (define used (make-hasheq))
          (define wat
            (optimize-numeric-loop
             `(loop $l (call $vector-ref (local.get $v) (local.get $i)) ,@body)
             used make-hasheq gensym))
          (define found? (regexp-match? #rx"call [$]loop-fx-add " (format "~s" wat)))
          (check-equal? found? (hash-has-key? used '$loop-fx-add))
          found?)
        (define sum '(local.set $s (call $+/2 (local.get $i) (local.get $j))))
        (define read '(call $vector-ref (local.get $v) (local.get $s)))
        (define shift '(call $arithmetic-shift (local.get $j) (ref.i31 (i32.const -6))))
        (check-true (guarded? sum read))
        (check-true (guarded? sum shift))
        (check-true (guarded? shift '(return_call $+/2 (local.get $j) (local.get $i))))
        (check-false (guarded? sum))
        (check-false (guarded? sum '(call $vector-set! (local.get $v) (local.get $i) (local.get $s))))
        (check-false (guarded? sum '(local.set $s (local.get $k)) read))
        (check-false (guarded? '(local.set $s (call $+/2 (local.get $i) (call $effect))) read))
        (parameterize ([current-debug-allocations? #t]) (check-false (guarded? sum read)))
        (parameterize ([current-debug-procedures? #t]) (check-false (guarded? sum shift))))
      (test-case "flonum seeds override index hints on either operand in vector loops"
        (for ([seed '($a $b $unrelated)])
          (define used (make-hasheq))
          (define body
            '(loop $again
               (local.set $s (call $+/2 (local.get $a) (local.get $b)))
               (call $vector-ref (local.get $v) (local.get $s))))
          (define initial
            `((local.set ,seed (struct.new $Flonum (i32.const 0) (f64.const 0.0)))))
          (optimize-numeric-loop body used make-hasheq gensym initial)
          (check-equal? (hash-has-key? used '$loop-fx-add) (eq? seed '$unrelated))))
      (test-case "an optional index use keeps generic addition on overflow and type misses"
        (define program
          '(let ()
             (define (sum x y index?)
               (let loop ([i 0] [a x])
                 (if (= i 2) a
                     (let ([s (+ a y)])
                       (loop (+ i 1) (if index? (vector-ref '#(2 1 0) s) s))))))
             (define (probe x y index?)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                 (sum x y index?)))
             (list (probe 0 1 #t) (probe 0 4 #t) (probe 10 -3 #f)
                   (probe 536870911 1 #f) (probe -536870912 -1 #f)
                   (probe 1152921504606846976 2 #f) (probe 1/2 3 #f)
                   (probe 1.5 2 #f) (probe #f 2 #f) (probe 1 'bad #f))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "sum-index" "sum-index-full") program split?))
          (check-regexp-match #rx"call [$]loop-fx-add " wat)
          (check-equal? (length (regexp-match* #rx"func [$]loop-fx-add " wat)) 1)))
      (test-case "strided counters preserve the final value and overflowing last step"
        (define program
          '(let ()
             (define (end start limit step)
               (let loop ([i start])
                 (if (< i limit) (loop (+ i step)) i)))
             (define (probe a b c)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (end a b c)))
             (list (end 2 17 4) (end 0 1 5) (end 2 2 0)
                   (end 536870910 536870911 7) (end 536870909 536870911 1)
                   (end -10 3 2) (end 1 8 1/2) (end 1.5 2.5 2.0)
                   (end 8 5 'unused) (probe 0 1 #f) (probe #f 4 1) (probe 0 #f 1))))
        (define wat (check-program work "strided-end" program))
        (check-regexp-match #rx"loop [$]stride[.]next" wat)
        (check-regexp-match #rx"call [$][+]/2 " wat))
      (test-case "unboxed byte loops accept pure leaves and signed masks"
        (define program
          '(let ()
             (define (flag bit) (arithmetic-shift 1 (bitwise-and bit 7)))
             (define (clear a start n step)
               (let loop ([i start])
                 (when (< i n)
                   (let ([k (arithmetic-shift i -3)])
                     (bytes-set! a k (bitwise-and (bytes-ref a k) (bitwise-not (flag i)))))
                   (loop (+ i step)))))
             (define b (make-bytes 4 255))
             (clear #f 4 4 #f)
             (clear b 1 32 3)
             (list (bytes-ref b 0) (bytes-ref b 1) (bytes-ref b 2) (bytes-ref b 3))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "mask-loop" "mask-full") program split?))
          (check-regexp-match #rx"loop [$]stride[.]next" wat)
          (define hot (regexp-match #px"loop [$]stride[.]next.*?br [$]stride[.]next" wat))
          (check-not-false hot)
          (check-regexp-match #rx"array[.]set [$]I8Array" (car hot))
          (check-equal? (length (regexp-match* #rx"array[.]len" (car hot))) 1)
          (check-false (regexp-match? #rx"ref[.]test|[$]immutable|i31[.]get|i32[.]gt_u" (car hot)))))
      (test-case "distinct buffers and indices keep independent bounds checks"
        (define wat
          (check-program work "distinct-checks"
            '(let ()
               (define (copy! src dst n)
                 (let loop ([i 0])
                   (when (< i n)
                     (bytes-set! dst i (bitwise-xor (bytes-ref src i) (bytes-ref src (+ i 1))))
                     (loop (+ i 1)))))
               (define (probe src dst n)
                 (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                   (copy! src dst n) 'ok))
               (define a (bytes 2 4 8 16))
               (define b (bytes 0 0))
               (list (probe a b 3) (bytes-ref b 0) (bytes-ref b 1)
                     (probe a a 4) (bytes-ref a 2) (bytes-ref a 3)
                     (probe #"abcd" b 2) (probe a #"ab" 2)
                     (probe 'unused 'unused 0)))))
        (define hot (regexp-match #px"loop [$]stride[.]next.*?br [$]stride[.]next" wat))
        (check-not-false hot)
        (check-equal? (length (regexp-match* #rx"array[.]len" (car hot))) 3))
      (test-case "a failed guard retries only the current iteration before the store"
        (define wat
          (check-program work "retry-byte"
            '(let ()
               (define (add! b n delta)
                 (let loop ([i 0])
                   (if (>= i n) i
                       (begin
                         (bytes-set! b i (+ (bytes-ref b i) delta))
                         (loop (+ i 1))))))
               (define (update b n delta)
                 (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                   (add! b n delta)))
               (define b (bytes 8 9 10))
               (list (update b 4 1) (bytes-ref b 0) (bytes-ref b 2)
                     (update b 3 246) (bytes-ref b 0) (bytes-ref b 1)
                     (update b 1 536870911) (update b 2 -300)
                     (update b 2 #f) (update #f 2 1) (update #"abc" 2 1)
                     (update #f 0 #f)))))
        (check-regexp-match #rx"loop [$]stride[.]next" wat))
      (test-case "a helper with observable effects stays on the ordinary path"
        (define wat
          (check-program work "effectful-byte"
            '(let ()
               (define b (make-bytes 4))
               (define calls 0)
               (define (value i) (set! calls (+ calls 1)) (bitwise-and i 7))
               (let loop ([i 0])
                 (when (< i 4)
                   (bytes-set! b i (value i))
                   (loop (+ i 1))))
               (list calls (bytes-ref b 3)))))
        (check-false (regexp-match? #rx"loop [$]stride[.]next" wat)))
      (test-case "scans join the work arm once and preserve carried values on guard failure"
        (define program
          '(let ()
             (define (scan b start end)
               (let loop ([i start] [result '()])
                 (if (>= i end) result
                     (if (zero? (bytes-ref b i))
                         (loop (+ i 1) result)
                         (begin
                           (bytes-set! b i (+ (bytes-ref b i) 1))
                           (loop (+ i 1) (cons i result)))))))
             (define (count v start end)
               (let loop ([i start] [hits 536870910])
                 (if (< i end)
                     (if (vector-ref v i) (loop (+ i 1) (+ hits 1)) (loop (+ i 1) hits))
                     hits)))
             (define (probe f b i n)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (f b i n)))
             (define b (bytes 0 0 2 0 3 0))
             (list (probe scan #f 0 0) (probe scan b 0 7)
                   (bytes-ref b 2) (bytes-ref b 4)
                   (probe scan (bytes 0 0 7 0 1 0 5 0) 0 8)
                   (probe scan (bytes 1 2 3 4 5) 0 5)
                   (probe scan #"abc" 0 3) (probe scan #f 0 2)
                   (probe scan b -1 4) (probe scan b 1/2 4)
                   (probe count '#(#f #f 0 hi #f 9) 0 6)
                   (probe count '#(#f #f) 0 3) (probe count #f 2 1))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "scan" "scan-full") program split?))
          (check-equal? (length (regexp-match* #rx"block [$]scan[.]found" wat)) 2)
          ;; Each work arm has both a fast and an ordinary predecessor.
          (check-equal? (length (regexp-match* #rx"br [$]scan[.]found" wat)) 4)))
      (test-case "a scan can return a value or finish in effect position"
        (define wat
          (check-program work "scan-exit"
            '(let ()
               (define (search v n a)
                 (let loop ([i 0] [answer a])
                   (if (< i n)
                       (if (vector-ref v i) (cons i answer) (loop (+ i 1) answer))
                       answer)))
               (define (update v n)
                 (let loop ([i 0] [j 0])
                   (when (< i n)
                     (if (vector-ref v i)
                         (begin (vector-set! v i j) (loop (+ i 1) (+ j 1)))
                         (loop (+ i 1) j))))
                 v)
               (list (search '#(#f #f a) 3 '(found)) (search '#(#f #f) 2 '(none))
                     (update (vector #f #t #f #t #t) 5)))))
        (check-equal? (length (regexp-match* #rx"block [$]scan[.]found" wat)) 2))
      (test-case "scans reject live predicate bindings and effectful tests"
        (define wat
          (check-program work "no-scan"
            '(let ()
               (define (collect b n)
                 (let loop ([i 0] [r '()])
                   (if (>= i n) r
                       (let ([v (bytes-ref b i)])
                         (if (zero? v) (loop (+ i 1) r) (loop (+ i 1) (cons v r)))))))
               (define calls 0)
               (define (tick i) (set! calls (+ calls 1)) (bitwise-and i 1))
               (define (run n)
                 (let loop ([i 0] [k 0])
                   (if (>= i n) k
                       (if (zero? (tick i)) (loop (+ i 1) k) (loop (+ i 1) (+ k 1))))))
               (list (collect (bytes 0 3 0 5) 4) (run 6) calls))))
        (check-false (regexp-match? #rx"block [$]scan[.]found" wat)))
      (test-case "guarded vector writes preserve identity and committed stores on a miss"
        (define program
          '(let ()
             (define (fill v start end step value)
               (let loop ([i start])
                 (if (>= i end) i
                     (begin
                       (vector-set! v i value)
                       (loop (+ i step))))))
             (define (probe v start end step value)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                 (fill v start end step value)))
             (define v (make-vector 5 'old))
             (define obj (vector 42))
             (list (probe v 0 7 2 obj) (eq? (vector-ref v 4) obj)
                   (eq? (vector-ref v 0) obj) (vector-ref v 1)
                   (probe v 1 4 #f 'new) (vector-ref v 1)
                   (probe v 2 4 536870911 'big) (vector-ref v 2)
                   (probe '#(a b) 0 2 1 'bad) (probe 'bad 0 2 1 #t)
                   (probe v -1 2 1 #t) (probe v 1/2 4 1 #t)
                   (probe 'bad 4 4 #f #f) (probe '#() 3 0 0 #f))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "fill" "fill-full") program split?))
          (define hot (regexp-match #px"loop [$]stride[.]next.*?br [$]stride[.]next" wat))
          (check-not-false hot)
          (check-regexp-match #rx"array[.]set [$]Array" (car hot))
          (check-false (regexp-match? #rx"call |ref[.]test|[$]immutable" (car hot)))))
      (test-case "vector stores re-tag the advancing counter and computed signed words"
        (define wat
          (check-program work "store-words"
            '(let ()
               (define (indices v n)
                 (let loop ([i 0])
                   (when (< i n)
                     (vector-set! v i i)
                     (loop (+ i 1)))))
               (define (negative v n)
                 (let loop ([i 1])
                   (when (< i n)
                     (vector-set! v i (bitwise-not i))
                     (loop (+ i 2)))))
               (define (clear v n)
                 (let loop ([i 0])
                   (when (< i n)
                     (vector-set! v i #f)
                     (loop (+ i 3)))))
               (define v (make-vector 9))
               (indices v 9)
               (negative v 9)
               (clear v 9)
               v)))
        (check-equal? (length (regexp-match* #rx"loop [$]stride[.]next" wat)) 3))
      (test-case "a changing stride must not be hoisted"
        (define wat
          (check-program work "changing-step"
            '(let loop ([i 1]) (if (< i 12) (loop (+ i i)) i))))
        (check-false (regexp-match? #rx"loop [$]stride[.]next" wat)))
      (test-case "multiple back edges share a checked decrement with overflow fallback"
        (define wat (check-program work "countdown" countdown-loop))
        (check-equal? (length (regexp-match* #rx"[(]func [$]loop-fx-dec " wat)) 1)
        (check-equal? (length (regexp-match* #rx"[(]call [$]loop-fx-dec " wat)) 1)
        (check-equal? (length (regexp-match* #rx"[(]call [$]loop-zero " wat)) 1))
      (test-case "nested imperative and functional loops share their countdown helpers"
        (define kernel (file->list (build-path repo "benchmarks/closures/kernels/nestedloop.sch")))
        (define wat
          (check-program work "nested-countdown"
            `(let () ,@kernel (list (imperative-loops 3) (functional-loops 3)))))
        (check-equal? (length (regexp-match* #rx"[(]func [$]loop-fx-dec " wat)) 1)
        (check-equal? (length (regexp-match* #rx"[(]call [$]loop-fx-dec " wat)) 12)
        (check-equal? (length (regexp-match* #rx"[(]func [$]loop-zero " wat)) 1)
        (check-equal? (length (regexp-match* #rx"[(]call [$]loop-zero " wat)) 12))
      (test-case "countdown guards check each new value independently"
        (define wat
          (check-program work "countdown-change"
            '(let ()
               (define (run next)
                 (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                   (let loop ([n 2] [first? #t])
                     (cond
                       [(zero? n) n]
                       [first? (loop next #f)]
                       [else (loop (- n 1) #f)]))))
               (list (run 3) (run 2.0) (run -0.0) (run #f)))))
        (check-regexp-match #rx"[(]call [$]loop-zero " wat))
      (test-case "countdown specialization requires a shared local and enough loop control flow"
        (define test '(call $zero? (local.get $n)))
        (define step '(call $-/2 (local.get $n) (ref.i31 (i32.const 2))))
        (for ([body (in-list
                     `((loop $l ,test ,step (br $l))
                       (loop $l ,test ,step (block $exit (br $exit)) (br $l))
                       (loop $l ,test ,step (call $+/2 (local.get $i) (ref.i31 (i32.const 2))) (br $l))
                       (loop $l (call $zero? (local.get $i)) ,step (loop $inner (br $inner)))
                       (loop $l ,test (call $-/2 (local.get $n) (ref.i31 (i32.const 4)))
                             (loop $inner (br $inner)))))])
          (define used (make-hasheq))
          (optimize-numeric-loop body used make-hasheq gensym)
          (check-false (hash-has-key? used '$loop-fx-dec))
          (check-false (hash-has-key? used '$loop-zero))))
      (test-case "a plain comparison alone does not request an integer helper"
        (define body '(return_call $=/2 (local.get $x) (local.get $y)))
        (define used (make-hasheq))
        (check-equal? (optimize-numeric-loop body used make-hasheq gensym) body)
        (check-equal? (numeric-loop-helpers used) '()))
      (test-case "a floating-point bound cannot use a fixnum helper"
        (define body
          '(block (local.set $i (call $+/2 (local.get $i) (ref.i31 (i32.const 2))))
                  (return_call $>/2 (local.get $x) (struct.new $Flonum (i32.const 0) (f64.const 16.0)))))
        (define used (make-hasheq))
        (define result (optimize-numeric-loop body used make-hasheq gensym))
        (check-equal? (caddr result) (caddr body))
        (check-equal? (hash-keys used) '($loop-fx-inc)))
      (test-case "public vector reads and writes preserve signed indices and contract errors"
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "vectors" "vectors-full") vectors split?))
          (check-false (regexp-match? #rx"[(]func [$]loop-" wat))
          (unless split?
            (check-regexp-match #rx"return_call [$]vector-ref/i32 " wat)
            (check-regexp-match #rx"return_call [$]vector-set!/i32 " wat))))
      (test-case "dynamic vector indices share a checked signed i32 core"
        (define program
          '(let ()
             (define (access v k)
               (let loop ([i 0])
                 (if (= i 1)
                     (list (vector-ref v k) (void? (vector-set! v k 'changed)) (vector-ref v k))
                     (loop (+ i 1)))))
             (define (try v k)
               (with-handlers ([exn:fail:contract? (lambda (_) 'caught)]) (access v k)))
             (list (map (lambda (k) (try (vector 1 4) k))
                        '(0 1 -1 2 -536870912 536870911 #f #\x 0.0 1/2 1099511627776))
                   (map (lambda (v) (try v 0)) (list (vector) '#(x y) #f 'bad)))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "indices" "indices-full") program split?))
          (for ([op '("vector-ref" "vector-set!")])
            (define core (string-append "$loop-" op "/i32"))
            (check-true (string-contains? wat (string-append "(return_call " core " ")))
            (define start (string-append "(func " core " (param $v (ref eq)) (param $idx i32)"))
            (check-true (string-contains? wat start))
            (define body (car (string-split (cadr (string-split wat start)) "(func ")))
            (check-false (string-contains? body "(ref.test (ref i31)"))
            (check-true (string-contains? body "(i32.lt_u (local.get $idx)"))
            (check-true (string-contains? body "(ref.i31 (i32.shl (local.get $idx)")))))
      (test-case "literal vector indices preserve signed bounds, writes and operand order"
        (define program
          '(let ()
             (define seen '())
             (define (log n x) (set! seen (cons n seen)) x)
             (define (protect f)
               (with-handlers ([exn:fail:contract? (lambda (_) 'caught)]) (f)))
             (define (read0 v)
               (let loop ([i 0])
                 (if (= i 1) (vector-ref v 0) (loop (+ i 1)))))
             (define (write1 v)
               (let loop ([i 0])
                 (if (= i 1) (vector-set! (log 'vec v) 1 (log 'value 'changed))
                     (loop (+ i 1)))))
             (define (access v)
               (list (protect (lambda () (read0 v)))
                     (protect (lambda () (void? (write1 v))))
                     (protect (lambda () (vector-ref v -1)))
                     (protect (lambda () (vector-ref v 536870911)))
                     (protect (lambda () (vector-set! v -536870912 8)))
                     (protect (lambda () (vector-ref v 1))) v))
             (list (map access (list (vector 'x 'y) (vector 'x) (vector) '#(x y) #f 'bad))
                   seen)))
        (define wat (check-program work "literal-indices" program))
        (check-false (regexp-match? #rx"[(]func [$]loop-vector-(ref|set!) " wat))
        (check-regexp-match #rx"return_call [$]loop-vector-ref/i32 [(]local.get [^)]*[)] [(]i32.const 0[)]" wat)
        (check-regexp-match #rx"return_call [$]loop-vector-set!/i32 [(]local.get [^)]*[)] [(]i32.const 1[)]" wat))
      (test-case "only canonical complete vector calls bypass the tagged entry"
        (define helpers (numeric-loop-helpers (hasheq '$vector-ref #t '$vector-set! #t)))
        (define read '(call $loop-vector-ref (local.get $v) (ref.i31 (i32.const -1073741824))))
        (define raw  '(call $loop-vector-ref/i32 (local.get $v) (i32.const -536870912)))
        (define write `(return_call $loop-vector-set! ,read (ref.i31 (i32.const 1073741822)) ,read))
        (define store `(return_call $loop-vector-set!/i32 ,raw (i32.const 536870911) ,raw))
        (define other
          `((call $loop-vector-ref)
            (call $loop-vector-set! (local.get $v) (ref.i31 (i32.const 0)))
            (call $vector-ref (local.get $v) (ref.i31 (i32.const 0)))
            ,@(for/list ([tag '(1 -1 1073741824 -1073741826 2.0)])
                `(call $loop-vector-ref (local.get $v) (ref.i31 (i32.const ,tag))))))
        (define forms (specialize-vector-indices helpers (list write) (cons read other)))
        (check-equal? (cadr forms) (list store))
        (check-equal? (caddr forms) (cons raw other))
        (check-equal? (specialize-vector-indices '() '() (list write)) (list '() '() (list write)))
        (for ([debug (list current-debug-allocations? current-debug-procedures?)])
          (parameterize ([debug #t])
            (check-equal? (specialize-vector-indices helpers '() (list read))
                          (list helpers '() (list read))))))
      (test-case "only fully bypassed private vector wrappers disappear"
        (define helpers (numeric-loop-helpers (hasheq '$vector-ref #t '$vector-set! #t)))
        (define read '(return_call $loop-vector-ref (local.get $v) (ref.i31 (i32.const 0))))
        (define write '(call $loop-vector-set! (local.get $v) (ref.i31 (i32.const 2)) (local.get $x)))
        (define dynamic '(call $loop-vector-ref (local.get $v) (local.get $i)))
        (define worker `(func $worker ,read))
        ;; names : list? list? -> (listof symbol?)
        ;;   Include surviving late uses and verify stable definition order.
        (define (names modules entry)
          (map cadr (car (specialize-vector-indices (cons worker helpers) modules entry))))
        (define cores '($loop-vector-ref/i32 $loop-vector-set!/i32))
        (check-equal? (names (list write) '()) (cons '$worker cores))
        (for ([use (list dynamic '(ref.func $loop-vector-ref) '(return_call $loop-vector-ref))])
          (check-equal? (names (list write) (list use)) (list* '$worker '$loop-vector-ref cores)))
        (check-equal? (names '((ref.func $loop-vector-set!)) (list write))
                      (list* '$worker '$loop-vector-set! cores))
        (check-equal? (names (list dynamic) (list write)) (list* '$worker '$loop-vector-ref cores)))
      (test-case "sharing flonum reads requires vector access and two arithmetic helpers"
        ;; check-reader : (listof symbol?) exact-nonnegative-integer? -> void?
        ;;   Check the definition and both operand reads for each eligible helper.
        (define (check-reader targets reads)
          (define used (for/hasheq ([target (in-list targets)]) (values target #t)))
          (define wat (format "~s" (numeric-loop-helpers used)))
          (check-equal? (length (regexp-match* #rx"[(]func [$]loop-fl-value " wat))
                        (if (zero? reads) 0 1))
          (check-equal? (length (regexp-match* #rx"[(]call [$]loop-fl-value " wat)) reads))
        (check-reader '($+/2 $-/2 $*/2) 0)
        (check-reader '($vector-ref $vector-set! $loop-fx-inc $</2) 0)
        (check-reader '($vector-ref $vector-set! $+/2) 0)
        (check-reader '($vector-ref $+/2 $-/2) 4)
        (check-reader '($vector-set! $-/2 $*/2) 4))
      (test-case "local helpers are shared by all eligible calls"
        (define wat (check-program work "numeric-loop" numeric-loop))
        (check-equal? (length (regexp-match* #rx"[(]call [$]loop-fl-value " wat)) 6)
        (for ([name '("fl-value" "fl-add" "fl-sub" "fl-mul" "vector-ref" "vector-set!")])
          (define pattern (regexp (string-append "[(]func [$]loop-" name " ")))
          (check-equal? (length (regexp-match* pattern wat)) 1 name)))
      (test-case "ordinary vector accesses reuse only helpers requested by loops"
        ;; Compile the non-loop functions first. Their reads and writes must
        ;; still use the same checked helpers, including the fallback cases.
        (define wat (check-program work "shared-vectors" `(list ,vectors ,numeric-loop)))
        (for ([name '("vector-ref" "vector-set!")])
          (define runtime (regexp (string-append "call [$]" name " ")))
          (define helper (regexp (string-append "call [$]loop-" name " ")))
          ;; Both invalid tags and failed core checks defer to the primitive.
          (check-equal? (length (regexp-match* runtime wat)) 2 name)
          (check-true (>= (length (regexp-match* helper wat)) 2) name)))
      (test-case "reuse only live reads in the same straight-line region"
        (check-equal? (count-reads '(local.set $alias (local.get $v))
                                   '(local.set $v (local.get $alias))) 1)
        (for ([barrier '((local.set $v (local.get $other))
                         (local.set $i (local.get $j))
                         (local.set $x (local.get $other))
                         (local.tee $x (local.get $other))
                         (if (local.get $condition) (then (nop)))
                         (call $unknown)
                         (call $vector-set! (local.get $a) (local.get $i) (local.get $x)))])
          (check-equal? (count-reads barrier) 2 (format "~s" barrier))))
      (test-case "writes through aliases and unknown callbacks invalidate reads"
        (void (check-program work "read-effects" read-effects)))
      (test-case "floating loop state keeps simultaneous updates and numeric fallbacks"
        (define wat (check-program work "floating-state" floating-state))
        (check-equal? (length (regexp-match* #rx"[(]loop [$][$]orbit[.]" wat)) 2)
        (check-true (regexp-match? #rx"[(]f64[.]gt " wat))
        ;; Only the fallback still calls the comparison and increment helpers.
        (for ([op '("eq" "inc")])
          (define pattern (regexp (string-append "[(]call [$]loop-fx-" op " ")))
          (check-equal? (length (regexp-match* pattern wat)) 1 op))
        (check-true (regexp-match? #rx"[(]i32[.]eq [(]local[.]get [^)]*[)] [(]i32[.]const 12[)]" wat)))
      (test-case "bounded counters preserve negative values, zero trips and fixnum overflow"
        (define wat (check-program work "induction" induction-boundaries))
        (for ([label '("negative" "upper" "empty" "beyond")])
          (define pattern (regexp (string-append "[(]loop [$][$]" label "[.]")))
          (check-equal? (length (regexp-match* pattern wat)) 2 label))
        ;; Three proved counters and one checked overflow case, each with a
        ;; checked fallback. Bound 536870911 must compare as an untagged i32.
        (check-equal? (length (regexp-match* #rx"[(]call [$]loop-fx-inc " wat)) 5)
        (check-true (regexp-match? #rx"[(]i32[.]eq [(]local[.]get [^)]*[)] [(]i32[.]const 536870911[)]" wat)))
      (test-case "ordinary counted loops retag callback arguments and preserve effect order"
        (define program
          '(let ()
             (define seen '())
             (define (record i) (set! seen (cons i seen)))
             (do ([i -2 (+ i 1)]) ((= i 3)) (record i))
             (do ([i 0 (+ i 1)]) ((= i 0)) (record i))
             (do ([i 536870909 (+ i 1)]) ((= i 536870911)) (record i))
             seen))
        (define wat (check-program work "integer-counted" program))
        (check-regexp-match #rx"[(]i32[.]eq [(]local[.]get [^)]+[)] [(]i32[.]const 536870911[)]" wat)
        (check-false (regexp-match? #rx"[(]func [$]loop-fx-(eq|inc) " wat)))
      (test-case "ordinary induction rejects hidden writes and preserves other callers' helpers"
        (define used (make-hasheq))
        (define effect '(drop (call $record (local.get $i))))
        ;; lower : datum? datum? symbol? -> datum?
        ;;   Exercise pre-helper induction and the checked fallback on a shared module.
        (define (lower step start label)
          (optimize-numeric-loop
           `(loop $again
              (local.set $t (call $=/2 (local.get $i) (ref.i31 (i32.const 6))))
              (if (ref.eq (local.get $t) (global.get $false))
                  (then (block ,step
                               (local.set $i (call $+/2 (local.get $i) (ref.i31 (i32.const 2))))
                               (br ,label)))
                  (else (drop (global.get $void)))))
           used make-hasheq (lambda (_) '$index) `((local.set $i ,start))))
        (define zero '(ref.i31 (i32.const 0)))
        (define fast (lower effect zero '$again))
        (check-equal? (car fast) 'block)
        (check-true (hash-empty? used))
        (for ([bad '((drop (call $record (local.tee $i (local.get $other))))
                     (drop (block (result (ref eq)) (br $again)))
                     (local.set $v (call $side (local.tee $i (local.get $other)))))])
          (check-equal? (car (lower bad zero '$again)) 'loop))
        (check-equal? (car (lower effect '(ref.i31 (i32.const 8)) '$again)) 'loop)
        (check-equal? (car (lower effect zero '$other)) 'loop)
        (for ([debug? (list current-debug-allocations? current-debug-procedures?)])
          (parameterize ([debug? #t]) (check-equal? (car (lower effect zero '$again)) 'loop)))
        (check-equal? (lower effect zero '$again) fast)
        (check-equal? (map cadr (numeric-loop-helpers used)) '($loop-fx-inc $loop-fx-eq)))
      (test-case "reject unsafe induction without changing the existing scalar loop"
        (define init '((local.set $i (ref.i31 (i32.const 0)))))
        (define compare '(local.set $test (call $loop-fx-eq (local.get $i) (ref.i31 (i32.const 8)))))
        (define advance '(local.set $next (call $loop-fx-inc (local.get $i))))
        (define update '(local.set $i (local.get $next)))
        (define private (hasheq '$test #t '$next #t '$copy #t))
        ;; rejected : list? list? list? -> void?
        ;;   Check both the proof and its lack of side effects on failure.
        (define (rejected initial prefix steps)
          (define body
            `(block ,@prefix
                    (if (ref.eq (local.get $test) (global.get $false))
                        (then (block ,@steps (br $again)))
                        (else (return (local.get $i))))))
          (define-values (entries result)
            (lower-bounded-induction body initial private
                                     (lambda (_) (fail "unexpected integer local"))))
          (check-equal? entries '())
          (check-eq? result body))
        (define steps (list advance update))
        (for ([seed '((local.get $unknown) (ref.i31 (i32.const 31)) (ref.i31 (i32.const 10)))])
          (rejected `((local.set $i ,seed)) (list compare) steps))
        (rejected init '((local.set $test (call $loop-fx-eq (local.get $i) (local.get $bound)))) steps)
        ;; The increment is in the false arm, which is reachable at i = 4.
        (rejected init '((local.set $test (call $loop-fx-lt (local.get $i) (ref.i31 (i32.const 8))))) steps)
        (rejected init '((local.set $test (call $loop-fx-eq (local.get $i) (ref.i31 (i32.const 31))))) steps)
        (rejected init (list compare '(local.set $test (local.get $unknown))) steps)
        (rejected init (list compare advance) (list update))
        (rejected init (list compare) (list advance '(local.set $copy (local.get $next)) update))
        (rejected init (list compare) (list advance '(local.set $next (local.get $unknown)) update))
        (rejected init (list compare) (list advance update advance update))
        (rejected init (list compare) '((local.set $i (local.get $unknown)))))
      (test-case "branch bounds remove only proven counter checks"
        (define program
          '(let ()
             (define (up start end)
               (let climb ([i start] [x 0])
                 (if (< i end) (climb (add1 i) (+ x i)) x)))
             (define (down start end)
               (let descend ([i start] [x 0])
                 (if (>= end i) x (descend (sub1 i) (+ x i)))))
             (list (up 536870909 536870911) (up 2 5) (up 3 4.5)
                   (down -536870910 -536870912) (down 3 0) (down 0 0))))
        (define wat (check-program work "bounded-up-down" program))
        (check-equal? (length (regexp-match* #rx"block [$]fx[.]slow" wat)) 2)
        (check-equal? (length (regexp-match* #rx"br_if [$]fx[.]recover" wat)) 2))
      (test-case "inclusive extreme endpoints still need checked steps"
        (define program
          '(let ()
             (define (up start)
               (let climb ([i start] [x 0])
                 (if (<= i 536870911) (climb (add1 i) (+ x 1)) x)))
             (define (down start)
               (let descend ([i start] [x 0])
                 (if (>= i -536870912) (descend (sub1 i) (+ x 1)) x)))
             (list (up 536870911) (down -536870912))))
        (define wat (check-program work "inclusive-extremes" program))
        (check-equal? (length (regexp-match* #rx"br_if [$]fx[.]recover" wat)) 4))
      (test-case "joint bounds justify narrowing a product and omitting recovery"
        (define program
          '(let ()
             (define (bounded n)
               (let step ([i n] [x 0])
                 (if (< i 0) x
                     (if (< i 100) (step (add1 i) (* i i)) x))))
             (list (bounded 2) (bounded 100) (bounded -1))))
        (define wat (check-program work "bounded-product" program))
        (check-true (string-contains? wat "block $fx.slow"))
        (check-false (string-contains? wat "$fx.recover")))
      (test-case "checked fixnum loops recover the current iteration on overflow"
        (define program
          '(let ()
             (define (sum n)
               (let down ([i n] [s 0])
                 (if (< i 0) s (down (- i 1) (+ i s)))))
             (define (subtract n x)
               (let diff ([i n] [s x])
                 (if (zero? i) s (diff (sub1 i) (- s i)))))
             (define (product n x)
               (let mul ([i n] [s x])
                 (if (= i 0) s (mul (- i 1) (* s i)))))
             (list (sum -1) (sum 0) (sum 32767) (sum 32768) (sum 40000)
                   (sum 4.5) (sum 5/2)
                   (subtract 4 -536870906) (subtract 3 -536870906)
                   (subtract 4 536870912) (product 12 1) (product 13 1)
                   (product 5 -500000000) (product 3 2.5))))
        (define wat (check-program work "checked-fixnums" program))
        (check-equal? (length (regexp-match* #rx"block [$]fx[.]recover" wat)) 3)
        (check-true (string-contains? wat "(br_if $fx.recover (i64.gt_u")))
      (test-case "effectful iterations cannot be replayed"
        (define program
          '(let ()
             (define calls 0)
             (define (count n)
               (let again ([i n] [s 536870906])
                 (set! calls (+ calls 1))
                 (if (= i 0) s (again (- i 1) (+ s i)))))
             (list (count 5) calls)))
        (define wat (check-program work "count-effects" program))
        (check-false (string-contains? wat "block $fx.recover")))
      (test-case "independent accumulators retain generic calls and box only at the exit"
        (define program
          '(let loop ([i 1] [sign -0.0] [sum 0.0] [roots 0.0] [power 0.0])
             (if (> i 5)
                 (list i (eqv? sign 0.0) sum roots power (eq? sum sum))
                 (let ([x (* i 1.0)])
                   (loop (+ i 1) (- sign) (+ sum (/ sign x))
                         (+ roots (/ 1.0 (sqrt i))) (+ power (expt 2.0 x)))))))
        (for ([split? '(#t #f)])
          (define wat (check-program work (if split? "mixed-split" "mixed-core") program split?))
          (check-regexp-match #rx"f64.sqrt [(]f64.convert_i32_s" wat)
          (check-regexp-match #rx"f64.neg [(]local.get [$][$]product" wat)
          (check-regexp-match #rx"call [$]expt " wat)
          (check-equal? (length (regexp-match* #rx"[(]loop [$][$]loop[.]" wat)) 1)))
      (test-case "exact roots, aliased updates and shared exits remain observable"
        (define program
          '(let loop ([i 1] [x 0.0] [y 1.0] [sum 0.0] [root 0.0])
             (if (>= i 5)
                 (list x y (eq? x y) sum root (exact? root))
                 (let ([next (+ x 0.5)])
                   (loop (+ i 1) next next (+ sum (/ 1.0 i)) (sqrt i))))))
        (define wat (check-program work "shared-state" program))
        (check-regexp-match #rx"call [$]sqrt " wat)
        (check-regexp-match #rx"f64.div [(]f64.const 1.0[)] [(]f64.convert_i32_s" wat))
      (test-case "loop proofs preserve exact zero, overflow, signed zeros and errors"
        (define program
          '(let ()
             (define (attempt f)
               (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (f)))
             (list (let zeros ([i 0] [s 1.0])
                     (if (> i 0) (exact? s) (zeros (+ i 1) (* s i))))
                   (let overflow ([i 536870911] [s 0.0])
                     (if (> i 536870911) (list i s) (overflow (+ i 1) (+ s (/ 1.0 i)))))
                   (let signs ([i 1] [s 0.0] [d -0.0])
                     (if (< i 2) (signs (+ i 1) (+ s (/ 1.0 d)) (- d)) (list s d)))
                   (attempt (lambda ()
                              (let fail ([i 1] [s 0.0] [d 1.0])
                                (if (= i 3) s (fail (+ i 1) (+ s (/ 1.0 d)) (- i i)))))))))
        (void (check-program work "mixed-boundaries" program)))
      (test-case "literal flonum seeds and fresh results stay scalar until return"
        (define program
          '(let ()
             (define (reduce n)
               (let reduce-fp ([i n] [s -0.0])
                 (if (< i 0.0) s (reduce-fp (- i 1.0) (+ s i)))))
             (define (scale n)
               (let scale-fp ([i n] [p 1.5])
                 (if (> i 0.0) (scale-fp (- i 1.0) (* p i)) p)))
             (list (reduce 4.25) (reduce 3) (eqv? -0.0 (reduce -1.0))
                   (scale 3.0) (scale +nan.0))))
        (define wat (check-program work "reduce-fp" program))
        (for ([label '("reduce-fp" "scale-fp")])
          (check-equal? (length (regexp-match* (regexp (string-append "[(]loop [$][$]" label "[.]")) wat)) 2))
        (check-true (string-contains? wat "(return (struct.new $Flonum (i32.const 0) (local.get"))
        (check-false (regexp-match? #rx"[(]func [$]loop-fl-" wat)))
      (test-case "a caller's box forwarded through a back edge cannot be reboxed"
        (define program
          '(let ()
             (define (previous a)
               (let remember ([x a] [last 0.0])
                 (if (< x 0.0) last (remember (- (* x 0.5) 1.0) x))))
             (define x (+ 0.25 0.5))
             (list (eq? x (previous x)) (previous 5.0))))
        (define wat (check-program work "returned-input" program))
        (check-equal? (length (regexp-match* #rx"[(]loop [$][$]remember[.]" wat)) 1))
      (test-case "returned and escaping loop values retain their boxes"
        (define wat (check-program work "observable-state" observable-state))
        (for ([label '("history" "observe")])
          (define pattern (regexp (string-append "[(]loop [$][$]" label "[.]")))
          (check-equal? (length (regexp-match* pattern wat)) 1 label)))
      (test-case "incomplete definitions and conflicting loop updates decline before allocating"
        (define product '(local.set $square (call $loop-fl-mul (local.get $x) (local.get $x))))
        (define update '(local.set $x (call $loop-fl-add (local.get $square) (local.get $x))))
        (define test '(ref.eq (local.get $flag) (global.get $false)))
        (define exact-zero '(ref.i31 (i32.const 0)))
        (for ([forms (in-list
                      (list
                       `((if ,test (then ,product) (else (return ,exact-zero))) ,update)
                       `((if ,test (then ,product) (else ,update)) ,update)
                       `(,product ,update (local.set $x ,exact-zero))
                       `(,product ,update (local.set $x (call $loop-fl-mul ,exact-zero (local.get $x))))
                       `(,product ,update (local.set $external (local.get $x)))
                       `(,product ,update (call $unknown (local.get $x)))
                       (cons product (for/list ([i (in-range 100)]) update))))])
          (define loop `(loop $again (result (ref eq)) (block ,@forms (br $again))))
          (check-eq? (specialize-flonum-loop loop '((local.set $x (local.get $a)))
                                              (hasheq '$square #t)
                                              (lambda (_) (fail "unexpected scalar local")))
                     loop)))
      (test-case "only single-use, loop-private, dominating products qualify"
        (check-equal? (raw-products '($p $q) '()) 2)
        (check-equal? (raw-products '($q) '()) 0)
        (for ([barrier '((local.set $save (local.get $p))
                         (local.set $p (local.get $x))
                         (call $unknown)
                         (if (local.get $flag) (then (nop))))])
          (check-equal? (raw-products '($p $q) (list barrier)) 0)))
      (test-case "products preserve rounding, signed zero, fallback and contracts"
        (define wat (check-program work "products" products))
        (check-equal? (length (regexp-match* #rx"[(]f64[.]mul " wat)) 4))
      (test-case "unboxed right operands preserve mixed arithmetic and aliased vector reads"
        (define wat (check-program work "butterflies" butterflies))
        (for ([op '("add" "sub")])
          (define name (string-append "[$]loop-fl-" op "[.]raw "))
          (for ([prefix '("func " "call ")])
            (check-equal? (length (regexp-match* (regexp (string-append "[(]" prefix name)) wat)) 1))))
      (test-case "only a private definition reaching one subtraction and one addition qualifies"
        (define rhs '(if (result (ref eq)) (local.get $guard)
                         (then (struct.new $Flonum (i32.const 0) (f64.add (local.get $p) (local.get $q))))
                         (else (call $fallback))))
        (define producer `(local.set $tmp ,rhs))
        (define copy '(local.set $t (local.get $tmp)))
        (define minus '(local.set $a (call $loop-fl-sub (local.get $x) (local.get $t))))
        (define plus '(local.set $b (call $loop-fl-add (local.get $y) (local.get $t))))
        (define escape '(call $save (local.get $t)))
        ;; lower : list? -> list?
        ;;   Register the same producer under different uses and control flow.
        (define (lower body)
          (specialize-arithmetic-calls
           `((func $f (result (ref eq)) (local $tmp (ref eq)) ,@body))
           (hasheq rhs #t)))
        (check-equal? (length (lower `(,producer ,copy ,minus ,plus))) 3)
        (for ([body (in-list
                     (list `(,producer ,copy ,minus ,plus ,escape)
                           `(,producer ,copy ,minus (local.set $t (local.get $z)) ,plus)
                           `(,producer ,copy ,minus (drop (local.tee $t (local.get $z))) ,plus)
                           `(,producer ,copy ,plus ,plus)
                           `(,producer ,copy ,minus ,plus ,plus)
                           `(,producer ,copy ,minus ,plus (local.set $t (local.get $z)) ,plus)
                           `((local $tmp.raw f64) ,producer ,copy ,minus ,plus)
                           `(,producer ,copy ,minus (if (local.get $flag) (then ,plus)))
                           `(,producer ,copy (local.set $saved (local.get $t)) ,minus ,plus
                              (return (local.get $saved)))
                           `((loop $l ,producer ,copy ,minus ,plus) ,escape)
                           `((loop $l ,escape ,producer ,copy ,minus ,plus (br $l)))))])
          (check-equal? (length (lower body)) 1)))
      (test-case "affine arithmetic preserves exact zero and signed fixnum conversion"
        (define wat (check-program work "affine" affine-values))
        (check-false (regexp-match? #rx"[$]mul-literal-" wat))
        (check-equal? (length (regexp-match* #rx"[(]f64[.]convert_i32_s " wat)) 3))
      (test-case "a user branch next to an affine fallback still specializes"
        (define program
          `(let ()
             (define (select flag x) (if flag x (* 1.25 x)))
             (list (select #f 4) (select #t 0) ,affine-values)))
        (define wat (check-program work "affine-and-literal" program))
        (check-true (regexp-match? #rx"call [$]mul-literal-left " wat))
        (check-false (regexp-match? #rx"[$]mul-literal-right " wat)))
      (test-case "a shared or non-private product must remain boxed"
        (define rhs
          '(block $anf-rhs-region (result (ref eq))
             (local.set $tmp (ref.i31 (i32.const 79)))
             (block (result (ref eq))
               (block (local.set $tmp (call $*/2 (local.get $i)
                                         (struct.new $Flonum (i32.const 0) (f64.const 0.5)))))
               (call $+/2 (struct.new $Flonum (i32.const 0) (f64.const 1.0)) (local.get $tmp)))))
        (for ([private (list (hasheq) (hasheq '$tmp #t))]
              [uses '(() ((call $capture (local.get $tmp))))])
          (void (optimize-numeric-loop
                 `(block (local.set $v ,rhs) ,@uses)
                 (make-hasheq) (lambda () private) (lambda (_) (fail "unexpected affine local"))))))
      (test-case "one shared f64 worker serves direct and checked entries"
        (define wat (check-program work "affine-calls" (affine-calls -0.5 0.125)))
        ;; Both the affine coordinates and the original boxed recurrence
        ;; contain literal products, all behind compiler-generated guards.
        (check-false (regexp-match? #rx"[$]mul-literal-" wat))
        (check-equal? (length (regexp-match* #rx"[(]func [^ ]+[.]scalar[.]f64 " wat)) 1)
        (check-equal? (length (regexp-match* #rx"[(]call [^ ]+[.]scalar[.]f64 " wat)) 1)
        (check-equal? (length (regexp-match* #rx"[(]return_call [^ ]+[.]scalar[.]f64 " wat)) 1)
        (check-equal? (length (regexp-match* #rx"[(]loop [$][$]recur[.]" wat)) 2))
      (test-case "local fast paths also link in a standalone module"
        (void (check-program work "standalone" `(list ,numeric-loop ,products ,floating-state
                                                      ,affine-values ,(affine-calls 3.0 +inf.0)
                                                      ,butterflies ,countdown-loop
                                                      ,bitwise-integers ,integer-shifts
                                                      ,bounded-shifts ,unbounded-shifts ,guarded-bits
                                                      ,byte-loop ,many-byte-accesses) #f))))
    (lambda () (delete-directory/files work))))
