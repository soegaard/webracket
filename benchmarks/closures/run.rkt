#lang racket/base

(require json racket/file racket/list racket/runtime-path racket/string racket/system rackunit
         ;; Track the language dependency even though the CLI loads it dynamically.
         (only-in webracket do)
         "../../pkgs/webracket-lib/compiler/cli-lib.rkt"
         (only-in "../../pkgs/webracket-lib/compiler/expander.rkt"
                  call-with-webracket-expansion-batch))

(provide selected-jobs native-requires prepare! compile! reader-job? call-with-webracket-expansion-batch)

(define-runtime-path here ".")
(define-runtime-path root "../..")

;; Both interpreters run the same non-tail countdown. Keep its depth small
;; enough for the Wasm stack and repeat the entire evaluation instead.
(define countdown
  '(let ([Y (lambda (m)
              ((lambda (f) (m (lambda (a) ((f f) a))))
               (lambda (f) (m (lambda (a) ((f f) a))))))])
     (let ([count (Y (lambda (count)
                       (lambda (n)
                         (if (zero? n) 0 (+ 1 (count (- n 1)))))))])
       (count 100))))

(struct job (name iterations setup expression) #:transparent)

(define original-jobs
  (list (job 'tak       8 '() '(tak 18 12 6))
        (job 'cpstak    8 '() '(cpstak 18 12 6))
        (job 'scheme-c2 500 '() `((comp ',countdown '()) '()))
        (job 'scheme-i2 500 '() `(interp ',countdown '()))
        (job 'lattice2  1 '() '(run))
        (job 'mazefun   50 '() '(make-maze 11 11))
        (job 'nfa       10000
             '((define input (string->list (string-append (make-string 133 #\a) "bc"))))
             '(recursive-nfa input))))

(define polynomial '(+ (* 3 x x) (* a x x) (* b x) 5))

(define jobs
  (append original-jobs
          (list (job 'deriv   10000 '() `(deriv ',polynomial))
                (job 'dderiv  10000 '() `(dderiv ',polynomial))
                (job 'nqueens    20 '() '(nqueens 8))
                (job 'earley      1 '() '(test 10))
                (job 'fft        10 '() '(fft-impulse)))))

(define extra-jobs
  (list (job 'graphs       1 '() '(length (fold-over-rdg 5 2 cons '())))
        (job 'paraffins   10 '() '(nb 17))
        (job 'quicksort    5 '() '(check-sort 4096))
        (job 'mbrot        1 '() '(mandelbrot 75))
        (job 'string-grow 10 '() '(grow-string 13))
        (job 'counters    20 '() '(counters 4096))))

(define takl-setup
  '((define x18 (listn 18))
    (define x12 (listn 12))
    (define x6 (listn 6))))

(define extended-jobs
  (list (job 'takl         8 takl-setup '(mas x18 x12 x6))
        (job 'triangle     1 '() '(triangle 22))
        (job 'lazy-sieve  20 '() '(prime-prefix 100))
        (job 'kd-tree     50 '() '(check-index))
        (job 'pnpoly    1000 '() '(pnpoly))
        (job 'matmul       5 '() '(check-product 32))))

(define mixed-jobs
  (list (job 'cps-fib      4 '() '(cps-fib 22))
        (job 'mperm        1 '() '(mperm '(1 2 3 4 5 6 7 8)))
        (job 'mergesort   20 '((define input (records 512))) '(check-merge input))
        (job 'simpson     10 '() '(check-integrals 128))
        (job 'range-query  2 '() '(range-query))
        (job 'stencil     20 '() '(stencil 4))))

(define diverse-jobs
  (list (job 'puzzle       5 '() '(puzzle))
        (job 'fannkuch     1 '() '(fannkuch 8))
        (job 'sparse-mv   32 '((define multiply (sparse-operator 32))) '(sparse-mv multiply 512))
        (job 'combinators  3 '((define input (words 7))) '(combinators input))
        (job 'scheduler    1 '() '(scheduler 64 1024))
        (job 'egcd         2 '() '(egcd 4096 30030))))

(define guest-setup
  '((define fib-value
      (evaluate '(lambda (x)
                   (if (< x 2) 1 (+ (fib (- x 1)) (fib (- x 2)))))))))

(define advanced-jobs
  (list (job 'takr2        8 '() '(tak 18 12 6))
        (job 'scheme-c     1 guest-setup '(evaluate '(fib 20)))
        (job 'scheme-i     1 guest-setup '(evaluate '(fib 20)))
        (job 'peval       10 '() '(check-peval))
        (job 'gcbench      1 '() '(gcbench 12))
        (job 'ray          1 '() '(render))))

(define boyer-source (build-path here "kernels" "nboyer.sch"))
(define language-jobs
  (list (job 'kanren       1 '() '(search-permutations))
        (job 'nboyer       1 '((define initialized (setup-boyer))) '(test-boyer 0))
        (job 'parsing      1 '() '(tree-size (parse-string input)))
        (job 'dynamic     60 '((define programs (inference-input))) '(infer-programs programs))
        (job 'simplex    250 '() '(simplex))
        (job 'transducers 80 '((define data (make-input 512))) '(run-pipelines data))))

;; Match cps-fib's recursion tree. The exact sum fits in a WebRacket fixnum.
(define numeric-jobs
  (list (job 'fib         4 '() '(fib 22))
        (job 'fibfp       4 '() '(fibfp 22.0))
        (job 'sum        20 '() '(sum 10000))
        (job 'sumfp      20 '() '(sumfp 10000.0))
        (job 'array1      1 '() '(array1 1000000))
        (job 'primes     10 '() '(primes 1000))))

;; Number the elements so the driver's result check distinguishes the two orders.
(define division-setup
  '((define input
      (let loop ([i 1000] [xs '()])
        (if (zero? i) xs (loop (- i 1) (cons i xs)))))))

(define contrast-jobs
  (list (job 'ack          1 '() '(ack 3 6))
        (job 'diviter    200 division-setup '(let ([xs (diviter input)]) (list (length xs) (car xs))))
        (job 'divrec     200 division-setup '(let ([xs (divrec input)]) (list (length xs) (car xs))))
        (job 'ntakl        8 takl-setup '(mas x18 x12 x6))
        (job 'equal       20 '() '(check-equality 5))
        (job 'mbrot-z      1 '() '(complex-mandelbrot 75))))

;; Three R7RS adaptations followed by three from Racket's common suite.
(define classic-jobs
  (list (job 'browse      1 '((define units (browse-database 100))) '(browse units))
        (job 'destruc     1 '() '(destructive 600 50))
        (job 'matrix      1 '() '(matrix-search 5))
        (job 'traverse    1 '((define root (make-graph 1023))) '(traverse root 50))
        (job 'collatz     1 '() '(collatz 2500))
        (job 'nestedloop  1 '() '(list (imperative-loops 8) (functional-loops 8)))))

(define shootout-jobs
  (list (job 'binarytrees  1 '() '(binarytrees 10))
        (job 'lists        1 '() '(lists 10000))
        (job 'heapsort     1 '() '(heapsort 4096))
        (job 'moments      1 '((define data (moment-input 16384))) '(check-moments data))
        (job 'spectralnorm 1 '() '(< (abs (- (spectral-norm 64) 1.274209131298)) 1e-9))
        (job 'nbody        1 '() '(check-orbits))))

(define representation-jobs
  (list (job 'sboyer      1 '((define initialized (setup-boyer))) '(test-boyer 0))
        (job 'conform     1 '() '(conform 'a 'b "c" "d"))
        (job 'nsieve      1 '() '(sieve 160000))
        (job 'nsievebits  1 '() '(sieve 160000))
        (job 'partialsums 1 '() '(check-series))
        (job 'pidigits    1 '() '(pidigits 100))))

;; Share a deterministic in-memory input across the three port workloads.
;; Include blank lines and consecutive spaces as well as different line lengths.
(define port-lines
  (for/list ([i (in-range 256)])
    (if (zero? (modulo i 8)) "" (format "record ~a  red green blue" i))))
(define port-text (string-append (string-join port-lines "\n") "\n"))
(define port-setup `((define input ,port-text)))

(define numbers-io-jobs
  (list (job 'pi          1 '() '(list (pi-results 50) (pi-results 100)))
        (job 'chudnovsky  1 '() '(list (chudnovsky 50) (chudnovsky 100)))
        (job 'bv2string   1 '() '(byte-roundtrips 64))
        (job 'wc          1 port-setup '(word-count input))
        (job 'cat         1 port-setup '(string=? input (copy-text input)))
        (job 'tail        1
             (cons `(define expected ,(string-append (string-join (reverse port-lines) "\n") "\n"))
                   port-setup)
             '(string=? expected (reverse-lines input)))))

(define reader-search-jobs
  (list (job 'nucleic 1 '() '(< (abs (- (run '()) 33.797594890762724)) 1e-9))
        (job 'sum1    1 '() '(< (abs (- (sum-input input) 1317.945)) 1e-9))
        (job 'read1   1 '() '(read-datums input))))

;; Keep the top-level Takeuchi input and repetitions aligned with takr2.
(define racket-jobs
  (list (job 'ary    1 '() '(ary 512))
        (job 'except 1 '() '(exceptions 2049))
        (job 'hash   1 '() '(hash-lookup 4096))
        (job 'hash2  1 '() '(hash-accumulate 3))
        (job 'meteor 1 '() '(meteor 64))
        (job 'takr   8 '() '(tak0 18 12 6))))

(define racket2-jobs
  (list (job 'fibo        4 '() '(fib 22))
        (job 'collatz-div 1 '() '(collatz-div 2501))
        (job 'collatz-q   1 '() '(collatz-q 2501))
        (job 'random      1 '() '(< (abs (- (random-sample 20000) 31.145690444)) 5e-10))
        (job 'sieve       1 '() '(sieve 16))
        (job 'strcat      1 '() '(strcat 4096))))

(define racket3-jobs
  (list (job 'nbody-struct       1 '() '(orbit-check 1000))
        (job 'nbody-flvector     1 '() '(orbit-check 1000))
        (job 'binarytrees-struct 1 '() '(tree-checks 10))
        (job 'mandelbrot-generic 1 '() '(bytes=? (bitmap 101) expected-bitmap))
        (job 'hash-remove        1 '() '(hash-count (add-remove 4096)))
        (job 'hash-iterate       1 '() '(hash-count (iterate-table 500 100)))))

;; native-requires : symbol? -> list?
;;   Use the original unsafe Racket bindings for the two specialized kernels.
(define (native-requires name)
  (case name
    [(binarytrees-struct) '((only-in racket/unsafe/ops unsafe-fx= unsafe-fx+ unsafe-fx- unsafe-fx*))]
    [(nbody-flvector)
     '((only-in racket/flonum flvector)
       (only-in racket/unsafe/ops unsafe-fx+ unsafe-fx< unsafe-fx= unsafe-vector*-ref
                unsafe-flvector-ref unsafe-flvector-set!
                [unsafe-fl+ fl+] [unsafe-fl- fl-] [unsafe-fl* fl*]
                [unsafe-fl/ fl/] [unsafe-flsqrt flsqrt]))]
    [else '()]))

;; reference-namespace : symbol? -> namespace?
;;   Match the preamble of the serialized native module.
(define (reference-namespace name)
  (define ns (make-base-namespace))
  (unless (null? (native-requires name))
    (eval `(require ,@(native-requires name)) ns))
  ns)

;; kernel-forms : symbol? -> list?
;;   Share the Boyer database and prover, replacing only the two rewriting procedures.
(define (kernel-forms name)
  (define forms (file->list (build-path here "kernels" (format "~a.sch" name))))
  (cond
    [(eq? name 'sboyer)
     (append (filter (lambda (form)
                       (not (and (eq? (car form) 'define) (pair? (cadr form))
                                 (memq (caadr form) '(rewrite rewrite-args)))))
                     (file->list boyer-source))
             forms)]
    [else forms]))

;; prepare! : job? path? [#:emit procedure?] [#:batches exact-positive-integer?] -> hash?
;;   Evaluate the workload on Racket and emit the same computation for WebRacket.
(define (prepare! j work #:emit [emit void] #:batches [batches 5])
  (define name (job-name j))
  (define forms (kernel-forms name))
  (define bindings
    (append forms (job-setup j)
            (case name
              [(mandelbrot-generic)
               `((define expected-bitmap ,(file->bytes (build-path here "kernels" "mandelbrot-generic.pbm"))))]
              [(parsing) `((define input ,(file->string boyer-source)))]
              [(sum1)    `((define input ,(file->string (build-path here "kernels" "sum1.data"))))]
              [(read1)   `((define input ,(string-append (file->string boyer-source)
                                                         "\n(should return this list)\n")))]
              [else '()])))
  (define expr (job-expression j))
  ;; program-body : datum? -> datum?
  ;;   Keep the 100 procedures of takr at top level, unlike the local takr2 group.
  (define (program-body body)
    (if (eq? name 'takr)
        `(begin ,@bindings ,body)
        `(let () ,@bindings ,body)))
  (define answer (eval (program-body expr) (reference-namespace name)))
  ;; A failed numerical check must never become the reference answer.
  (case name
    [(fft quicksort kd-tree matmul mergesort simpson range-query sparse-mv) (check-true answer)]
    [(fib)    (check-equal? answer 17711)]
    [(fibfp)  (check-equal? answer 17711.0)]
    [(fibo)        (check-equal? answer 28657)]
    [(collatz-div collatz-q) (check-equal? answer 28)]
    [(random)      (check-true answer)]
    [(sieve)       (check-equal? answer 1028)]
    [(strcat)      (check-equal? answer 24576)]
    [(sum)    (check-equal? answer 50005000)]
    [(sumfp)  (check-equal? answer 50005000.0)]
    [(array1) (check-equal? answer '(1000000 0 500000 999999))]
    [(primes)
     ;; Check every element by trial division, independently of the sieve.
     (check-equal? answer
                   (for/list ([n (in-range 2 1001)]
                              #:when (for/and ([d (in-range 2 (add1 (integer-sqrt n)))])
                                       (not (zero? (remainder n d)))))
                     n))]
    [(kanren)      (check-equal? answer '(120 3999960))]
    [(dynamic)     (check-equal? answer '(number number number boolean pair procedure
                                                 dynamic dynamic dynamic procedure))]
    [(simplex)     (check-equal? answer '(4 1 3 2))]
    [(transducers) (check-equal? answer '(11250432 11316224 11250432))]
    [(nboyer sboyer) (check-equal? answer 95024)]
    [(conform)
     ;; The complete ordered lattice from the R7RS input.
     (check-equal? answer
                   '("(((b v d) ^ a) v c)"
                     "(c ^ d)"
                     "(b v (a ^ d))"
                     "((a v d) ^ b)"
                     "(b v d)"
                     "(b ^ (a v c))"
                     "(a v (c ^ d))"
                     "((b v d) ^ a)"
                     "(c v (a v d))"
                     "(a v c)"
                     "(d v (b ^ (a v c)))"
                     "(d ^ (a v c))"
                     "((a ^ d) v c)"
                     "((a ^ b) v d)"
                     "(((a v d) ^ b) v (a ^ d))"
                     "(b ^ d)"
                     "(b v (a v d))"
                     "(a ^ c)"
                     "(b ^ (c v d))"
                     "(a ^ b)"
                     "(a v b)"
                     "((a ^ d) ^ b)"
                     "(a ^ d)"
                     "(a v d)"
                     "d"
                     "(c v d)"
                     "a"
                     "b"
                     "c"
                     "any"
                     "none"))]
    [(nsieve nsievebits) (check-equal? answer 14683)]
    [(partialsums) (check-true answer)]
    ;; First two rows from the R7RS pi and chudnovsky reference inputs.
    [(pi)
     (check-equal? answer
                   '((314159265358979323846264338327950288419716939937507 -54 124)
                     (31415926535897932384626433832795028841971693993751058209749445923078164062862089986280348253421170673 -51 -417)))]
    [(chudnovsky)
     (check-equal? answer
                   '(314159265358979323846264338327950288419716939937510
                     31415926535897932384626433832795028841971693993751058209749445923078164062862089986280348253421170679))]
    [(bv2string) (check-equal? answer 0)]
    [(wc) (check-equal? answer (list 256 (* 224 5) (string-length port-text)))]
    [(cat tail nucleic sum1) (check-true answer)]
    [(read1) (check-equal? answer (list (add1 (length (file->list boyer-source)))
                                       '(should return this list)))]
    [(pidigits)
     (check-equal? answer
                   (map (lambda (ch) (- (char->integer ch) (char->integer #\0)))
                        (string->list
                         (string-append "31415926535897932384626433832795028841971693993751"
                                        "05820974944592307816406286208998628034825342117067"))))]
    [(parsing)
     (check-equal? (eval `(let () ,@bindings (reverse (parse-string input))) (make-base-namespace))
                   (file->list boyer-source))]
    [(gcbench)     (check-equal? answer '(13 7824 11 #t))]
    [(ray)         (check-equal? answer 1227502.0)]
    [(peval)       (check-true answer)]
    [(takr takr2)  (check-equal? answer 7)]
    [(ary)         (check-equal? answer '(1000 512000))]
    [(except)      (check-equal? answer '(1025 1024))]
    [(hash)        (check-equal? answer 1000)]
    [(hash2)       (check-equal? answer '(1 9999 3 29997))]
    [(meteor)
     ;; Count plus both complete boards from the compiled Racket original.
     (check-equal? answer
                   '(64 "00001222012771127148774485464855968596835966399333"
                        "99996966685562855528422284438147431773317031170000"))]
    [(scheme-c scheme-i) (check-equal? answer 10946)]
    [(puzzle)      (check-equal? answer 2005)]
    [(fannkuch)    (check-equal? answer '(1616 22))]
    [(combinators) (check-equal? answer 8)]
    [(scheduler)   (check-equal? answer 21518)]
    [(egcd)        (check-equal? answer 113252)]
    [(cps-fib) (check-equal? answer 17711)]
    [(mperm) (check-equal? answer '(40320 31893))]
    [(stencil) (check-equal? answer 30496)]
    [(ack)       (check-equal? answer 509)]
    [(diviter)   (check-equal? answer '(500 999))]
    [(divrec)    (check-equal? answer '(500 1))]
    [(equal)     (check-true answer)]
    [(browse)    (check-equal? answer '(134 133 133))]
    [(destruc)
     ;; Complete result from the R7RS 600 × 50 input.
     (check-equal? answer
                   '((1 1 2) (1 1 1) (1 1 1 2) (1 1 1 1)
                     (1 1 1 1 2) (1 1 1 1 2) (1 1 1 1 2) (1 1 1 1 2) (1 1 1 1 2)
                     (1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 3)))]
    [(matrix)    (check-equal? answer '(940 408 0))]
    [(traverse)  (check-equal? answer (list (* 50 1023) (* 25 6 (quotient (* 1023 1024) 2))))]
    [(collatz)   (check-equal? answer '(177264 2463 209))]
    [(nestedloop) (check-equal? answer (make-list 2 (expt 8 6)))]
    [(nbody-struct nbody-flvector mandelbrot-generic) (check-true answer)]
    [(hash-remove) (check-equal? answer 0)]
    [(hash-iterate) (check-equal? answer 500)]
    [(binarytrees binarytrees-struct) (check-equal? answer '(-1 -2048 -512 -128 -32 -1))]
    [(lists) (check-equal? answer 10000)]
    [(heapsort moments spectralnorm nbody) (check-true answer)]
    [(takl ntakl) (check-equal? answer '(7 6 5 4 3 2 1))]
    [(triangle)  (check-equal? answer '(0 0 0 0 0 0 0 0 0 0 0 0 775 0 0))]
    [(lazy-sieve) (check-equal? answer '(541 24133))]
    [(pnpoly)    (check-equal? answer #b101010101010)]
    [(graphs)    (check-equal? answer 596)]
    [(paraffins) (check-equal? answer 24894)]
    [(mbrot mbrot-z) (check-equal? answer 166564)]
    [(string-grow)
     (check-equal? answer '(131062 "5656565656565656" "4545454545454545"))]
    [(counters)  (check-equal? answer (* 4096 4096))]
    [(nqueens) (check-equal? answer 92)]
    [(earley)  (check-equal? answer 4862)]) ; Catalan(9)
  (printf "~a reference ~s\n" name answer)
  (flush-output)
  ;; Share the exact batch with the comparison runner. Only the clock,
  ;; presentation and Scheme spelling of subtraction differ between hosts.
  ;; batch : datum? -> datum?
  ;;   Emit the common workload loop with the host's decrement expression.
  (define (batch decrement)
    `(let loop ([n ,(job-iterations j)])
       (let ([value ,expr])
         (if (= n 1) value (loop ,decrement)))))
  (emit name bindings batch)
  ;; The host records the two clock imports around each batch. Returning
  ;; every result makes warmups and measured samples independently checkable.
  (define program
    (program-body
     `(let samples ([left ,batches] [answers '()])
        (if (zero? left)
            (format "~s" answers)
            (begin
              (current-inexact-milliseconds)
              (let ([answer ,(batch '(sub1 n))])
                (current-inexact-milliseconds)
                (samples (sub1 left) (cons answer answers))))))))
  (write-to-file program (build-path work (format "~a.rkt" name)) #:exists 'replace)
  (hash 'name (symbol->string name) 'language (and (memq j language-jobs) #t)
        'numeric (and (memq j numeric-jobs) #t)
        'contrast (and (memq j contrast-jobs) #t)
        'classic (and (memq j classic-jobs) #t)
        'shootout (and (memq j shootout-jobs) #t)
        'representations (and (memq j representation-jobs) #t)
        'numbers_io (and (memq j numbers-io-jobs) #t)
        'racket (and (memq j racket-jobs) #t)
        'racket3 (and (memq j racket3-jobs) #t)
        'racket2 (and (memq j racket2-jobs) #t)
        'reader_search (and (memq j reader-search-jobs) #t)
        'batches batches 'iterations (job-iterations j)
        'expected (format "~s" (make-list batches answer))))

;; reader-job? : (or/c string? symbol?) -> boolean?
;;   Identify the workloads that require the expander's datum reader.
(define (reader-job? name)
  (case (if (string? name) (string->symbol name) name)
    [(sum1 read1) #t]
    [else #f]))

;; compile! : path? (or/c string? symbol?) -> real?
;;   Time one split build with a shared provider cache and a loaded compiler.
(define (compile! work name)
  (define args
    (vector "--split-runtime" "--no-stdlib" "--no-io-format-provider"
            (if (reader-job? name)
                "--expander-read-provider"
                "--no-expander-read-provider")
            "--no-expander-read-syntax-provider"
            "--provider-cache-dir" (path->string (build-path work "providers"))
            "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
            "--dest" (path->string work) (path->string (build-path work (format "~a.rkt" name)))))
  (define start (current-inexact-monotonic-milliseconds))
  (define status (run-webracket-cli-command (parse-webracket-cli args)))
  (define elapsed (- (current-inexact-monotonic-milliseconds) start))
  (unless (zero? status) (error 'compile! "~a failed" name))
  elapsed)

;; selected-jobs : [string?] -> (listof job?)
;;   Allow a focused measurement without silently accepting misspelled names.
(define (selected-jobs [selection (or (getenv "CLOSURE_CASES") "")])
  (define first18 (append jobs extra-jobs))
  (define first24 (append first18 extended-jobs))
  (define first30 (append first24 mixed-jobs))
  (define first36 (append first30 diverse-jobs))
  (define first42 (append first36 advanced-jobs))
  (define first48 (append first42 language-jobs))
  (define first54 (append first48 numeric-jobs))
  (define first60 (append first54 contrast-jobs))
  (define first66 (append first60 classic-jobs))
  (define first72 (append first66 shootout-jobs))
  (define first78 (append first72 representation-jobs))
  (define first84 (append first78 numbers-io-jobs))
  (define first87 (append first84 reader-search-jobs))
  (define first93 (append first87 racket-jobs))
  (define first99 (append first93 racket2-jobs))
  (define all-jobs (append first99 racket3-jobs))
  ;; active? : job? -> boolean?
  ;;   Keep the indexed string parser available for historical runs and explicit requests.
  (define (active? j) (not (eq? (job-name j) 'parsing)))
  (define names (map string->symbol (string-split selection)))
  (cond
    [(null? names) jobs]
    [(equal? names '(original)) original-jobs]
    [(equal? names '(extra)) extra-jobs]
    [(equal? names '(first18)) first18]
    [(equal? names '(first24)) first24]
    [(equal? names '(extended)) extended-jobs]
    [(equal? names '(mixed)) mixed-jobs]
    [(equal? names '(first30)) first30]
    [(equal? names '(diverse)) diverse-jobs]
    [(equal? names '(first36)) first36]
    [(equal? names '(advanced)) advanced-jobs]
    [(equal? names '(first42)) first42]
    [(equal? names '(language)) (filter active? language-jobs)]
    [(equal? names '(first48)) first48]
    [(equal? names '(numeric)) numeric-jobs]
    [(equal? names '(contrast)) contrast-jobs]
    [(equal? names '(classic)) classic-jobs]
    [(equal? names '(shootout)) shootout-jobs]
    [(equal? names '(representations)) representation-jobs]
    [(equal? names '(numbers-io)) numbers-io-jobs]
    [(equal? names '(reader-search)) reader-search-jobs]
    [(equal? names '(racket)) racket-jobs]
    [(equal? names '(racket2)) racket2-jobs]
    [(equal? names '(racket3)) racket3-jobs]
    [(equal? names '(active98)) (filter active? first99)]
    [(equal? names '(r7rs))
     ;; Include adapted workload families in suite order. The upstream names
     ;; for lattice2, string-grow and triangle are lattice, string and triangl.
     (define counterparts
       '(tak cpstak lattice2 mazefun deriv nqueens earley fft
         graphs paraffins quicksort mbrot string-grow takl triangle pnpoly
         mperm puzzle peval gcbench ray nboyer parsing dynamic simplex
         browse destruc matrix sboyer conform))
     (filter (lambda (j) (and (active? j)
                              (or (memq (job-name j) counterparts)
                                  (memq j numeric-jobs) (memq j contrast-jobs)
                                  (memq j numbers-io-jobs) (memq j reader-search-jobs))))
             all-jobs)]
    [(equal? names '(first54)) first54]
    [(equal? names '(active53)) (filter active? first54)]
    [(equal? names '(active59)) (filter active? first60)]
    [(equal? names '(active65)) (filter active? first66)]
    [(equal? names '(active71)) (filter active? first72)]
    [(equal? names '(active77)) (filter active? first78)]
    [(equal? names '(active83)) (filter active? first84)]
    [(equal? names '(active86)) (filter active? first87)]
    [(equal? names '(active92)) (filter active? first93)]
    [(equal? names '(all)) (filter active? all-jobs)]
    [else
     (for ([name (in-list names)])
       (unless (findf (lambda (j) (eq? name (job-name j))) all-jobs)
         (error 'selected-jobs "unknown benchmark ~a" name)))
     (filter (lambda (j) (memq (job-name j) names)) all-jobs)]))

;; benchmark! : path? path? -> void?
;;   Warm the compiler once, rotate build order and run the verified Node measurements.
(define (benchmark! work output)
  (define selected (selected-jobs))
  (define cases (for/list ([j (in-list selected)]) (prepare! j work #:batches 36)))
  (define builds (make-hash))
  (call-with-webracket-expansion-batch
   (lambda ()
     (compile! work (job-name (first selected)))
     ;; Populate the reader provider cache before its first timed compilation.
     (define reader (findf reader-job? (map job-name selected)))
     (when (and reader (not (reader-job? (job-name (first selected)))))
       (compile! work reader))
     (for ([round (in-range 3)])
       (define offset (modulo round (length selected)))
       (for ([j (in-list (append (drop selected offset) (take selected offset)))])
         (define name (job-name j))
         (define ms (compile! work name))
         (hash-update! builds name (lambda (times) (append times (list ms))) '())))))
  (call-with-output-file (build-path work "inputs.json")
    (lambda (out)
      (write-json (hash 'racket (version) 'cases cases 'builds builds) out)))
  (parameterize ([current-directory work])
    (unless (system* (find-executable-path "python3") "-B" (build-path here "measure.py") output)
      (error 'benchmark! "measurement or result verification failed")))
  (define report (call-with-input-file output read-json))
  (for ([j (in-list selected)])
    (define row (hash-ref (hash-ref report 'cases) (job-name j)))
    (check-equal? (hash-ref row 'iterations) (job-iterations j))
    (when (memq (job-name j) '(sum1 read1))
      (check-true (hash-has-key? row 'provider)))
    ;; Bound total pairs to catch copying reversals, and runtime pairs
    ;; separately to catch a fallback to imported cons in either selector.
    (when (eq? (job-name j) 'lattice2)
      (define counts (hash-ref row 'counts))
      (define pairs
        (for/sum ([(key count) (in-hash counts)]
                  #:when (string-suffix? (symbol->string key) ".alloc.struct.$Pair"))
          count))
      (check-true (<= pairs 2351899))
      (check-true (<= (hash-ref counts 'runtime.alloc.struct.$Pair 0) 827915)))
    ;; Count across the client, provider and runtime. Only hash2 needs a
    ;; scratch array per traversal. Missing keys and unary exception callbacks
    ;; must not pack arguments.
    (when (memq (job-name j) '(sum1 read1 hash hash2 except))
      (define args
        (for/sum ([(key count) (in-hash (hash-ref row 'counts))]
                  #:when (string-suffix? (symbol->string key) ".alloc.array.$Args"))
          count))
      (check-true (<= args (if (eq? (job-name j) 'hash2) 3 0))
                  (format "~a allocated ~a argument arrays" (job-name j) args)))
    (define samples (hash-ref row 'batches_ms))
    (check-equal? (map length samples) '(36 36 36))
    (check-equal? (hash-ref row 'run_ms)
                  (append-map (lambda (xs) (take (drop xs 2) 3)) samples))
    (define cumulative (hash-ref row 'cumulative_ms))
    (check-equal? (length cumulative) (length samples))
    (for ([total (in-list cumulative)] [xs (in-list samples)])
      (check-= total (apply + (take xs 5)) 1e-9))
    (check-equal? (hash-ref row 'sustained_ms)
                  (append-map (lambda (xs) (drop xs 24)) samples))
    (check-equal? (length (hash-ref row 'build_ms)) 3)))

(module+ test
  (define active (selected-jobs "all"))
  (define previous (selected-jobs "active77"))
  (define additions (selected-jobs "numbers-io"))
  (define r7rs (selected-jobs "r7rs"))
  (check-equal? (selected-jobs "active71") (append (selected-jobs "active65") (selected-jobs "shootout")))
  (check-equal? previous (append (selected-jobs "active71") (selected-jobs "representations")))
  (check-equal? (length previous) 77)
  (check-equal? (map job-name additions) '(pi chudnovsky bv2string wc cat tail))
  (check-equal? (selected-jobs "active83") (append previous additions))
  (check-equal? (length r7rs) 50)
  (check-equal? (take-right r7rs 9) (append additions (selected-jobs "reader-search")))
  (check-equal? (map job-name (selected-jobs "reader-search")) '(nucleic sum1 read1))
  (define active86 (selected-jobs "active86"))
  (check-equal? active86 (append (selected-jobs "active83") (selected-jobs "reader-search")))
  (check-equal? (length active86) 86)
  (check-equal? (map job-name (selected-jobs "racket")) '(ary except hash hash2 meteor takr))
  (define active92 (selected-jobs "active92"))
  (check-equal? active92 (append active86 (selected-jobs "racket")))
  (check-equal? (length active92) 92)
  (check-equal? (map job-name (selected-jobs "racket2"))
                '(fibo collatz-div collatz-q random sieve strcat))
  (define active98 (selected-jobs "active98"))
  (check-equal? active98 (append active92 (selected-jobs "racket2")))
  (check-equal? (length active98) 98)
  (check-equal? (map job-name (selected-jobs "racket3"))
                '(nbody-struct nbody-flvector binarytrees-struct mandelbrot-generic hash-remove hash-iterate))
  (check-equal? active (append active98 (selected-jobs "racket3")))
  (check-equal? (length (remove-duplicates (map job-name active))) 104)
  ;; Check the two N-body representations on consecutive fresh systems.
  (for ([name '(nbody-struct nbody-flvector)])
    (check-equal? (eval `(let () ,@(kernel-forms name)
                           (list (orbit-check 1000) (orbit-check 1000)))
                        (reference-namespace name))
                  '(#t #t)))
  ;; Independent outputs from the original compiled Shootout programs.
  (check-equal? (eval `(let () ,@(kernel-forms 'binarytrees-struct) (tree-checks 6))
                      (reference-namespace 'binarytrees-struct))
                '(-1 -128 -32 -1))
  (check-equal? (eval `(let () ,@(kernel-forms 'mandelbrot-generic) (bytes->list (bitmap 9)))
                      (make-base-namespace))
                '(80 52 10 57 32 57 10 0 0 2 0 7 128 15 128 63 128 63 128 15 128 7 128 2 0))
  (check-true (eval `(let () ,@(kernel-forms 'hash-remove)
                       (and (equal? (add-remove 0) (hasheq)) (equal? (add-remove 7) (hasheq))))
                    (make-base-namespace)))
  (check-equal? (eval `(let () ,@(kernel-forms 'hash-iterate) (iterate-table 3 2))
                      (make-base-namespace))
                (hasheq 0 0 1 1 2 2))
  (check-equal? (length (kernel-forms 'takr)) 100)
  ;; Check every starting value, since the two upstream drivers keep only
  ;; the final length. Both must include the starting value and the final 1.
  (for ([name '(collatz-div collatz-q)])
    (check-equal? (eval `(let () ,@(kernel-forms name)
                           (build-list 2500 (lambda (i) (cycle-length (add1 i)))))
                        (make-base-namespace))
                  (eval `(let () ,@(kernel-forms 'collatz)
                           (build-list 2500 (lambda (i) (cycle-length (add1 i)))))
                        (make-base-namespace))))
  (check-true (eval `(let () ,@(kernel-forms 'random)
                       (= (random-sample 10) (random-sample 10)))
                    (make-base-namespace)))
  (check-equal? (eval `(let () ,@(kernel-forms 'sieve) (map sieve '(0 1 2)))
                      (make-base-namespace))
                '(0 1028 1028))
  ;; Vary the input between batches to expose stale counters and board extrema.
  (check-equal? (eval `(let () ,@(kernel-forms 'except)
                         (list (exceptions 3) (exceptions 2)))
                      (make-base-namespace))
                '((2 1) (1 1)))
  (check-true (eval `(let () ,@(kernel-forms 'meteor)
                       (define first (meteor 2))
                       (define more (meteor 64))
                       (and (not (equal? (cdr first) (cdr more)))
                            (equal? first (meteor 2))))
                    (make-base-namespace)))
  (for ([group (list active r7rs)])
    (check-false (memq 'parsing (map job-name group))))
  (check-equal? (map job-name (filter (lambda (j) (reader-job? (job-name j))) active))
                '(sum1 read1))
  (check-true (reader-job? "sum1"))
  (check-false (reader-job? "nucleic"))
  (check-equal? (length (file->list (build-path here "kernels" "sum1.data"))) 256)
  ;; Exercise the port boundaries independently of the generated LF-terminated text.
  (for ([case '((sum1 (sum-input "") 0.0)
                (sum1 (sum-input "0.5\n -3.25 1.0") -1.75)
                (read1 (read-datums "") (0 #f))
                (read1 (read-datums "#f (one two) ; ignored\n 42") (3 42))
                (wc (word-count "") (0 0 0))
                (wc (word-count "  a  b\nc") (1 3 8))
                (strcat (list (strcat 1) (strcat 0) (strcat 2)) (6 0 12))
                (cat (copy-text "a\nλ") "a\nλ")
                (tail (reverse-lines "") "")
                (tail (reverse-lines "first\n\nlast") "last\n\nfirst\n"))])
    (check-equal? (eval `(let () ,@(kernel-forms (car case)) ,(cadr case))
                        (make-base-namespace))
                  (caddr case)))
  ;; Both provers return the same rewrite count. Check that only Sboyer
  ;; reuses the input spine when the arguments are already in normal form.
  (for ([name '(nboyer sboyer)])
    (check-equal?
     (eval `(let ()
              ,@(kernel-forms name)
              (define args (list 'a 'b))
              (eq? args (rewrite-args args)))
           (make-base-namespace))
     (eq? name 'sboyer)))
  ;; Include a prime in the last partial byte and check the exclusive bound.
  (for ([name '(nsieve nsievebits)])
    (check-equal? (eval `(let () ,@(kernel-forms name) (map sieve '(2 3 8 17 18)))
                        (make-base-namespace))
                  '(0 1 4 6 7)))
  (define dir (simplify-path (build-path root "local" "closure-benchmarks")))
  (make-directory* dir)
  (define work (make-temporary-file "build-~a" 'directory dir))
  (define output (path-replace-extension work #".json"))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-directory root])
        (benchmark! work output)
        (printf "Closure measurements ~a\n" output)))
    (lambda () (delete-directory/files work))))
