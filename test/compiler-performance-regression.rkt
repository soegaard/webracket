#lang racket

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require json rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define work (make-temporary-file "compiler-performance-~a" 'directory (build-path repo "local")))
(define source (build-path work "probe.rkt"))
(define native (build-path work "native.rkt"))
(define operations '())

;; recursive-probe : exact-positive-integer? boolean? -> any/c
;;   Build escaping closures with forward links, a mutable capture, and a cycle or chain.
(define (recursive-probe count cycle?)
  (define names (build-list count (lambda (i) (string->symbol (format "f~a" i)))))
  `(let ([seed 40])
     (letrec ,(for/list ([name names] [i (in-naturals)])
                (define next (list-ref names (modulo (add1 i) count)))
                `(,name
                  (lambda (n)
                    (if (zero? n)
                        (+ seed ,i)
                        ,(if (or cycle? (< i (sub1 count)))
                             `(,next (sub1 n))
                             `(+ seed ,i))))))
       (define escaped (list ,@names))
       (set! seed 100)
       (list ((car escaped) 35) ((car (cdr escaped)) 12)))))

(define cases
  (append
   (for/list ([n '(2 5 8)]) (list (string->symbol (format "cycle-~a" n)) (recursive-probe n #t)))
   (list (list 'chain-40 (recursive-probe 40 #f)))
   '((case-closure
      (let ([seed 7])
        (letrec ([a (case-lambda [() b] [(n) (if (zero? n) seed (b (sub1 n)))])]
                 [b (lambda (n) (if (zero? n) (+ seed 1) (a (sub1 n))))])
          (list (eq? (a) b) (a 5) (b 6)))))
     (ordered-bitwise
      (let ([events '()])
        (define (mark tag value) (set! events (cons tag events)) value)
        (define result (bitwise-ior (mark 'a 1) (mark 'b 2) 8 (mark 'c 4) 0 (mark 'd 16)))
        (list result (reverse events))))
     (ordered-subtraction
      (let ([state (box #f)])
        (- 100 2 (if (box-cas! state #f #t) 1 100) 3 4
           (if (box-cas! state #f #t) 2 200) 5 6)))
     (ordered-division
      (let ([state (box #f)])
        (/ 120 2 (if (box-cas! state #f #t) 1 4) 2 3
           (if (box-cas! state #f #t) 2 5) 1))))
   (list
    (list 'wide-bitwise
          `((lambda (x) (bitwise-ior ,@(append* (make-list 400 '(0 (if x 1 2)))))) #f))
    (list 'long-subtraction
          `((lambda (x) (- ,@(make-list 400 1) (if x 1 2) ,@(make-list 400 2))) #f))
    (list 'nested-proofs
          `((lambda (x) ,(for/fold ([body 0]) ([i (in-range 128)]) `(+ 0 (if x 1 ,body)))) #f)))))

(define program `(displayln (list ,@(for/list ([entry cases]) `(list ',(first entry) ,(second entry))))))
(display-to-file (format "~s\n" program) source)
(display-to-file (format "#lang racket\n~s\n" program) native)

;; invoke! : string? path? (listof any/c) -> string?
;;   Retain output and elapsed time, requiring successful execution without diagnostics.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define start (current-inexact-monotonic-milliseconds))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (apply system*/exit-code executable (map ~a args))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (display-to-file stdout (build-path work (string-append label ".stdout.log")))
  (display-to-file stderr (build-path work (string-append label ".stderr.log")))
  (set! operations (cons (hasheq 'case label 'status status 'stdout stdout 'stderr stderr
                               'milliseconds (- (current-inexact-monotonic-milliseconds) start)) operations))
  (unless (zero? status) (error 'compiler-performance "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "")
  stdout)

(define expected
  '((cycle-2 (101 101)) (cycle-5 (100 103)) (cycle-8 (103 105)) (chain-40 (135 113))
    (case-closure (#t 8 8)) (ordered-bitwise (31 (a b c d)))
    (ordered-subtraction -121) (ordered-division 2)
    (wide-bitwise 2) (long-subtraction -1200) (nested-proofs 0)))

;; check-output : string? -> void?
;;   Check every result and reject unexpected output beyond bootstrap void lines.
(define (check-output output)
  (define in (open-input-string output))
  (check-equal? (read in) expected)
  (check-true (andmap (lambda (line) (and (member line '("" "#<void>")) #t))
                      (string-split (port->string in) "\n" #:trim? #f))))

(test-case "native control for recursive closures, evaluation order, and simplifier repros"
  (check-output (invoke! "native" (find-system-path 'exec-file) (list "-y" native))))

(for* ([runtime '("--split-runtime" "--no-split-runtime")]
       [strategy '("--letrec-waddell" "--letrec-scc")]
       [cc? '(#f #t)])
  (define label (format "~a-~a-cc-~a" (substring runtime 2) (substring strategy 2) cc?))
  (test-case label
    (define dest (build-path work label))
    (define compilation-output
      (invoke! (string-append label "-compile") (find-system-path 'exec-file)
               (append (list "-y" (build-path repo "webracket.rkt") "--node" "--no-stdlib"
                             "--no-io-format-provider" "--enable-simplify" "--timings"
                             strategy runtime "--dest" dest)
                       (if cc? '("--enable-cc-analysis") '()) (list source))))
    (check-regexp-match #rx"Diagnostic overhead.*excluded above" compilation-output)
    (define actual (invoke! label (find-executable-path "node") (list (build-path dest "probe.js"))))
    (printf "~a actual output: ~s\n" label actual)
    (check-output actual)
    ;; Logs and sources are retained. The successful throwaway binaries are not.
    (delete-directory/files dest)))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations (reverse operations) 'cases (length cases) 'browsers '()) out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
