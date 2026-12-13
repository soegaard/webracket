#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require racket/file racket/port racket/runtime-path racket/system rackunit
         "../pkgs/webracket-lib/compiler/private/procedure-flow.rkt"
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

(define program
  '(let ()
     (define (contract thunk)
       (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (thunk)))
     (define (make seed)
       (define (recur n total)
         (if (zero? n)
             (values recur total)
             (begin (set! seed (add1 seed)) (recur (sub1 n) (+ seed total)))))
       recur)
     (define (make-sum z)
       (define (sum n)
         (if (zero? n) z (+ n (sum (sub1 n)))))
       sum)
     (define (bad n) (if (zero? n) 0 (bad)))
     (define (rest n . xs)
       (if (zero? n) xs (rest 0 n 4)))
     (define (shadow f)
       (let ([shadow (lambda () f)]) (shadow)))
     (define a (make 0))
     (define b (make 10))
     (define (run f)
       (let-values ([(again v) (f 3 0)]) (list (eq? f again) v)))
     (define (make-adder n) (lambda (x) (+ x n)))
     (define (through f x) (f x))
     (define (unknown f) (f 5))
     (define (consume g) (g (lambda (x) (* x 2))))
     (define (vary x)
       (define f (make-adder 2))
       (when x (set! f (lambda (_) 91)))
       (f 7))
     (define (package n) (cons 'tag (make-adder n)))
     (define (choose b)
       (define p (if b (cons (make-adder 1) #f) (cons (lambda (x) (* x 2)) #t)))
       ((car p) 6))
     (define (opaque p) ((cdr p) 10))
     (define (mutate)
       (define v (vector (package 2)))
       (vector-set! v 0 (cons 'tag (lambda (x) (* x 3))))
       ((cdr (vector-ref v 0)) 5))
     (list ((cdr (car (cons (package 8) 1))) 5)
           ((cdr (package 12)) 5) (choose #t) (choose #f)
           (apply opaque (list (package 4))) (mutate)
           (contract (lambda () ((cdr (cons 0 #f)) 3)))
           (contract (lambda () (car 0)))
           (run a) (run b) (run a) ((make-sum 10) 7)
           (through (make-adder 3) 2) (through (make-adder 7) 2)
           (unknown (make-adder 1)) (apply consume (list unknown))
           (vary #t) (vary #f)
           (let change ([n 2] [f (make-adder 4)])
             (if (zero? n) (f 8) (change (sub1 n) (lambda (x) (- x n)))))
           (contract (lambda () ((if (zero? 0) #f (make-adder 2)) 4)))
           (contract (lambda () (apply bad '(1))))
           (contract (lambda () (add1 (a 1 1))))
           (apply rest '(1)) (shadow 19))))

(module+ test
  (make-directory* (build-path repo "local"))
  (define work (make-temporary-file "call-flow-~a" 'directory (build-path repo "local")))
  (define source (build-path work "flow.rkt"))
  (define expected (eval program (make-base-namespace)))
  (define observed '())
  (dynamic-wind
    void
    (lambda ()
      (write-to-file (list 'format "~s" program) source)
      (parameterize ([current-directory repo]
                     [current-flow-observer
                      (lambda (_ms _stats calls)
                        (set! observed (append (hash-values calls) observed)))])
        (check-equal?
         (run-webracket-cli-command
          (parse-webracket-cli
           (vector "--dump-passes" (path->string (build-path work "passes"))
                   "--dump-passes-limit" "18" "--split-runtime" "--no-stdlib" "--no-io-format-provider"
                   "--no-expander-read-provider" "--no-expander-read-syntax-provider"
                   "--provider-cache-dir" (path->string (build-path work "providers"))
                   "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
                   "--dest" (path->string work) (path->string source))))
         0))
      (define wat (file->string (build-path work "flow.wat")))
      (check-true (for/or ([ts (in-list observed)])
                    (and (null? (cdr ts)) (flow-procedure? (car ts)))))
      (check-true (for/or ([ts (in-list observed)]) (= (length ts) 2)))
      (define ir (file->string (build-path work "passes" "16-closure-conversion.sexp")))
      (check-true (regexp-match? #px"[(]selfapp\\s+label[.][0-9]+\\s+2" ir))
      (check-true (regexp-match? #px"[(]selfapp\\s+label[.][0-9]+\\s+1" ir))
      (check-true (regexp-match? #px"[(]self-ref bad[.]" ir))
      (check-true (regexp-match? #px"[(]self-ref rest[.]" ir))
      (check-true (regexp-match? #px"return_call [$]label[.][0-9]+[.]scalar [(]local.get [$]clos" wat))
      (define output
        (parameterize ([current-directory work])
          (with-output-to-string
            (lambda () (check-true (system* (find-executable-path "node") "flow.js"))))))
      (check-equal? output (format "~s\n" expected)))
    (lambda () (delete-directory/files work))))
