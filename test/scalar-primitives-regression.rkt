#lang racket/base

(require rackunit racket/file racket/port racket/system racket/runtime-path
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

(define predicates
  '(let ()
     (define (classify x) (list (number? x) (symbol? x)))
     (define (branch x) (if (number? x) 'number (if (symbol? x) 'symbol 'other)))
     (define (shared x) (let ([v (symbol? x)]) (if v (list x v) v)))
     (define calls 0)
     (list (map branch (list -1 536870912 1/2 4.2 1+2i 'symbol #f '()))
           (shared 'x) (shared #f)
           (map classify (list 0 -7 536870912 1/2 1.0 1+2i 'symbol "s" #t #f #\x '()))
           (number? (begin (set! calls (add1 calls)) 3))
           (let ([symbol? (lambda (_) 'shadow)]) (symbol? 42))
           calls)))

(define selectors
  '(let ()
     (define calls 0)
     (define (fourth x) (cadddr x))
     (define (probe x)
       (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
         (fourth (begin (set! calls (add1 calls)) x))))
     (list (map probe '(1 (1) (1 2) (1 2 3) (1 2 3 4) (1 . 2)))
           calls (caadr '(first (second))) (cdar '((a b) c))
           (let ([cadr (lambda (x) x)]) (cadr 42)))))

(define lookups
  '(let ()
     (define log '())
     (define (mark tag x) (set! log (cons tag log)) x)
     (define (lookup k xs) (cdr (assq k xs)))
     (define (probe xs)
       (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
         (lookup (mark 'key 'a) (mark 'list xs))))
     (define key (vector 1))
     (list (map probe '(((a . x) (a . y)) ((b . 0) (a . #f)) ((a . z) . bad)
                        () ((b . 5)) ((b . 1) . bad) ((b . 1) 3) (4)))
           log
           (lookup key (list (cons (vector 1) 'wrong) (cons key 'right)))
           (let ([assq (lambda (_ xs) (car xs))]) (cdr (assq 'b '((a . 1) (b . 2))))))))

(define pairs
  '(let ()
     (define log '())
     (define (mark x) (set! log (cons x log)) x)
     (define (make x y)
       (define a (cons x y))
       (define b (cons x y))
       (list (eq? a b) (eq? (car a) x) (eq? (cdr b) y) (equal? a b)))
     (list (make (vector 1) (vector 2))
           (cons (mark 'first) (mark 'second)) log
           (let ([cons (lambda (x y) (list y x))]) (cons 1 2)))))

(define cells
  '(let ()
     (define (make-cell x)
       (values (lambda () x) (lambda (v) (set! x v))))
     (define-values (get put!) (make-cell 10))
     (define public (box 7))
     (list (get) (begin (put! 'changed) (get)) (get)
           (begin (put! public) (eq? (get) public))
           (begin (set-box! public 42) (unbox (get)))
           (with-handlers ([exn:fail:contract? (lambda (_) 'early)])
             (letrec ([v ((lambda () v))]) v)))))

(module+ test
  (define root (build-path repo "local"))
  (make-directory* root)
  (define work (make-temporary-file "scalar-primitives-~a" 'directory root))
  ;; run : string? -> string?
  ;;   Check compiled results against Racket and return the generated Wasm text.
  (define (run mode)
    (define program `(list ,predicates ,selectors ,lookups ,pairs ,cells))
    (define source (build-path work "program.rkt"))
    (write-to-file (list 'format "~s" program) source #:exists 'replace)
    (parameterize ([current-directory repo])
      (check-equal?
       (run-webracket-cli-command
        (parse-webracket-cli
         (vector mode "--no-stdlib" "--no-io-format-provider"
                 "--no-expander-read-provider" "--no-expander-read-syntax-provider"
                 "--dest" (path->string work) (path->string source))))
       0))
    (define output
      (parameterize ([current-directory work])
        (with-output-to-string
          (lambda () (check-true (system* (find-executable-path "node") "program.js"))))))
    (check-equal? (read (open-input-string output)) (eval program (make-base-namespace)))
    (file->string (build-path work "program.wat")))
  (dynamic-wind
    void
    (lambda ()
      (define wat (run "--split-runtime"))
      (check-false (regexp-match? #rx"[(]call [$](number|symbol)[?] " wat))
      (check-equal? (length (regexp-match* #rx"[(]func [$]fast[.][$]cadddr " wat)) 1)
      (check-equal? (length (regexp-match* #rx"[(]func [$]fast[.][$]unboxed " wat)) 1)
      (check-equal? (length (regexp-match* #rx"[(]func [$]fast[.]assq[.]value " wat)) 1)
      (check-true (regexp-match? #rx"return_call [$]fast[.]assq[.]value " wat))
      (void (run "--no-split-runtime"))
      (for ([mode '("--debug-allocations" "--debug-procedures")])
        (check-false (regexp-match? #rx"[(]func [$]fast[.]([$]|assq[.]value)" (run mode)))))
    (lambda () (delete-directory/files work))))
