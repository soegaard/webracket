#lang racket/base

;; Emit the same bindings, input, iteration count and 36 answers as compare.rkt.
(require json racket/file racket/match racket/runtime-path racket/string rackunit "run.rkt")

(define-runtime-path here ".")
(define-runtime-path root "../..")

;; gambit-binding : datum? -> datum?
;;   Use Gambit record declarations with native inheritance and mutable fields.
(define (gambit-binding form)
  (match form
    ['(struct leaf (val))
     '(define-type leaf extender: define-leaf-subtype constructor: leaf val)]
    ['(struct node leaf (left right))
     '(define-leaf-subtype node constructor: node left right)]
    ['(struct body (x y z vx vy vz mass) #:mutable #:constructor-name make-body)
     '(begin
        (define-type body x y z vx vy vz mass)
        (define set-body-x! body-x-set!) (define set-body-y! body-y-set!)
        (define set-body-z! body-z-set!) (define set-body-vx! body-vx-set!)
        (define set-body-vy! body-vy-set!) (define set-body-vz! body-vz-set!))]
    [`(define expected-bitmap ,(? bytes? bs))
     `(define expected-bitmap (u8vector ,@(bytes->list bs)))]
    [_ form]))

;; emit! : symbol? list? procedure? -> void?
;;   Put the clock or byte counters outside each batch and retain every answer.
(define (emit! name bindings batch)
  (call-with-output-file (format "~a.scm" name) #:exists 'truncate
    (lambda (out)
      (display (file->string (build-path here "gambit-driver.scm")) out)
      (for ([group (in-list (file->list (build-path here "gambit-prelude.scm")))]
            #:when (memq name (car group)))
        (for ([form (in-list (cdr group))]) (writeln form out)))
      (when (memq name '(binarytrees-struct nbody-struct nbody-flvector mandelbrot-generic hash-iterate))
        (display (file->string (build-path here "hoot-racket3.scm")) out))
      (when (eq? name 'meteor)
        (define macros (file->string (build-path here "hoot-meteor.scm")))
        (display (string-replace (string-replace macros "#:when" "bench-when")
                                 "(syntax-rules ()" "(syntax-rules (bench-when)") out))
      (define top? (eq? name 'takr))
      (when top? (for ([form (in-list bindings)]) (writeln form out)))
      (displayln "(write (let ()" out)
      (for ([form (in-list bindings)] #:unless top?)
        (cond
          [(eq? name 'meteor) (displayln (string-replace (format "~s" form) "#:when" "bench-when") out)]
          [else (writeln (gambit-binding form) out)]))
      (writeln
       `(let samples ([left 36] [answers '()])
          (if (zero? left) answers
              (let ([i (* 2 (- 36 left))])
                (bench-mark i)
                (let ([answer ,(batch '(- n 1))])
                  (bench-mark (+ i 1))
                  (samples (- left 1) (cons answer answers)))))) out)
      (displayln ")) (newline)" out)
      (displayln "(if bench-probe (write bench-counts (current-error-port)))" out))))

(module+ test
  (define work (path->complete-path
                (or (getenv "GAMBIT_WORK") "local/closure-benchmarks/gambit/work") root))
  (make-directory* work)
  (parameterize ([current-directory work])
    (define cases
      (for/list ([j (in-list (selected-jobs))])
        (prepare! j work #:emit emit! #:batches 36)))
    (check-true (pair? cases))
    (call-with-output-file "cases.json" #:exists 'truncate
      (lambda (out) (write-json cases out)))))
