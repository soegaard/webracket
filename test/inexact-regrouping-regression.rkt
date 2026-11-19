#lang racket/base

;; Host-side checks: WebRacket fixtures have no exception handlers.
;; Run with: racket -S pkgs -l raco -- test test/inexact-regrouping-regression.rkt

(require racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  parse unexpand simplify-LFE unparse-all unparse-LFE)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define-runtime-path repo-root "..")
(define-runtime-path repro-path "repro-inexact-regrouping.rkt")
(define repro (call-with-input-file repro-path read))

;; Each entry contains a label and an expression, evaluated independently in
;; native Racket to determine the expected value, exactness, and sign of zero.
(define cases
  (append
   (for*/list ([spec (in-list '((+ 10000000000000000 -1e16 1) (* 3 0.1 3)))]
               [order (in-list (permutations '(0 1 2)))]
               [mode (in-list '(known variable function))])
     (define op       (first spec))
     (define operands (list (second spec) 'x (fourth spec)))
     (define body     `(,op ,@(map (lambda (index) (list-ref operands index)) order)))
     (list (format "~a-~a-~a" op order mode)
           (case mode
             [(known)
              `(,op ,@(map (lambda (index)
                             (if (= index 1)
                                 `(begin (display "") ,(third spec))
                                 (list-ref operands index)))
                           order))]
             [(variable) `(apply (lambda (x) ,body) (list ,(third spec)))]
             [(function)
              `(let ([produce (lambda () ,(third spec))])
                 (,op ,@(map (lambda (index)
                               (if (= index 1) '(produce) (list-ref operands index)))
                             order)))])))
   '((subtract-rounding (- (begin (display "") 1e16) 1 1))
     (divide-rounding (/ (begin (display "") 1.0) 3 11))
     (subtract-variable (apply (lambda (x) (- x 1 1)) '(1e16)))
     (divide-function (let ([produce (lambda () 1.0)]) (/ (produce) 3 11)))
     (subtract-separated-runs
      (- 10000000000000000 (begin (display "") -1.0) 1 1))
     (divide-separated-runs
      (/ 99 3 (begin (display "") 0.1) 3 11))
     (addition-cancellation (+ 1 (begin (display "") -0.0) -1))
     (multiplication-cancellation (* -1 (begin (display "") -0.0) -1))
     (negative-zero-add (+ 0 (begin (display "") -0.0)))
     (negative-zero-multiply (* 1 (begin (display "") -0.0) 1))
     (negative-zero-subtract (- (begin (display "") -0.0) 0))
     (negative-zero-divide (/ (begin (display "") -0.0) 1))
     (overflow-regrouping
      (* 2 (begin (display "") 4e307) (begin (display "") 1e-308) 4))
     (underflow-regrouping
      (* 2 (begin (display "") 5e-324) (begin (display "") 0.25) 2))
     (negative-underflow-regrouping
      (* 2 (begin (display "") -5e-324) (begin (display "") 0.25) 2))
     (division-underflow (/ (begin (display "") 5e-324) 2 2))
     (division-negative-underflow (/ (begin (display "") -5e-324) 2 2))
     (infinite-addend (+ 1 (begin (display "") +inf.0) -1))
     (infinite-factor (* 3 (begin (display "") -inf.0) 7))
     (exact-zero-annihilator (* 0 (begin (display "") +inf.0)))
     (exact-fixnum (+ 2 (begin (display "") 7) 3))
     (exact-bignum (+ 10000000000000000 (begin (display "") 7) 3))
     (exact-rational (+ 2 (begin (display "") 1/3) 3))
     (exact-rational-product (* 3 (begin (display "") 1/7) 11))
     (exact-rational-quotient (/ 120 (begin (display "") 7) 3 5))
     (full-constant-add (+ 10000000000000000 -1e16 1))
     (full-constant-multiply (* 3 0.1 3))
     (full-constant-subtract (- 1e16 1 1))
     (full-constant-divide (/ 1.0 3 11))
     (shadowed-add
      (let ([+ (lambda (a b c) (list a b c))]) (+ 2 0.1 3)))
     (shadowed-multiply
      (let ([* (lambda (a b c) (list a b c))]) (* 2 0.1 3))))
   (let ([huge (expt 10 200)])
     (list (list 'large-exact-factors `(* ,huge (begin (display "") 1e-200) ,huge))
           (list 'large-exact-divisors `(/ (begin (display "") 1e300) ,huge ,huge))))
   (for/list ([op (in-list '(+ * - /))])
     (list (format "~a-evaluation-order" op)
           `(let ([events '()])
              (define (mark tag value) (set! events (cons tag events)) value)
              (define result (,op 3 (mark 'left 0.1) 7 (mark 'right 0.2) 11))
              (list result (reverse events)))))))

;; Each failure contains a label, expression, exception category, primitive,
;; and output preceding the exception. js-log exposes effects immediately.
(define failures
  (append
   (for*/list ([op (in-list '(+ * - /))]
               [spec (in-list '((type (quote bad) contract)
                                (zero-values (values) arity)
                                (multiple-values (values 1 2) arity)))])
     (list (format "~a-~a" op (first spec))
           `(,op 3 (begin (js-log "operand") ,(second spec)) 7 11)
           (third spec) op "operand\n"))
   '((division-by-zero
      (/ 3 (begin (js-log "operand") 0) 7 11)
      divide-by-zero / "operand\n")
     (argument-error-order
      (+ 3 (begin (js-log "left") 'bad) (begin (js-log "right") 7) 11)
      contract + "left\nright\n"))))

;; native-observe : any/c -> (values any/c string?)
;;   Capture a native result and output with js-log mapped to displayln.
(define (native-observe expression)
  (define stdout (open-output-string))
  (define result
    (parameterize ([current-namespace (make-base-namespace)]
                   [current-output-port stdout])
      (namespace-set-variable-value! 'js-log displayln #t)
      (eval expression)))
  (values result (get-output-string stdout)))

;; check-same-result : any/c any/c -> void?
;;   Compare without a tolerance, preserving exactness and the sign of zero.
(define (check-same-result result expected)
  (check-equal? result expected)
  (when (number? expected)
    (check-equal? (exact? result) (exact? expected))
    (when (and (real? expected) (inexact? expected) (zero? expected))
      (check-eqv? (/ 1.0 result) (/ 1.0 expected)))))

;; check-native-failure : list? any/c -> void?
;;   Check a native exception and the operand effects that precede it.
(define (check-native-failure failure expression)
  (define stdout (open-output-string))
  (parameterize ([current-namespace (make-base-namespace)]
                 [current-output-port stdout])
    (namespace-set-variable-value! 'js-log displayln #t)
    (check-exn
     (lambda (ex)
       (and ((case (third failure)
               [(arity) exn:fail:contract:arity?]
               [(divide-by-zero) exn:fail:contract:divide-by-zero?]
               [else exn:fail:contract?])
             ex)
            (or (eq? (third failure) 'arity)
                (string-prefix? (exn-message ex) (format "~a:" (fourth failure))))))
     (lambda () (eval expression))))
  (check-equal? (get-output-string stdout) (fifth failure)))

;; write-program : path? any/c -> void?
;;   Write a plain WebRacket fixture under local/.
(define (write-program path expression)
  (call-with-output-file path
    (lambda (out) (write expression out) (newline out))
    #:exists 'truncate/replace))

;; compile-and-run : path? boolean? path? -> (values integer? string? string?)
;;   Compile a fixture and capture its Node execution separately from diagnostics.
(define (compile-and-run source simplify? destination)
  (define transcript (open-output-string))
  (define compiled
    (parameterize ([current-directory repo-root]
                   [current-output-port transcript]
                   [current-error-port transcript])
      (run-webracket-cli-command
       (parse-webracket-cli
        (list->vector
         (append (list "--no-stdlib" "--no-io-format-provider" "--no-split-runtime"
                       "--letrec-waddell" "--dest" (path->string destination))
                 (if simplify? '("--enable-simplify") '())
                 (list (path->string source))))))))
  (check-equal? compiled 0 (get-output-string transcript))
  (check-false (string-contains? (get-output-string transcript) "WARNING")
               (get-output-string transcript))
  (define host (build-path destination
                           (path-replace-extension (file-name-from-path source) ".js")))
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-directory repo-root]
                   [current-output-port stdout]
                   [current-error-port stderr])
      (system*/exit-code (find-executable-path "node") host)))
  (values status (get-output-string stdout) (get-output-string stderr)))

;; simplify-datum : any/c positive-integer? -> any/c
;;   Return readable output after the requested number of simplifier runs.
(define (simplify-datum expression iterations)
  (define parsed (parse (unexpand (topexpand (datum->syntax #f `(let () ,expression))))))
  (define simplified
    (for/fold ([ast parsed]) ([_ (in-range iterations)]) (simplify-LFE ast)))
  (unparse-all (unparse-LFE simplified)))

(module+ test
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "inexact-regrouping-~a" 'directory local-root))
  (printf "Inexact regrouping artifacts: ~a\n" work)
  (define expected
    (for/list ([entry (in-list cases)])
      (define-values (result stdout) (native-observe (second entry)))
      (check-equal? stdout "" (format "native ~a" (first entry)))
      result))
  (test-case "native original repro"
    (define-values (result stdout) (native-observe repro))
    (check-true (void? result))
    (check-equal? stdout "evaluated1.0\n"))
  (define success-source (build-path work "successes.rkt"))
  (write-program success-source `(list ,@(map second cases)))
  (define failure-sources
    (for/list ([failure (in-list failures)] [index (in-naturals)])
      (define source (build-path work (format "failure-~a.rkt" index)))
      (write-program source `(displayln ,(second failure)))
      source))
  (for ([failure (in-list failures)])
    (test-case (format "native ~a" (first failure))
      (check-native-failure failure (second failure))))

  (for ([iterations (in-list '(1 2))])
    (test-case (format "~a simplifier passes: original repro" iterations)
      (define-values (result stdout) (native-observe (simplify-datum repro iterations)))
      (check-equal? stdout "evaluated1.0\n"))
    (for ([entry (in-list cases)] [want (in-list expected)])
      (test-case (format "~a simplifier passes: ~a" iterations (first entry))
        (define-values (result stdout) (native-observe (simplify-datum (second entry) iterations)))
        (check-equal? stdout "")
        (check-same-result result want)))
    (for ([failure (in-list failures)])
      (test-case (format "~a simplifier passes: ~a" iterations (first failure))
        (check-native-failure failure (simplify-datum (second failure) iterations)))))

  (for ([spec (in-list '((+ (+ 2 (begin (set-box! b #t) 7) 3) 5 12)
                         (* (* -1 (begin (set-box! b #t) 7) -1) #f 7)
                         (- (- 20 (begin (set-box! b #t) 4) 2 3) 5 11)
                         (/ (/ 120 (begin (set-box! b #t) 2) 3 5) 15 4)
                         (bitwise-xor (bitwise-xor 7 (begin (set-box! b #t) 3) 7) #f 3)))])
    (test-case (format "exact folding remains effective: ~a" (first spec))
      (define simplified (simplify-datum `(lambda (b) ,(second spec)) 1))
      (cond
        [(third spec) (check-not-false (member (third spec) (flatten simplified)))]
        [else         (check-false (member (first spec) (flatten simplified)))])
      (define-values (procedure stdout) (native-observe simplified))
      (define b (box #f))
      (check-equal? (procedure b) (fourth spec))
      (check-true (unbox b))))

  (for ([simplify? (in-list '(#f #t))])
    (define mode (if simplify? "simplified" "unsimplified"))
    (define destination (build-path work mode))
    (printf "Checking inexact regrouping: ~a\n" mode)
    (flush-output)
    (test-case (format "~a original repro" mode)
      (define-values (status stdout stderr) (compile-and-run repro-path simplify? destination))
      (check-equal? status 0 stderr)
      (check-equal? stdout "evaluated1.0\n#<void>\n"))
    (define-values (status stdout stderr) (compile-and-run success-source simplify? destination))
    (check-equal? status 0 (string-append stdout stderr))
    (define results (read (open-input-string stdout)))
    (check-equal? (length results) (length expected))
    (for ([entry (in-list cases)] [result (in-list results)] [want (in-list expected)])
      (test-case (format "~a ~a" mode (first entry))
        (check-same-result result want)))
    (for ([failure (in-list failures)] [source (in-list failure-sources)])
      (test-case (format "~a ~a" mode (first failure))
        (define-values (status stdout stderr) (compile-and-run source simplify? destination))
        (define diagnostic (string-append stdout stderr))
        (check-not-equal? status 0 diagnostic)
        (define marker
          (regexp-match-positions
           (case (third failure)
             [(arity) #rx"#\\(struct exn:fail:contract:arity "]
             [(divide-by-zero) #rx"#\\(struct exn:fail:contract:divide-by-zero "]
             [else #rx"#\\(struct exn:fail:contract "])
           stdout))
        (check-not-false marker diagnostic)
        (check-equal? (substring stdout 0 (caar marker)) (fifth failure))
        (unless (eq? (third failure) 'arity)
          (check-true (string-contains? stdout (format "~a:" (fourth failure))) diagnostic))))))
