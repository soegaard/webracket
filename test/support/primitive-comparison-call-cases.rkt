#lang racket/base

(require racket/match)

(provide comparison-contract-cases comparison-primitives comparison-arities comparison-arity-checks
         comparison-result-refinements comparison-literal-examples comparison-repeat-examples
         comparison-call-cases module-comparison-call-cases)

(define comparison-arities
  `((boolean=? . 2) (char=? . ,(arity-at-least 1)) (string=? . ,(arity-at-least 1))
    (symbol=? . 2) (bytes=? . ,(arity-at-least 1)) (string-ci=? . ,(arity-at-least 1))
    (= . ,(arity-at-least 1)) (< . ,(arity-at-least 1)) (<= . ,(arity-at-least 1))
    (> . ,(arity-at-least 1)) (>= . ,(arity-at-least 1)) (zero? . 1)))

(define comparison-primitives (map car comparison-arities))
(define comparison-result-refinements '(boolean=? string=? symbol=? string-ci=?))

(define comparison-arity-checks
  (for/list ([name (in-list comparison-primitives)])
    (case name
      [(boolean=? symbol=?) '(#f #f #t #f #f)]
      [(zero?) '(#f #t #f #f #f)]
      [else '(#f #t #t #t #t)])))

;; The first pair compares false. A valid final operand preserves that result,
;; and an invalid final operand still raises its contract error.
(define late-argument-examples
  '((string=? "a" "b" 42 "c")
    (< 2 1 'bad 3)
    (char=? #\a #\b 42 #\c)
    (bytes=? #"a" #"b" 42 #"c")
    (string-ci=? "a" "b" 42 "c")
    (= 1 2 'bad 3)
    (<= 2 1 'bad 3)
    (> 1 2 'bad 3)
    (>= 1 2 'bad 3)))

(define unary-byte-comparators '(bytes=? bytes<? bytes>?))

(define unary-byte-comparison-cases
  (append
   (for*/list ([name (in-list unary-byte-comparators)] [style '(direct first-class)])
     (list (string->symbol (format "comparison-unary-~a-~a-invalid" name style))
           (if (eq? style 'direct) `(,name #f) `(runtime-apply ,name (list #f)))
           'contract))
   (for*/list ([name (in-list unary-byte-comparators)] [valid? '(#f #t)])
     (list (string->symbol (format "comparison-unary-~a-effect-~a" name (if valid? 'valid 'invalid)))
           `(let ([count 0])
              (define answer
                (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
                  (,name (begin (set! count (add1 count)) ,(if valid? #"x" #f)))))
              (list answer count))
           `(returned (,(if valid? #t 'contract) 1))))))

(define comparison-contract-cases
  (append
   (for*/list ([row (in-list late-argument-examples)]
               [style '(direct first-class)]
               [valid? '(#f #t)])
     (match-define (list name first second invalid valid) row)
     (define args (list first second (if valid? valid invalid)))
     (list (string->symbol (format "comparison-~a-~a-late-~a" name style (if valid? 'valid 'invalid)))
           (if (eq? style 'direct) `(,name ,@args) `(runtime-apply ,name (list ,@args)))
           (if valid? '(returned #f) 'contract)))
   '((comparison-real-tail-check (< 2 1 1+2i) contract)
     (comparison-number-tail-check (= 2 1 1+2i) (returned #f))
     (comparison-string-later-invalid (string=? "a" "b" "c" 42) contract))
   unary-byte-comparison-cases))

;; The expression and its expected literal result also exercise first-class calls.
(define comparison-literal-examples
  '((boolean=? (boolean=? #t #f) #f)
    (string=? (string=? "λ" "λ" "λ") #t)
    (symbol=? (symbol=? 'one 'two) #f)
    (= (= +nan.0 +nan.0) #f)
    (< (< 9007199254740992.0 9007199254740993) #t)
    (<= (<= -0.0 0) #t)
    (> (> 1/10 0.1) #f)
    (>= (>= 1 1.0 1/2) #t)
    (zero? (zero? -0.0) #t)))

(define comparison-repeat-examples
  '((boolean=? boolean (lambda (x) (boolean=? (not x) (not x))) (17 #f) (returned #t))
    (char=? char (lambda (x) (char=? (integer->char x) (integer->char x))) (65 #f) (returned #t))
    (string=? string (lambda (x) (string=? (string-copy x) (string-copy x))) ("" #f) (returned #t))
    (symbol=? symbol (lambda (x) (symbol=? (string->symbol x) (string->symbol x))) ("interned" #f) (returned #t))))

(define comparison-call-cases
  (append
   comparison-contract-cases
   (for/list ([row (in-list comparison-literal-examples)])
     (match-define (list name call result) row)
     (list (string->symbol (format "comparison-literal-~a" name))
           `(list ,call (runtime-apply ,name (list ,@(cdr call))))
           `(returned (,result ,result))))
   (for*/list ([row (in-list comparison-repeat-examples)] [valid? '(#t #f)])
     (match-define (list name type procedure (list good bad) result) row)
     ;; All inputs to not are valid. Other compound operands have type checks.
     (list (string->symbol (format "comparison-repeat-~a-~a" name (if valid? 'valid 'alternate)))
           `(runtime-apply ,procedure (list ,(if valid? good bad)))
           (if (or valid? (eq? type 'boolean)) result 'contract)))
   '((comparison-single-result-string
      (runtime-apply (lambda (s) (let ([r (string=? s "x")]) r)) (list "x"))
      (returned #t))
     (comparison-single-result-error
      (runtime-apply (lambda (s) (let ([r (string=? s "x")]) r)) (list 42))
      contract)
     (comparison-order-and-value-count
      (let ([events '()])
        (define (mark tag) (set! events (cons tag events)) (values "a" "b"))
        (define result (observe-single-result (lambda () (string=? (mark 'first) (mark 'second)))))
        (list result (reverse events)))
      (returned (arity (first))))
     (comparison-unknown-effects
      (let ([seen '()])
        (define (produce tag value) (set! seen (cons tag seen)) value)
        (list (string=? (produce 'left "a") (produce 'right "b")) (reverse seen)))
      (returned (#f (left right))))
     (comparison-shadow
      (let ([string=? (lambda (x y) (values x y))])
        (let ([r (string=? "a" "a")]) r))
      arity))))

(define module-comparison-call-cases
  '((comparison-renamed-string (renamed-string=? "x" "x") (returned #t))
    (comparison-renamed-boolean (renamed-boolean=? #t #t) (returned #t))
    (comparison-renamed-less (renamed-< 2 1 'bad) contract)))
