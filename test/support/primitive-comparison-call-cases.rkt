#lang racket/base

(require racket/match)

(provide comparison-contract-cases comparison-primitives comparison-arities comparison-arity-checks
         comparison-result-refinements comparison-literal-examples comparison-repeat-examples
         comparison-call-cases module-comparison-call-cases comparison-call-imports
         ordered-comparison-primitives ordered-comparison-arguments string-ordering-primitives)

;; Each row supplies an ordered chain, an unordered chain, and an invalid tail
;; after a false comparison. Keep these inputs independent of the declarations.
(define ordered-comparison-samples
  '((char<? (#\a #\b #\c) (#\a #\c #\b) (#\b #\a #f))
    (char<=? (#\a #\a #\c) (#\a #\c #\b) (#\b #\a #f))
    (char>? (#\c #\b #\a) (#\c #\a #\b) (#\a #\b #f))
    (char>=? (#\c #\c #\a) (#\c #\a #\b) (#\a #\b #f))
    (char-ci=? (#\Λ #\λ #\Λ) (#\A #\a #\B) (#\a #\b #f))
    (char-ci<? (#\A #\b #\C) (#\A #\c #\B) (#\B #\a #f))
    (char-ci<=? (#\A #\a #\C) (#\A #\c #\B) (#\B #\a #f))
    (char-ci>? (#\C #\b #\A) (#\C #\a #\B) (#\A #\b #f))
    (char-ci>=? (#\C #\c #\A) (#\C #\a #\B) (#\A #\b #f))
    (string<? ("" "\uE000" "\U00010000") ("" "ab" "a") ("b" "a" #f))
    (string<=? ("a" "a" "aλ") ("" "aλ" "a") ("b" "a" #f))
    (string>? ("aλ" "a" "") ("aλ" "" "a") ("a" "b" #f))
    (string>=? ("aλ" "a" "a") ("aλ" "" "a") ("a" "b" #f))
    (bytes<? (#"\177" #"\200" #"\377") (#"\177" #"\377" #"\200") (#"\200" #"\177" #f))
    (bytes>? (#"\377" #"\200" #"\177") (#"\377" #"\177" #"\200") (#"\177" #"\200" #f))))

(define ordered-comparison-primitives (map car ordered-comparison-samples))
(define string-ordering-primitives '(string<? string<=? string>? string>=?))

;; ordered-comparison-arguments : symbol? -> (listof list?)
;;   Exercise unary, binary and variadic result and contract boundaries.
(define (ordered-comparison-arguments name)
  (match-define (list _ (and ordered (list first second _)) unordered invalid)
    (assq name ordered-comparison-samples))
  (list (list first) '(#f) (list first second) (list first #f) ordered unordered invalid))

(define comparison-arities
  (append
   `((boolean=? . 2) (char=? . ,(arity-at-least 1)) (string=? . ,(arity-at-least 1))
     (symbol=? . 2) (bytes=? . ,(arity-at-least 1)) (string-ci=? . ,(arity-at-least 1))
     (= . ,(arity-at-least 1)) (< . ,(arity-at-least 1)) (<= . ,(arity-at-least 1))
     (> . ,(arity-at-least 1)) (>= . ,(arity-at-least 1)) (zero? . 1))
   (for/list ([name (in-list ordered-comparison-primitives)]) (cons name (arity-at-least 1)))))

(define comparison-primitives (map car comparison-arities))
(define comparison-result-refinements
  (append '(boolean=? string=? symbol=? string-ci=?) string-ordering-primitives))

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

;; Each form isolates a bad comparison or a skipped check in a variadic helper.
(define ordered-comparison-repros
  '((char<? (#\a #\c #\b) (returned #f))
    (char-ci<? (#\A #\c #\B) (returned #f))
    (char-ci=? (#\a #\b #f) contract)
    (string<? ("b" "a" #f) contract)
    (string<=? ("b" "a" #f) contract)
    (string>? ("a" "b" #f) contract)
    (string>=? ("a" "b" #f) contract)))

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
   unary-byte-comparison-cases
   (for*/list ([row (in-list ordered-comparison-repros)] [style '(direct first-class)])
     (match-define (list name args expected) row)
     (list (string->symbol (format "comparison-ordered-~a-~a" name style))
           (if (eq? style 'direct) `(,name ,@args) `(runtime-apply ,name (list ,@args)))
           expected))))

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
    (zero? (zero? -0.0) #t)
    (string<? (string<? "b" "a") #f)
    (string<=? (string<=? "a" "a" "aλ") #t)
    (string>? (string>? "\U00010000" "\uE000" "") #t)
    (string>=? (string>=? "a" "a" "aλ") #f)))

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
      arity)
     (comparison-string-order-single-result
      (runtime-apply (lambda (left right) (let ([r (string<? left right)]) r)) (list "a" "b"))
      (returned #t))
     (comparison-string-order-single-result-error
      (runtime-apply (lambda (left right) (let ([r (string<? left right)]) r)) (list #f "b"))
      contract)
     (comparison-ordering-contract-evaluation
      (let ([events '()])
        (define (mark tag value)
          (set! events (cons tag events))
          value)
        (define result
          (observe-single-result (lambda () (string<? (mark 'first "b") (mark 'second "a") (mark 'third #f)))))
        (list result (reverse events)))
      (returned (contract (first second third))))
     (comparison-ordering-operand-arity
      (let ([events '()])
        (define (mark tag value)
          (set! events (cons tag events))
          value)
        (define result
          (observe-single-result
           (lambda ()
             (let ([r (string<? (mark 'first "b") (mark 'second "a") (values (mark 'third "z") "extra")
                                 (mark 'fourth "unused"))])
               r))))
        (list result (reverse events)))
      (returned (arity (first second third))))
     (comparison-string-order-shadow
      (let ([string<? (lambda (left right) (values left right))])
        (let ([r (string<? "a" "b")]) r))
      arity))))

(define comparison-call-imports
  '((require (only-in racket/base [string=? renamed-string=?] [< renamed-<]
                       [char-ci<? renamed-char-ci<?] [string<? renamed-string<?] [bytes>? renamed-bytes>?])
             (only-in racket/bool [boolean=? renamed-boolean=?]))))

(define module-comparison-call-cases
  '((comparison-renamed-string (renamed-string=? "x" "x") (returned #t))
    (comparison-renamed-boolean (renamed-boolean=? #t #t) (returned #t))
    (comparison-renamed-less (renamed-< 2 1 'bad) contract)
    (comparison-renamed-char-ci-order (renamed-char-ci<? #\A #\c #\B) (returned #f))
    (comparison-renamed-string-order (renamed-string<? "b" "a" #f) contract)
    (comparison-renamed-bytes-order (runtime-apply renamed-bytes>? (list #"\377" #"\200" #"\177")) (returned #t))))
