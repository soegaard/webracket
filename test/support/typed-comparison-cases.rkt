#lang racket/base

(require racket/list racket/match)

(provide typed-comparison-examples typed-comparison-call typed-comparison-alias
         typed-comparison-cases module-typed-comparison-cases)

;; Each row gives the primitive, its comparison, and two argument lists that
;; produce distinct normal results. The char->integer case is nested inside
;; integer->char because the comparison consumes its repeatability only.
(define typed-comparison-examples
  '((char-upcase              char=?   (#\a)       (#\b))
    (char-downcase            char=?   (#\A)       (#\B))
    (char-foldcase            char=?   (#\A)       (#\B))
    (char-titlecase           char=?   (#\a)       (#\b))
    (integer->char            char=?   (55295)     (57344))
    (char->integer            char=?   (#\λ)       (#\β))
    (string-ref               char=?   ("λa" 0)    ("λb" 1))
    (string                   string=? (#\a #\λ)   (#\b #\β))
    (string-copy              string=? ("λa")      ("βb"))
    (string-append            string=? ("a" "λ")   ("b" "λ"))
    (string-append-immutable  string=? ("a" "λ")   ("b" "λ"))
    (string->immutable-string string=? ("λa")      ("βb"))
    (string->symbol           symbol=? ("typed-λ") ("typed-β"))))

;; typed-comparison-call : symbol? symbol? list? -> datum?
;;   Build one comparison operand, optionally using a renamed binding.
(define (typed-comparison-call name binding args)
  (define call (cons binding args))
  (if (eq? name 'char->integer) `(integer->char ,call) call))

;; typed-comparison-alias : symbol? -> symbol?
;;   Give each module fixture a distinct binding spelling.
(define (typed-comparison-alias name)
  (string->symbol (format "typed:~a" name)))

(define typed-comparison-cases
  (append
   (for/list ([example (in-list typed-comparison-examples)])
     (match-define (list name comparison first-args second-args) example)
     (define left  (take '(x0 x1) (length first-args)))
     (define right (take '(y0 y1) (length second-args)))
     (define first-call  (typed-comparison-call name name left))
     (define second-call (typed-comparison-call name name right))
     (list (string->symbol (format "typed-compare-~a" name))
           `(runtime-apply
             (lambda (,@left ,@right)
               (list (,comparison ,first-call ,first-call)
                     (,comparison ,first-call ,second-call)))
             (list ,@first-args ,@second-args))
           '(returned (#t #f))))
   '((typed-empty-strings
      (list (string=? (string) (string))
            (string=? (string-append) (string-append))
            (string=? (string-append-immutable) (string-append-immutable))) (returned (#t #t #t)))
     (typed-index-error
      (runtime-apply (lambda (s i) (char=? (string-ref s i) (string-ref s i))) (list "λ" 1)) contract)
     (typed-unicode-error
      (runtime-apply (lambda (n) (char=? (integer->char n) (integer->char n))) (list #xD800)) contract)
     (typed-argument-type
      (runtime-apply (lambda (c) (char=? (char-upcase c) (char-upcase c))) (list #f)) contract)
     (typed-append-type
      (runtime-apply (lambda (s) (string=? (string-append "x" s) (string-append "x" s))) (list #f)) contract)
     (typed-first-class-arity (runtime-apply string-ref (list "λ")) arity)
     (typed-operand-zero (char=? (char-upcase (values)) (char-upcase (values))) arity)
     (typed-operand-many (string=? (string-copy (values "a" "b")) (string-copy (values "a" "b"))) arity)
     (typed-mutation
      (let ([s (string #\a)] [count 0])
        (define (next)
          (set! count (add1 count))
          (when (= count 2) (string-set! s 0 #\b))
          s)
        (define same? (char=? (string-ref (next) 0) (string-ref (next) 0)))
        (list same? count (string=? s "b"))) (returned (#f 2 #t)))
     (typed-exception-order
      (let ([seen '()])
        (define result
          (observe-single-result
           (lambda ()
             (char=? (string-ref (begin (set! seen '(left)) "x") 1)
                     (string-ref (begin (set! seen (cons 'right seen)) "x") 0)))))
        (list result seen)) (returned (contract (left))))
     (typed-string-freshness
      (runtime-apply (lambda (s) (list (string=? (string-copy s) (string-copy s))
                                      (eq? (string-copy s) (string-copy s))))
                     (list (string #\x))) (returned (#t #f)))
     (typed-uninterned
      (runtime-apply (lambda (s) (symbol=? (string->uninterned-symbol s) (string->uninterned-symbol s)))
                     (list "typed")) (returned #f))
     (typed-shadowed-result
      (let ([calls 0])
        (define (string-copy x) (set! calls (add1 calls)) 'foreign)
        (define result (observe-single-result (lambda () (string=? (string-copy "x") (string-copy "x")))))
        (list result calls)) (returned (contract 2)))
     (typed-recursive-read
      (letrec ([x (string=? (string-copy x) (string-copy x))]) x) contract))))

(define module-typed-comparison-cases
  (for/list ([example (in-list typed-comparison-examples)])
    (match-define (list name comparison input _) example)
    (define args (take '(x0 x1) (length input)))
    (define call (typed-comparison-call name (typed-comparison-alias name) args))
    (list (string->symbol (format "typed-compare-~a-renamed" name))
          `(runtime-apply (lambda ,args (,comparison ,call ,call)) (list ,@input))
          '(returned #t))))
