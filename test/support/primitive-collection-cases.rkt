#lang racket/base

(require racket/list racket/match)

(provide collection-primitives collection-arities collection-arity-checks collection-result-refinements
         collection-result-repros literal-accessor-examples literal-accessor-refusals
         collection-call-cases module-collection-call-cases)

(define collection-arities
  '((unbox . 1) (set-box! . 2)
    (vector-length . 1) (vector-empty? . 1) (vector-set! . 3) (vector-fill! . 2)
    (vector-copy . (1 2 3)) (vector-copy! . (3 4 5))
    (string-length . 1) (string-set! . 3) (string-fill! . 2)
    (substring . (2 3)) (string-copy! . (3 4 5))
    (bytes-length . 1) (bytes-ref . 2) (bytes-set! . 3) (bytes-fill! . 2)
    (bytes-copy . 1) (bytes-copy! . (3 4 5)) (subbytes . (2 3))))

(define collection-primitives (map car collection-arities))
(define collection-result-refinements '(unbox vector-empty?))

(define collection-arity-checks
  (for/list ([entry (in-list collection-arities)])
    (define arity (cdr entry))
    (for/list ([n '(0 1 2 3 6)])
      (if (list? arity) (and (memv n arity) #t) (= n arity)))))

(define collection-result-repros
  '((unbox (lambda (b) (let ([r (unbox b)]) r)) (box #f) #f)
    (vector-empty? (lambda (v) (let ([r (vector-empty? v)]) r)) (vector) #t)))

(define literal-accessor-examples
  '((vector-length (vector-length '#(a b c)) 3)
    (vector-empty? (vector-empty? '#()) #t)
    (vector-ref (vector-ref '#(#f) 0) #f)
    (string-length (string-length "λ🙂") 2)
    (string-ref (string-ref "λ🙂" 1) #\🙂)
    (bytes-length (bytes-length #"ab") 2)
    (bytes-ref (bytes-ref (quote #"az") 1) 122)))

(define literal-accessor-refusals
  '((vector-length (vector-length 'pair))
    (vector-empty? (vector-empty? ""))
    (vector-ref (vector-ref '#(a) -1))
    (vector-ref (vector-ref '#(a) 1))
    (string-length (string-length (quote-syntax "x")))
    (string-ref (string-ref "x" 0.0))
    (string-ref (string-ref "" 0))
    (bytes-length (bytes-length '#()))
    (bytes-ref (bytes-ref #"a" 1))
    (bytes-ref (bytes-ref #"a" 18446744073709551616))))

;; call : symbol? symbol? list? -> list?
;;   Build either a direct call or a first-class call through an opaque helper.
(define (call mode name args)
  (if (eq? mode 'direct) `(,name ,@args) `(runtime-apply ,name (list ,@args))))

;; as-elements : symbol? any/c -> list?
;;   Report strings as code points so both printers give identical datums.
(define (as-elements converter expr)
  (if (eq? converter 'string->list)
      `(map char->integer (string->list ,expr))
      `(,converter ,expr)))

;; In these cases each optional call shape has a distinct selected range.
(define slice-examples
  '((vector-copy vector->list ('#(1 2 3 4)) (1 2 3 4))
    (vector-copy vector->list ('#(1 2 3 4) 1) (2 3 4))
    (vector-copy vector->list ('#(1 2 3 4) 1 3) (2 3))
    (substring string->list ("aλ🙂" 1) (955 128578))
    (substring string->list ("aλ🙂" 1 2) (955))
    (subbytes bytes->list (#"abcd" 1) (98 99 100))
    (subbytes bytes->list (#"abcd" 1 3) (98 99))))

(define copy-examples
  '((defaults 1 source () (1 8 9 4))
    (start 1 source (1) (1 9 3 4))
    (end 1 source (0 1) (1 8 3 4))
    (overlap-right 1 target (0 3) (1 1 2 3))
    (overlap-left 0 target (1 4) (2 3 4 4))
    (past-end 0 source (0 3) contract)))

;; make-collection : symbol? list? -> list?
;;   Construct a mutable destination for each copy operation.
(define (make-collection constructor numbers)
  (cons constructor (if (eq? constructor 'string) (map integer->char numbers) numbers)))

(define copy-cases
  (for*/list ([operation '((vector-copy! vector vector->list)
                           (string-copy! string string->list)
                           (bytes-copy! bytes bytes->list))]
              [example (in-list copy-examples)]
              [mode '(direct first-class)])
    (match-define (list name constructor converter) operation)
    (match-define (list label at from range expected) example)
    (list (string->symbol (format "~a-~a-~a" name mode label))
          `(let ([target ,(make-collection constructor '(1 2 3 4))]
                 [source ,(make-collection constructor '(8 9))])
             (let ([result ,(call mode name (list* 'target at from range))])
               (list (void? result) ,(as-elements converter 'target))))
          (if (eq? expected 'contract) 'contract `(returned (#t ,expected))))))

(define collection-call-cases
  (append
   (for*/list ([example (in-list slice-examples)] [mode '(direct first-class)])
     (match-define (list name converter args expected) example)
     (list (string->symbol (format "~a-~a-~a" name mode (length args)))
           (as-elements converter (call mode name args))
           `(returned ,expected)))
   copy-cases
   (append*
    (for/list ([repro (in-list collection-result-repros)])
      (match-define (list name proc input result) repro)
      (list (list (string->symbol (format "~a-trivial-let" name))
                  `(runtime-apply ,proc (list ,input)) `(returned ,result))
            (list (string->symbol (format "~a-trivial-let-error" name))
                  `(runtime-apply ,proc (list 42)) 'contract))))
   (for/list ([row (in-list literal-accessor-examples)])
     (match-define (list name expr result) row)
     (list (string->symbol (format "~a-quoted" name))
           (if (char? result) `(char->integer ,expr) expr)
           `(returned ,(if (char? result) (char->integer result) result))))
   (for/list ([row (in-list literal-accessor-refusals)] [index (in-naturals)])
     (list (string->symbol (format "~a-refusal-~a" (car row) index)) (cadr row) 'contract))
   '((subbytes-first-class-default-repro
      (bytes->list (runtime-apply subbytes (list #"ab" 1)))
      (returned (98)))
     (vector-copy!-first-class-default-repro
      (let ([v (vector 0)])
        (runtime-apply vector-copy! (list v 0 '#(7)))
        (vector->list v))
      (returned (7)))
     (bytes-copy!-first-class-default-repro
      (let ([b (bytes 0)])
        (runtime-apply bytes-copy! (list b 0 #"a"))
        (bytes->list b))
      (returned (97)))
     (string-set!-first-class-repro
      (let ([s (string #\a)])
        (runtime-apply string-set! (list s 0 #\z))
        (char->integer (string-ref s 0)))
      (returned 122))
     (bytes-set!-first-class-repro
      (let ([b (bytes 0)])
        (runtime-apply bytes-set! (list b 0 42))
        (bytes-ref b 0))
      (returned 42))
     (set-box!-immutable (set-box! (box-immutable 1) 2) contract)
     (vector-fill!-immutable (vector-fill! '#(1) 2) contract)
     (string-copy!-immutable (string-copy! "abc" 0 "xy") contract)
     (bytes-set!-immutable (bytes-set! #"a" 0 1) contract)
     (bytes-copy!-immutable (bytes-copy! #"abc" 0 #"xy") contract)
     (vector-copy-copy-isolation
      (let* ([source (vector 7 9)]
             [target (vector-copy source)])
        (vector-set! target 0 42)
        (list (vector-ref source 0) (vector-ref target 0)))
      (returned (7 42)))
     (box-read-across-mutation
      (let* ([b (box 7)]
             [before (unbox b)]
             [result (set-box! b 9)])
        (list before (unbox b) (void? result)))
      (returned (7 9 #t)))
     (copy-argument-value-count
      (let ([seen '()])
        (define (mark tag value)
          (set! seen (cons tag seen))
          value)
        (define result
          (observe-single-result
           (lambda ()
             (vector-copy! (mark 'dest (vector 1 2))
                           (begin (mark 'index #f) (values 0 1))
                           (mark 'source (vector 3 4))))))
        (list result (reverse seen)))
      (returned (arity (dest index))))
     (collection-lexical-shadow
      (let ([bytes-ref (lambda (b i) (values i b))])
        (let ([r (bytes-ref #"a" 0)]) r))
      arity))))

(define module-collection-call-cases
  '((collection-renamed-unbox (renamed-unbox (box 42)) (returned 42))
    (collection-renamed-bytes-ref (renamed-bytes-ref #"a" 0) (returned 97))
    (collection-renamed-copy
     (let ([v (vector 1 2)])
       (renamed-vector-copy! v 1 '#(3))
       (vector->list v))
     (returned (1 3)))))
