;; Both immediate-call repros use only bootstrap primitives.

;; arity-error? : (-> any) -> boolean?
;;   Require an arity exception instead of accepting an arbitrary failure.
(define (arity-error? thunk)
  (with-handlers ([exn:fail:contract:arity? (lambda (e) #t)])
    (thunk)
    #f))

(displayln
 (list
  (list 'rest-first
        ((case-lambda
           [xs  'first]
           [(x) 'second])
         42))
  (list 'dotted-first
        ((case-lambda
           [(x . xs) 'first]
           [(x y)    'second])
         1 2))
  (list 'duplicate-fixed
        ((case-lambda [(x) 'first] [(y) 'second]) 7))
  (list 'fixed-first
        ((case-lambda [(x) (list 'fixed x)] [xs (cons 'rest xs)]) 7))
  (list 'fixed-skipped
        ((case-lambda [(x) 'wrong] [xs (cons 'rest xs)]) 7 8))
  (list 'zero-rest
        ((case-lambda [xs xs] [() 'wrong])))
  (list 'zero-fixed
        ((case-lambda [() 'fixed] [xs 'wrong])))
  (list 'dotted-minimum
        ((case-lambda [(x . xs) (list x xs)] [(x) 'wrong]) 8))
  (list 'dotted-two-required
        ((case-lambda [(x y . xs) (list x y xs)] [(x y) 'wrong]) 1 2))
  (list 'dotted-rest
        ((case-lambda [(x . xs) (list x xs)] [(x y z) 'wrong]) 1 2 3))
  (list 'dotted-skipped
        ((case-lambda [(x y . xs) 'wrong] [(x) (list 'fixed x)]) 1))
  (list 'overlapping-rest
        ((case-lambda [xs (list 'first xs)] [ys 'wrong]) 1 2 3))
  (list 'overlapping-dotted
        ((case-lambda [(x . xs) (list x xs)] [(x y . ys) 'wrong]) 1 2 3))
  (list 'empty-rest-after-dotted
        ((case-lambda [(x . xs) 'wrong] [xs xs])))
  (list 'multiple-values
        (call-with-values
         (lambda () ((case-lambda [xs (values 'first 1 2)] [(x) 'wrong]) 7))
         list))
  (list 'zero-values
        (call-with-values
         (lambda () ((case-lambda [(x . xs) (values)] [(x) 'wrong]) 7))
         list))
  (list 'lexical-binding
        (let ([x 'outer])
          ((case-lambda [xs (list x xs)] [(x) 'wrong]) 'argument)))
  (list 'evaluation-order
        (let ([trace '()])
          ;; note : any/c -> any/c
          ;;   Record argument and body effects without changing their values.
          (define (note x)
            (set! trace (cons x trace))
            x)
          (define result
            ((case-lambda
               [(x . xs) (note 'body-1) (note 'body-2) (list x xs)]
               [(x y z) (note 'wrong)])
             (note 'a) (note 'b) (note 'c)))
          (list result (reverse trace))))
  (list 'unmatched-effects
        (let ([trace '()])
          ;; note : any/c -> any/c
          ;;   Distinguish evaluated arguments from bodies that must not run.
          (define (note x)
            (set! trace (cons x trace))
            x)
          (define caught?
            (arity-error?
             (lambda ()
               ((case-lambda [(x) (note 'wrong-one)] [(x y z) (note 'wrong-three)])
                (note 'a) (note 'b)))))
          (list caught? (reverse trace))))
  (list 'unmatched-dotted
        (arity-error? (lambda () ((case-lambda [(x . xs) 'wrong] [(x y . ys) 'wrong])))))
  (list 'empty-case-lambda
        (arity-error? (lambda () ((case-lambda)))))))
