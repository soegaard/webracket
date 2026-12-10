#lang racket/base

(provide positional-predicate-names positional-predicate-imports positional-predicate-cases)

(define positional-predicate-imports
  '((require (only-in racket/bool boolean=?)
             (only-in racket/flonum flvector flvector?)
             (only-in webracket/primitives make-instance instance? unsafe-root-continuation-prompt-tag))))

(define predicate-witnesses
  '((byte-pregexp? #px#"x")
    (byte-regexp? #rx#"x")
    (bytes-converter? (bytes-open-converter "UTF-8" "UTF-8"))
    (continuation-mark-key? (make-continuation-mark-key))
    (continuation-mark-set? (current-continuation-marks))
    (continuation-prompt-tag? (unsafe-root-continuation-prompt-tag))
    (environment-variables? (current-environment-variables))
    (ephemeron? (make-ephemeron (box #f) 'sample))
    (flvector? (flvector 1.0))
    (hash-placeholder? (make-hash-placeholder '((a . 1))))
    (impersonator-property?
     (let-values ([(property predicate accessor) (make-impersonator-property 'sample)]) property))
    (inspector? (current-inspector))
    (instance? (make-instance 'sample))
    (mpair? (mcons 1 2))
    (placeholder? (make-placeholder 'sample))
    (pregexp? #px"x")
    (regexp? #rx"x")
    (struct? (let () (struct point (x) #:transparent) (point 1)))
    (thread? (current-thread))
    (unquoted-printing-string? (unquoted-printing-string "sample"))
    (variable-reference? (#%variable-reference))))

(define positional-predicate-names (map car predicate-witnesses))

(define positional-predicate-cases
  (append
   (for/list ([witness (in-list predicate-witnesses)])
     (define name (car witness))
     (define input (cadr witness))
     (list (string->symbol (format "positional-predicate-abi/~a" name))
           `(let ([v ,input])
              (list (,name v) (,name 'other)
                    (runtime-apply ,name (list v))
                    (runtime-apply ,name '(other))))
           '(returned (#t #f #t #f))))
   '((positional-predicate-repeat-repro
      ((lambda (x) (boolean=? (mpair? x) (mpair? x))) (mcons 1 2))
      (returned #t))
     (positional-predicate-discard-repro
      ((lambda (x) (if x (begin (mpair? x) 'done) 'other)) (mcons 1 2))
      (returned done))
     (positional-predicate-unused-binding
      ((lambda (x) (let ([unused (mpair? x)]) 'done)) (mcons 1 2))
      (returned done))
     (positional-predicate-repeat-effects
      (let ([calls 0])
        (define (operand)
          (set! calls (add1 calls))
          (if (= calls 1) (mcons 1 2) 'other))
        (define result (boolean=? (mpair? (operand)) (mpair? (operand))))
        (list result calls))
      (returned (#f 2)))
     (positional-predicate-discard-effects
      (let ([calls 0])
        ((lambda (x) (if x (begin (mpair? (begin (set! calls (add1 calls)) 'other)) calls) -1)) #t))
      (returned 1))
     (positional-predicate-discard-zero
      ((lambda (x) (if x (begin (mpair? (values)) 'done) 'other)) #t)
      arity)
     (positional-predicate-discard-many
      ((lambda (x) (if x (begin (mpair? (values 1 2)) 'done) 'other)) #t)
      arity)
     (positional-predicate-repeat-zero
      (boolean=? (mpair? (values)) (mpair? (values)))
      arity)
     (positional-predicate-repeat-many
      (boolean=? (mpair? (values 1 2)) (mpair? (values 1 2)))
      arity)
     (positional-predicate-shadow-effect
      (let ([calls 0])
        (define (mpair? x) (set! calls (add1 calls)) #t)
        (mpair? 'other)
        calls)
      (returned 1))
     (positional-predicate-comparison-retains-mutation
      (let ([b (box #f)])
        (define result (boolean=? (box-cas! b #f 'new) (box-cas! b #f 'new)))
        (list result (unbox b)))
      (returned (#f new)))
     (positional-predicate-discard-retains-mutation
      (let ([b (box #f)])
        (if b (begin (box-cas! b #f 'new) (unbox b)) #f))
      (returned new))
     (positional-predicate-scc-unused
      ((lambda (x) (letrec-values ([(unused) (mpair? x)]) 'done)) (mcons 1 2))
      (returned done))
     (positional-predicate-scc-wrong-count
      (letrec-values ([(first second) (mpair? 'other)]) 'done)
      arity)
     (positional-predicate-scc-uninitialized
      (letrec-values ([(unused) (mpair? later)] [(later) 'other]) 'done)
      contract))))
