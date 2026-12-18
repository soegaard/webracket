#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/system
         "../benchmarks/closures/run.rkt")

(define-runtime-path root "..")

;; check-program : list? any/c -> string?
;;   Compare a split WebRacket program with Racket and return its application WAT.
(define (check-program forms expected)
  (define program `(let () ,@forms))
  (check-equal? (eval program (make-base-namespace)) expected)
  (define local (build-path root "local"))
  (make-directory* local)
  (define work (make-temporary-file "structure-calls-~a" 'directory local))
  (dynamic-wind
    void
    (lambda ()
      (call-with-output-file (build-path work "calls.rkt")
        (lambda (out) (write `(format "~s" ,program) out)))
      (parameterize ([current-directory root]) (compile! work "calls"))
      (define output
        (parameterize ([current-directory work])
          (with-output-to-string
            (lambda () (check-true (system* (find-executable-path "node") "calls.js"))))))
      (check-equal? (read (open-input-string output)) expected)
      (file->string (build-path work "calls.wat")))
    (lambda () (delete-directory/files work))))

(module+ test
  (test-case "guards transform inherited prefixes, skip plain ancestors and see the original name"
    (check-program
     '((define log '())
       (struct base (x) #:guard (lambda (x name)
                                  (set! log (cons (list name x) log))
                                  (+ x 1)))
       (struct middle base ([a #:auto]) #:auto-value 'extra)
       (struct child middle (y) #:guard (lambda (x y name)
                                          (set! log (cons (list name x y) log))
                                          (values (+ x 2) (+ y 3))))
       (struct leaf child (z))
       (struct tip leaf ())
       (define v (tip 7 11 13))
       (list (base-x v) (middle-a v) (child-y v) (leaf-z v) log
             (base-x (middle 7))))
     '(10 extra 14 13 ((tip 9) (tip 7 11)) 8)))

  (test-case "inherited guards must return exactly the ancestor's init count"
    (check-program
     '((define (attempt thunk)
         (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)]) (thunk)))
       (struct zero () #:guard (lambda (name) (values)))
       (struct good zero (x))
       (struct wrong-zero () #:guard (lambda (name) 10))
       (struct a wrong-zero (x))
       (struct one (x) #:guard (lambda (x name) (values x x)))
       (struct b one (y))
       (struct two (x y) #:guard (lambda (x y name) x))
       (struct c two (z))
       (list (good-x (good 42))
             (attempt (lambda () (a 1)))
             (attempt (lambda () (b 1 2)))
             (attempt (lambda () (c 1 2 3)))))
     '(42 arity arity arity))))

(module+ test
  (test-case "field mutators retain their identity, receiver checks and generic entry"
    (check-program
     '((struct p (x) #:mutable)
       (struct c p (y) #:mutable)
       (define v (c 1 2))
       (define (update! setter value) (setter v value))
       (define changed (update! set-p-x! 3))
       (apply set-c-y! (list v 4))
       (list (void? changed) (p-x v) (c-y v)
             (struct-mutator-procedure? set-p-x!) (procedure-arity set-p-x!)
             (with-handlers ([exn:fail:contract? (lambda (_) 'receiver)])
               (set-c-y! (p 0) 7))
             (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)])
               (set-p-x! v))))
     '(#t 3 4 #t 2 receiver arity))))
