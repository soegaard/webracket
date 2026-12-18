#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/system
         "../benchmarks/closures/run.rkt")

(define-runtime-path root "..")

;; check-program : list? any/c [boolean?] -> string?
;;   Compare a split WebRacket program with Racket and return its application WAT.
(define (check-program forms expected [check-runtime? #f])
  (define program `(let () ,@forms))
  (parameterize ([current-namespace (make-base-namespace)])
    (namespace-require 'racket/unsafe/ops)
    (check-equal? (eval program) expected))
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
      (when check-runtime?
        (define runtime
          (for/first ([path (in-list (directory-list work #:build? #t))]
                      #:when (regexp-match? #rx"webracket-runtime-.*[.]compact[.]wat$" path))
            (file->string path)))
        ;; Generic constructors must use the module's lazy metadata getter.
        (check-regexp-match
         #rx"call [$]make-struct/array [(]local.get [$]name[)] [(]call [$]procedure-info[.][0-9]+[)]"
         runtime))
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

(module+ test
  (test-case "indexed procedures handle inherited offsets, apply, bounds and arity"
    (check-program
     '((struct p (x))
       (define-values (t make pred get put) (make-struct-type 'item struct:p 2 0))
       (define v (make 3 4 5))
       (define (attempt thunk)
         (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)]
                         [exn:fail:contract? (lambda (_) 'contract)])
           (thunk)))
       (define changed (put v 0 6))
       (apply put (list v 1 7))
       (list (void? changed) (p-x v) (apply get (list v 0)) (get v 1)
             (procedure-arity get) (procedure-arity put)
             (attempt (lambda () (get v 2)))
             (attempt (lambda () (put v 'bad 8)))
             (attempt (lambda () (put (p 1) 0 8)))
             (attempt (lambda () (put v 0)))))
     '(#t 3 6 7 2 3 contract contract contract arity))))

(module+ test
  (test-case "plain inherited constructors accept only their exact width"
    (define wat
      (check-program
       '((struct p (x))
         (struct m p (y))
         (struct c m (z))
         (struct wide c (w))
         (define seen '())
         (define (mark x) (set! seen (cons x seen)) x)
         (define (build f) (f (mark 1) (mark 2) (mark 3)))
         (define v (build c))
         (define w (wide 4 5 6 7))
         (list (p-x v) (m-y v) (c-z v) (reverse seen)
               (p-x w) (wide-w w) (procedure-arity c)
               (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)])
                 (build m))))
       '(1 2 3 (1 2 3) 4 7 3 arity)))
    (check-regexp-match #rx"struct.get [$]StructConstructorProcedure [$]direct-arity" wat))

  (test-case "inherited automatic fields and guarded parents bypass direct construction"
    (check-program
     '((struct parent (x [a #:auto]) #:auto-value 42)
       (struct child parent (y))
       (struct guarded (x) #:guard (lambda (x name) (add1 x)))
       (struct derived guarded (y))
       (define (build f) (f 7 11))
       (define v (build child))
       (define g (build derived))
       (list (parent-x v) (parent-a v) (child-y v)
             (guarded-x g) (derived-y g)
             (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)])
               (child 1 2 3))))
     '(7 42 11 8 11 arity))))

(module+ test
  (test-case "field access agrees across inherited offsets, reflection and aliases"
    (check-program
     '((struct parent (x) #:transparent #:mutable)
       (struct child parent (y z) #:transparent #:mutable)
       (struct large child (q) #:transparent #:mutable)
       (define a (child 1 2 3))
       (define b (large 2 3 4 5))
       (define same a)
       (set-parent-x! a 7)
       (set-child-y! same 200)
       (set-child-z! b 42)
       (define before (list (parent-x a) (child-y a) (child-z a) (child-z b)))
       (define snap (struct->vector a))
       (set-child-z! a 'ok)
       (set-parent-x! same 100)
       (define other (apply child '(100 200 ok)))
       (list before snap (child-z same) (parent-x a) (large-q b)
             (equal? a other) (eq? a same)
             (= (equal-hash-code a) (equal-hash-code other))
             (struct->vector same)))
     '((7 200 3 42) #(struct:child 7 200 3) ok 100 5 #t #t #t
       #(struct:child 100 200 ok)))))

(module+ test
  (test-case "certified small constructors use slots and larger constructors use arrays"
    (define wat
      (check-program
       '((struct one (x) #:transparent)
         (struct two (x y) #:transparent #:mutable)
         (struct three (x y z) #:transparent)
         (struct four (x y z w) #:transparent)
         (struct callable (f) #:property prop:procedure 0)
         (define a (one #f))
         (define b (two 1 #f))
         (define c (three 1 2 3))
         (define d (four 1 2 3 4))
         (set-two-y! b 5)
         (define snapshot (struct->vector b))
         (set-two-x! b 9)
         (list (struct->vector a) snapshot (two-x b) (two-y b)
               (struct->vector c) (four-w d) ((callable add1) 4)
               (equal? (apply two '(9 5)) b)))
       '(#(struct:one #f) #(struct:two 1 5) 9 5 #(struct:three 1 2 3) 4 5 #t)
       #t))
    (check-regexp-match #px"local.get [$]desc[)]\\s+[(]ref.null [$]Array" wat)
    (check-regexp-match #px"local.get [$]desc[)]\\s+[(]array.new_fixed [$]Array 4 " wat)))

(module+ test
  (test-case "unsafe field operations agree with checked access before and after materialization"
    (void
     (check-program
      '((struct cell (x y z) #:transparent #:mutable)
        (struct wide cell (w) #:mutable)
        (define a (cell #f 'old 3))
        (define b (wide 4 5 6 7))
        (define x (void? (unsafe-struct-set! a 0 11)))
        (define z (void? (unsafe-struct*-set! a 2 33)))
        (define before (list (unsafe-struct*-ref a 0) (unsafe-struct-ref a 1) (cell-z a)))
        (define miss (unsafe-struct*-cas! a 1 'wrong 'new))
        (define hit (unsafe-struct*-cas! a 1 'old 'new))
        (define snapshot (struct->vector a))
        (unsafe-struct-set! a 2 66)
        (set-cell-x! a 44)
        (unsafe-struct*-set! b 3 77)
        (list x z before miss hit snapshot (unsafe-struct-ref a 0)
              (cell-y a) (cell-z a) (unsafe-struct*-ref b 3) (wide-w b)))
      '(#t #t (11 old 33) #f #t #(struct:cell 11 new 33) 44 new 66 77 77)))))
