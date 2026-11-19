;; Focused letrec/letrec-values regression suite.
;;
;; Keep this file in the same result-tree style as `test-basics.rkt`,
;; so it can be compiled and inspected the same way.
;;
;; Compile this file with `--no-stdlib`.

(list
 (list "3. Syntactic Forms"
       (list "3.x Recursive Bindings"
             (list
              (list "letrec basics"
                    (and
                     (equal? (letrec () 12) 12)
                     (equal? (letrec ([x 12]) x) 12)
                     (equal? (letrec ([x 12] [y 13]) (+ x y)) 25)))
              (list "letrec recursive procedures"
                    (and
                     (equal? (letrec ([fact (lambda (n)
                                              (if (= n 0)
                                                  1
                                                  (* n (fact (- n 1)))))])
                               (fact 5))
                             120)
                     (equal? (letrec ([even?
                                       (lambda (n)
                                         (if (= n 0) #t (odd? (- n 1))))]
                                      [odd?
                                       (lambda (n)
                                         (if (= n 0) #f (even? (- n 1))))])
                               (list (even? 10) (odd? 11)))
                             '(#t #t))))
              (list "letrec mixed simple and lambda bindings"
                    (and
                     (equal? (letrec ([x 12]
                                      [f (lambda () x)])
                               (f))
                             12)
                     (equal? (letrec ([f (lambda () 1)])
                               'ok)
                             'ok)
                     (equal? (letrec ([f (lambda () (f))])
                               'ok)
                             'ok)
                     (equal? (letrec ([f (case-lambda [() 1])])
                               'ok)
                             'ok)
                     (equal? (letrec ([f (case-lambda [() (f)])])
                               'ok)
                             'ok)
                     (equal? (letrec ([x 12]
                                      [f (lambda (n) (set! x n))]
                                      [g (lambda () x)])
                               (f 99)
                               (g))
                             99)))
              (list "letrec order-sensitive initialization"
                    (equal? (let ([events '()])
                              (letrec ([x (begin (set! events (cons 'x events))
                                                 12)]
                                       [y (begin (set! events (cons 'y events))
                                                 (+ x 1))]
                                       [z (begin (set! events (cons 'z events))
                                                 (+ y 1))])
                                 (list z (reverse events))))
                            '(14 (x y z))))
              (list "letrec pure begin0"
                    (and
                     (equal? (letrec ([x (begin0 12 13 14)]) x)
                             12)
                     (equal? (letrec ([x (begin0 (if #t 7 8)
                                                   (begin 1 2)
                                                   (+ 3 4))])
                               x)
                             7)))
              (list "letrec nested forms"
                    (and
                     (equal? (letrec ([f (letrec ([g (lambda (x) (* x 2))])
                                           (lambda (n) (g n)))])
                               (f 6))
                             12)
                     (equal? (letrec ([f (let-values ([(a) 10])
                                        (lambda () a))])
                               (f))
                             10)
                     (equal? (letrec ([x (let-values ([(a) (box 10)])
                                         a)])
                               (unbox x))
                             10)
                     (equal? (letrec ([x (letrec ([f (lambda () 1)])
                                           (cons (f) 2))])
                               x)
                             '(1 . 2))))
              ;; The minimal repro used to leave g free after remapping it to f.
              (list "letrec remap: self recursion (minimal repro)"
                    (equal? (letrec ([f (letrec ([g (lambda (n)
                                                     (if (= n 0) 'done (g (- n 1))))])
                                         g)])
                              (f 2))
                            'done))
              (list "letrec remap: mutual recursion"
                    (equal? (letrec-values ([(even-proc odd-proc)
                                            (letrec ([even-inner
                                                      (lambda (n)
                                                        (if (= n 0)
                                                            #t
                                                            (odd-inner (- n 1))))]
                                                     [odd-inner
                                                      (lambda (n)
                                                        (if (= n 0)
                                                            #f
                                                            (even-inner (- n 1))))])
                                              (values even-inner odd-inner))])
                              (list (even-proc 4) (odd-proc 4)
                                    (even-proc 5) (odd-proc 5)))
                            '(#t #f #f #t)))
              (list "letrec remap: nested lambda capture"
                    (equal? (letrec ([f (letrec ([g (lambda (n)
                                                     (lambda ()
                                                       (if (= n 0)
                                                           'done
                                                           ((g (- n 1))))))])
                                         g)])
                              ((f 2)))
                            'done))
              (list "letrec remap: shadowed formal and quoted name"
                    (equal? (letrec ([f (letrec ([g (lambda (n)
                                                     (if (= n 0)
                                                         ((lambda (g) (list g 'g)) 'shadowed)
                                                         (g (- n 1))))])
                                         g)])
                              (f 2))
                            '(shadowed g)))
              (list "letrec remap: shadowed mutable local"
                    (equal? (letrec ([f (letrec ([g (lambda (n)
                                                     (if (= n 0)
                                                         (let ([g 7])
                                                           (set! g (+ g 1))
                                                           g)
                                                         (g (- n 1))))])
                                         g)])
                              (f 2))
                            8))
              (list "letrec remap: shadowed outer name"
                    (equal? (letrec ([f (letrec ([g (lambda (n)
                                                     (let ([f 'shadowed])
                                                       (if (= n 0)
                                                           f
                                                           (g (- n 1)))))])
                                         g)])
                              (f 2))
                            'shadowed))
              (list "letrec remap: nonrecursive let-values"
                    (equal? (letrec ([f (let ([g (lambda (n) (+ n 1))])
                                         g)])
                              (list (f 2) (object-name f) (procedure-arity f)))
                            '(3 g 1)))
              (list "letrec remap: case-lambda recursion and procedure identity"
                    (equal? (letrec ([f (letrec ([g (case-lambda
                                                     [() g]
                                                     [(n) (if (= n 0)
                                                              'done
                                                              (g (- n 1)))])])
                                         g)])
                              (list (eq? (f) f) (f 2)
                                    (object-name f) (procedure-arity f)))
                            '(#t done g (0 1))))
              (list "letrec constructor and self reference"
                    (equal? (letrec ([x (cons (lambda () x) '())])
                              (and (pair? x)
                                   (procedure? (car x))
                                   (eq? ((car x)) x)))
                            #t))
              (list "letrec assignment to recursive variable"
                    (equal? (letrec ([f (lambda (g)
                                          (set! f g)
                                          (f))])
                              (f (lambda () 12)))
                            12))
              (list "letrec constructor boundaries"
                    (and
                     (equal? (letrec ([x (box 12)])
                               (unbox x))
                             12)
                     (equal? (letrec ([x (box-immutable 13)])
                               (unbox x))
                             13)
                     (equal? (letrec ([x (make-hasheq)])
                               (hash-set! x 'a 14)
                               (hash-ref x 'a))
                             14)
                     (equal? (let ([events '()])
                               (letrec ([x (begin (set! events (cons 'x events))
                                                  (box 21))]
                                        [y (begin (set! events (cons 'y events))
                                                  (unbox x))])
                                 (list y (reverse events))))
                             '(21 (x y)))))
              (list "letrec allocation identity"
                    (and
                     (equal? (letrec ([x (box 12)]
                                      [y (box 12)])
                               (eq? x y))
                             #f)
                     (equal? (letrec ([x (list 1 2)]
                                      [y x])
                               (eq? x y))
                             #t)
                     (equal? (letrec ([x (vector 1)]
                                      [y (box x)])
                               (eq? (unbox y) x))
                             #t)))
              (list "letrec accessor boundaries"
                    (and
                     (equal? (letrec ([x (cons 1 2)]
                                      [y (car x)])
                               y)
                             1)
                     (equal? (let ([events '()])
                               (letrec ([x (begin (set! events (cons 'x events))
                                                  (cons 11 12))]
                                        [y (begin (set! events (cons 'y events))
                                                  (car x))]
                                        [z (begin (set! events (cons 'z events))
                                                  (cdr x))])
                                 (list y z (reverse events))))
                             '(11 12 (x y z)))))
              (list "letrec allocating chains"
                    (and
                     (equal? (let ([events '()])
                               (letrec ([x (begin (set! events (cons 'x events))
                                                  (list 1 2 3))]
                                        [y (begin (set! events (cons 'y events))
                                                  (vector (car x) (cadr x)))]
                                        [z (begin (set! events (cons 'z events))
                                                  (+ (vector-ref y 0)
                                                     (vector-ref y 1)))])
                                 (list z (reverse events))))
                             '(3 (x y z)))
                     (equal? (let ([events '()])
                               (letrec ([x (begin (set! events (cons 'x events))
                                                  (box 30))]
                                        [y (begin (set! events (cons 'y events))
                                                  (list (unbox x) (unbox x)))]
                                        [z (begin (set! events (cons 'z events))
                                                  (+ (car y) (cadr y)))])
                                 (list z (reverse events))))
                             '(60 (x y z)))))
              (list "letrec allocation before failing read"
                    (equal? (with-handlers ([exn? (lambda (_ex) 'raised)])
                              (let ([events '()])
                                (letrec ([x (begin (set! events (cons 'x events))
                                                   (vector 1 2))]
                                         [y (begin (set! events (cons 'y events))
                                                   (car 17))]
                                         [z (begin (set! events (cons 'z events))
                                                   (vector-ref x 0))])
                                  (list z (reverse events)))))
                            'raised))
              (list "letrec exception order"
                    (and
                     (equal? (let ([events '()])
                               (with-handlers ([exn? (lambda (_ex)
                                                       (reverse events))])
                                 (letrec ([x (begin (set! events (cons 'x events))
                                                    (box 1))]
                                          [y (begin (set! events (cons 'y events))
                                                    (car 17))]
                                          [z (begin (set! events (cons 'z events))
                                                    (unbox x))])
                                   z)))
                             '(x y))
                     (equal? (let ([events '()])
                               (with-handlers ([exn? (lambda (_ex)
                                                       (list 'raised (reverse events)))])
                                 (letrec-values ([(x) (begin (set! events (cons 'x events))
                                                             (vector 1 2))]
                                                 [(y) (begin (set! events (cons 'y events))
                                                             (car 17))])
                                   x)))
                             '(raised (x y)))))
              (list "letrec-values basics"
                    (and
                     (equal? (letrec-values ([(x) 1]) x) 1)
                     (equal? (letrec-values ([(x y) (values 1 2)])
                               'ok)
                             'ok)
                     (equal? (letrec-values ([(x y) (values 1 2)])
                               (+ x y))
                             3)
                     (equal? (letrec-values ([(x y z) (values 1 2 3)])
                               (+ x y z))
                             6)
                     (equal? (letrec-values ([(p q) (begin 0 (values 1 2))])
                               (+ p q))
                             3)
                     (equal? (letrec-values ([(p q) (if #t
                                                        (values 1 2)
                                                        (values 3 4))])
                               (+ p q))
                             3)
                     (equal? (letrec-values ([(p q) (begin0 (values 1 2) 9)])
                               (+ p q))
                             3)
                     (equal? (letrec-values ([(f g) (values (lambda () 1)
                                                            (lambda () 2))])
                               (list (f) (g)))
                             '(1 2))
                     (equal? (letrec-values ([(f g) (values (case-lambda
                                                              [() 1])
                                                             (case-lambda
                                                               [() 2]))])
                               (list (f) (g)))
                             '(1 2))
                     (equal? (letrec-values ([(u v) (let-values ([(a b) (values 1 2)])
                                                      (values a b))])
                               (+ u v))
                             3)
                     (equal? (letrec-values ([(f) (lambda () 11)])
                               (f))
                             11)))
              (list "letrec-values dead bindings"
                    (and
                     (equal? (let ([events '()])
                               (letrec-values ([(x y) (begin (set! events (cons 'xy events))
                                                             (values 1 2))])
                                 (list 'ok (reverse events))))
                             '(ok (xy)))
                     (equal? (letrec-values ([(f g) (values (lambda () 1)
                                                            (lambda () 2))])
                               'ok)
                             'ok)
                     (equal? (letrec-values ([(f g) (values (case-lambda
                                                              [() 1])
                                                             (case-lambda
                                                               [() 2]))])
                               'ok)
                             'ok)
                     (equal? (letrec ([f (case-lambda [() (g)])]
                                      [g (case-lambda [() (f)])])
                               'ok)
                             'ok)
                     (equal? (letrec-values ([(f g) (values (case-lambda
                                                              [() (g)])
                                                             (case-lambda
                                                               [() (f)]))])
                               'ok)
                             'ok)
                     (equal? (letrec ([f (lambda () (g))]
                                      [g (lambda () (f))])
                               'ok)
                             'ok)
                     (equal? (letrec-values ([(f g) (values (lambda () (g))
                                                            (lambda () (f)))])
                               'ok)
                             'ok)
                     (equal? (let ([events '()])
                               (letrec-values ([(x y) (values (begin (set! events (cons 'x events))
                                                                    1)
                                                              (begin (set! events (cons 'y events))
                                                                    2))])
                                 (list 'ok (reverse events))))
                             '(ok (x y)))))
              (list "letrec-values mixed recursive references"
                    (and
                     (equal? (letrec-values ([(x) 12]
                                             [(f) (lambda () x)])
                               (f))
                             12)
                     (equal? (letrec-values ([(f) (lambda () g)]
                                             [(g) 11])
                               (f))
                             11)
                     (equal? (letrec-values ([(f g) (letrec-values ([(a b) (values (lambda () 1)
                                                                                      (lambda () 2))])
                                                       (values a b))])
                               (list (f) (g)))
                             '(1 2))
                     (equal? (letrec-values ([(f g) (letrec-values ([(a b) (values (case-lambda
                                                                                       [() 1])
                                                                                      (case-lambda
                                                                                        [() 2]))])
                                                        (values a b))])
                               (list (f) (g)))
                             '(1 2))
                     (equal? (letrec-values ([(f) (begin 0 (lambda () 1))])
                               (f))
                             1)))
              (list "letrec-values order-sensitive initialization"
                    (equal? (let ([events '()])
                              (letrec-values ([(x) (begin (set! events (cons 'x events))
                                                          5)]
                                              [(y) (begin (set! events (cons 'y events))
                                                          (+ x 7))])
                                (list y (reverse events))))
                            '(12 (x y))))
              (list "letrec-values mixed allocation and identity"
                    (and
                     (equal? (letrec-values ([(bx) (box 7)]
                                             [(by) bx])
                               (eq? bx by))
                             #t)
                     (equal? (letrec-values ([(mx my) (values (box 7) 9)])
                               (list (unbox mx) my))
                             '(7 9))
                     (equal? (letrec-values ([(u v) (let-values ([(a b) (values (box 7) 9)])
                                                      (values a b))])
                               (list (unbox u) v))
                             '(7 9))
                     (equal? (letrec-values ([(x) (box 7)]
                                             [(y) (box 7)])
                               (eq? x y))
                             #f)
                     (equal? (let ([events '()])
                               (letrec-values ([(x) (begin (set! events (cons 'x events))
                                                           (list 1 2))]
                                               [(y) (begin (set! events (cons 'y events))
                                                           x)]
                                               [(z) (begin (set! events (cons 'z events))
                                                           (eq? x y))])
                                 (list z (reverse events))))
                             '(#t (x y z)))))
              (list "letrec begin and checked-but-ok"
                    (and
                     (equal? (procedure?
                              (letrec ([x (begin (lambda () y)
                                                  (lambda () z))]
                                       [y 5]
                                       [z 6])
                                x))
                             #t)
                     (equal? (procedure?
                              (letrec ([y (lambda () (letrec ([x x]) x))])
                                y))
                             #t)
                     (equal? (let-values (((_tri)
                                           (letrec-values (((all-types) 1))
                                             (lambda (x) all-types))))
                               (letrec-values (((quad-super-type) _tri)
                                               ((offsets)
                                                (map quad-super-type
                                                     (list 1))))
                                 offsets))
                             '(1))
                     (equal? (let ([save #f])
                               (let ([indirect (lambda (f) (set! save f))]
                                     [also-indirect (lambda () 8)])
                                 (letrec ([x (indirect
                                              (lambda ()
                                                (set! x (also-indirect))
                                                x))])
                                   'ok)
                                 (save)))
                             8)
                     (equal? (procedure?
                              (let ([proc
                                (letrec ([x (letrec ([v (lambda () x)])
                                                  v)])
                                       x)])
                                (proc)))
                             #t)
                     (equal? (letrec ([x 'a])
                               (letrec ([y 'b])
                                 #f
                                 (set! x y))
                               (eq? x 'b))
                             #t)
                     (equal? (let ([base 20])
                               (letrec ([f (lambda (x)
                                             (if (= x 0)
                                                 base
                                                 (+ (f (- x 1)) 1)))])
                                 (f 10)))
                             30)
                     (equal? (letrec ([x 3]
                                      [y x])
                               (+ x y))
                             6)
                     (equal? (letrec ([f 12]
                                      [g (lambda () f)])
                               (g))
                             12)
                     (equal? (letrec ([f 12]
                                      [g (lambda (n) (set! f n))])
                               (g 130)
                               f)
                             130)
                     (equal? (letrec ([f (let ([n 0])
                                           (lambda ()
                                             (set! n (+ n 1))
                                             n))])
                               (letrec ([x (f)]
                                        [y (f)])
                                 (list x y)))
                             '(1 2))
                     (equal? (letrec ([f (letrec ([g (lambda (x) (* x 2))])
                                           (lambda (n) (g (* n 2))))])
                               (f 12))
                             48)
                     (equal? (letrec ([f (lambda (f n)
                                           (if (= n 0)
                                               1
                                               (* n (f f (- n 1)))))])
                               (f f 5))
                             120)
                     (equal? (let ([f (lambda (f)
                                        (lambda (n)
                                          (if (= n 0)
                                              1
                                              (* n (f (- n 1))))))])
                               (letrec ([fix
                                         (lambda (f)
                                           (f (lambda (n) ((fix f) n))))])
                                 ((fix f) 5)))
                             120)
                     (equal? (letrec ([a 12]
                                      [b (+ a 5)]
                                      [c (+ b a)])
                               c)
                             29)
                     (equal? (letrec ([a 3]
                                      [b (cons (lambda () a)
                                               (lambda (x) (set! a x)))])
                               ((cdr b) 17)
                               (list a ((car b))))
                             '(17 17))
                     (equal? (letrec ([m (let ([f (lambda () n)])
                                           f)]
                                      [n (cons 1 2)])
                               n)
                             '(1 . 2))
                     (equal? (letrec ([a (letrec ([b (lambda () c)]
                                                  [d 0])
                                           b)]
                                      [c (cons 1 2)])
                               (letrec ([m (lambda () n)]
                                        [n (cons 3 4)])
                                 (cons (m) n)))
                             '((3 . 4) 3 . 4))
                     (equal? (letrec ([a (letrec ([b (lambda () (lambda () c))]
                                                  [d (b)])
                                           d)]
                                      [c (cons 1 2)])
                               (letrec ([m (lambda () n)]
                                        [n (cons 3 4)])
                                 (cons c (cons (m) n))))
                             '((1 . 2) (3 . 4) 3 . 4))
                     (equal? (letrec ([a (letrec ([b (lambda () (lambda () c))]
                                                  [d (b)])
                                           d)]
                                      [c (cons 1 2)])
                               (letrec ([m (lambda () n)]
                                        [n (cons c 4)])
                                 (cons (a) (cons (m) n))))
                             '((1 . 2) ((1 . 2) . 4) (1 . 2) . 4))
                     (equal? (letrec ([a (letrec ([b (lambda () c)]
                                                  [c (cons 1 2)])
                                           (b))]
                                      [d a])
                               d)
                             '(1 . 2))
                     (equal? (letrec ([a (let ([x 0])
                                           (lambda () x))]
                                      [b (let ([y 2])
                                           (* y (a)))])
                               b)
                             0)
                     (equal? (letrec ([a (lambda () b)]
                                      [b (lambda () c)]
                                      [c (a)])
                               (procedure? c))
                             #t)
                     (equal? (letrec ([a (lambda () b)]
                                      [b (lambda () c)]
                                      [c (a)])
                               (eq? (c) c))
                             #t)
                     (equal? (letrec ([b 3]
                                      [a (set! b 0)])
                               17)
                             17)
                     (equal? (letrec ([a (lambda () c)]
                                      [b (if #t a (a))]
                                       [c (cons 1 2)])
                               (b))
                             '(1 . 2))
                     (equal? (letrec ([a (lambda (n) (n 0))]
                                      [b (a (lambda (x)
                                              (if (zero? x)
                                                  #f
                                                  c)))]
                                      [c #t])
                               b)
                             #f)))
              (list "letrec variable error paths"
                    (and
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([x x]) x))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([x y] [y 5]) y))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([y x]
                                        [x 3])
                                 (+ x y)))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec-values ([(x y) (values (lambda () z)
                                                              (lambda () z))]
                                               [(z) (y)])
                                 z))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([B (begin (set! B B) 1)])
                                 1))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (set! b 0)]
                                        [b 3])
                                 17))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([m (let ([f (lambda () n)])
                                             (f))]
                                        [n (cons 1 2)])
                                 n))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (list (begin
                                       (letrec ([x (set! x x)])
                                         0)
                                       0)))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (let ([indirect (lambda (f) (f))])
                                 (letrec ([x (indirect
                                              (lambda ()
                                                (set! x (+ 1 0))
                                                x))])
                                   'ok)))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([x ((lambda l z) 5)]
                                        [z 5])
                                 x))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([q (lambda () s)]
                                        [r (q)]
                                        [s 5])
                                 r))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([f (lambda () (letrec ([x x]) 5))]
                                        [g (f)])
                                 g))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (letrec ([y (lambda () x)])
                                             (lambda () (y)))]
                                        [x (a)])
                                 x))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (letrec ([x (lambda () (y))]
                                                    [y (lambda () a)])
                                             (x))])
                                 a))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([w (lambda () r)]
                                        [z (lambda () 5)]
                                        [x (set! z w)]
                                        [y (set! x (z))]
                                        [r 5])
                                 x))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([x (letrec ([v (lambda () y)]) v)]
                                        [y (x)])
                                 y))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a 1]
                                        [b (set! a (lambda () c))]
                                        [c (a)])
                                 c))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([b (let ([d (lambda () c)])
                                             (d))]
                                        [c 1])
                                 b))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([b (let-values ([(a) 5]
                                                        [(e d) (values 1
                                                                       (lambda () c))])
                                             (d))]
                                        [c 1])
                                 b))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([b (let-values ([(e d) (values 1
                                                                       (lambda () c))]
                                                        [(a) 5])
                                             (d))]
                                        [c 1])
                                 b))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([b (let ([e (lambda ()
                                                      (let ([d (lambda () c)])
                                                        (d)))])
                                             (e))]
                                        [c 1])
                                 b))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (lambda () c)]
                                        [b (let ([d a]) (d))]
                                        [c (cons 1 2)])
                                 b))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (let ([d (lambda () c)]) (d))]
                                        [b a]
                                        [c (cons 1 2)])
                                 b))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (lambda () c)]
                                        [b (lambda (f) (f))]
                                        [d (b a)]
                                        [c (cons 1 2)])
                                 d))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (lambda () c)]
                                        [b (lambda () a)]
                                        [d ((b))]
                                        [c (cons 1 2)])
                                 d))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (lambda () c)]
                                        [b (if #t (a) a)]
                                        [c (cons 1 2)])
                                 b))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (letrec ([b (lambda () c)]
                                                    [d (b)]
                                                    [c (cons 1 2)])
                                             d)])
                                 a))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (letrec ([b (lambda () c)]
                                                    [d c])
                                             b)]
                                        [c (cons 1 2)])
                                 (letrec ([m (lambda () n)]
                                          [n (cons 3 4)])
                                   (cons (m) n))))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (lambda () c)]
                                        [b (lambda () a)]
                                        [c ((b))]
                                        [d (cons 1 2)])
                                 d))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (letrec ([a (lambda (n) (n 0))]
                                        [b (a (lambda (x)
                                                (if (zero? x)
                                                    c
                                                    #f)))]
                                        [c #t])
                                 b))
                             'raised)
                     (equal? (with-handlers ([exn:fail:contract:variable?
                                              (lambda (_ex) 'raised)])
                               (let ()
                                 (define b (ciao))
                                 (define (ciao)
                                   123)
                                 #t))
                             'raised)
                     (equal? (let ()
                               (define-syntax a
                                 (syntax-rules ()
                                   ((_ x c)
                                    (begin
                                      (define x (lambda () y))
                                      (define y c)))))
                               (a one 1)
                               (one))
                             1)
                     (equal? (let ()
                               (define-syntax a
                                 (syntax-rules ()
                                   ((_ x c)
                                    (begin
                                      (define y c)
                                      (define x (lambda () y))))))
                               (a one 1)
                               (one))
                             1)
                     (equal? (with-handlers ([exn:fail? (lambda (_ex) 'raised)])
                               (let ()
                                 (define-syntax a
                                   (syntax-rules ()
                                     ((_ var exp)
                                      (begin
                                        (define secret exp)
                                        (define var
                                          (lambda ()
                                            (set! secret (+ secret 17))
                                            secret))))))
                                 (a x 0)
                                 secret))
                             'raised)))
              ))))
