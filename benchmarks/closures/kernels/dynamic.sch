;; Portable subset inspired by Henglein's dynamic type inference benchmark.
;; Monomorphic unary Scheme, with fresh primitive instances at every use.
;; Each type node holds a parent, rank, constructor and child nodes.

;; node : symbol? list? -> vector?
;;   Allocate a singleton class of type variables.
(define (node tag children)
  (vector #f 0 tag children))

;; unknown : -> vector?
;;   Create an unconstrained type.
(define (unknown) (node 'unknown '()))

;; arrow : vector? vector? -> vector?
;;   Construct a procedure type.
(define (arrow arg result) (node 'procedure (list arg result)))

;; find-type! : vector? -> vector?
;;   Find a representative and compress the path.
(define (find-type! t)
  (let ((parent (vector-ref t 0)))
    (if parent
        (let ((root (find-type! parent)))
          (vector-set! t 0 root)
          root)
        t)))

;; link! : vector? vector? -> vector?
;;   Join two distinct roots by rank.
(define (link! a b)
  (let ((x (vector-ref a 1)) (y (vector-ref b 1)))
    (cond ((< x y) (vector-set! a 0 b) b)
          (else
           (when (= x y) (vector-set! a 1 (+ x 1)))
           (vector-set! b 0 a)
           a))))

;; make-dynamic! : vector? -> void?
;;   Mark a conflicting type before propagating through recursive components.
(define (make-dynamic! t)
  (let ((root (find-type! t)))
    (unless (eq? (vector-ref root 2) 'dynamic)
      (vector-set! root 2 'dynamic)
      (for-each make-dynamic! (vector-ref root 3))
      (vector-set! root 3 '()))))

;; equate! : vector? vector? -> void?
;;   Unify type graphs, propagating dynamic through incompatible constructors.
(define (equate! a b)
  (let* ((x (find-type! a)) (y (find-type! b))
         (tx (vector-ref x 2)) (ty (vector-ref y 2)))
    (unless (eq? x y)
      (cond ((or (eq? tx 'unknown) (eq? ty 'unknown))
             (let ((root (link! x y)) (type (if (eq? tx 'unknown) y x)))
               (vector-set! root 2 (vector-ref type 2))
               (vector-set! root 3 (vector-ref type 3))))
            ((eq? tx ty)
             (link! x y)
             (for-each equate! (vector-ref x 3) (vector-ref y 3)))
            (else (make-dynamic! x) (make-dynamic! y))))))

;; primitive-type : symbol? -> vector?
;;   Instantiate arithmetic and curried pair operations.
(define (primitive-type name)
  (case name
    ((inc) (arrow (node 'number '()) (node 'number '())))
    ((zero?) (arrow (node 'number '()) (node 'boolean '())))
    ((cons car cdr)
     (let* ((a (unknown)) (b (unknown)) (p (node 'pair (list a b))))
       (case name
         ((cons) (arrow a (arrow b p)))
         ((car) (arrow p a))
         (else (arrow p b)))))
    (else (error "Unbound name" name))))

;; infer : datum? list? -> vector?
;;   Generate and solve constraints while walking a lexical environment.
(define (infer expr env)
  (cond ((number? expr) (node 'number '()))
        ((boolean? expr) (node 'boolean '()))
        ((symbol? expr)
         (let ((hit (assq expr env)))
           (if hit (cdr hit) (primitive-type expr))))
        (else
         (case (car expr)
           ((lambda)
            (let* ((arg (unknown)) (inner (cons (cons (caadr expr) arg) env)))
              (arrow arg (infer (caddr expr) inner))))
           ((letrec)
            (let* ((binding (caadr expr)) (t (unknown))
                   (inner (cons (cons (car binding) t) env)))
              (equate! t (infer (cadr binding) inner))
              (infer (caddr expr) inner)))
           ((if)
            (equate! (infer (cadr expr) env) (node 'boolean '()))
            (let ((yes (infer (caddr expr) env)))
              (equate! yes (infer (cadddr expr) env))
              yes))
           (else
            (let* ((op (infer (car expr) env)) (arg (infer (cadr expr) env))
                   (out (unknown)))
              (equate! op (arrow arg out))
              out))))))

;; nested-program : integer? -> datum?
;;   Build nested scopes with captured variables and repeated shadowing.
(define (nested-program depth)
  (let loop ((i depth) (body 'x))
    (if (= i 0) (list '(lambda (x) x) (list (list 'lambda '(x) body) 0))
        (loop (- i 1) (list (list 'lambda '(x) body) '(inc x))))))

;; inference-input : -> list?
;;   Prepare programs including recursive functions and incompatible types.
(define (inference-input)
  (cons (nested-program 64)
        '((letrec ((f (lambda (n) (if (zero? n) 0 (inc (f n)))))) (f 10))
          (((lambda (f) (lambda (x) (f (f x)))) inc) 7)
          ((lambda (x) (cdr ((cons 7) x))) #t)
          ((cons 1) #f)
          (lambda (x) (lambda (y) (x y)))
          (if #t 1 #f)
          ((lambda (f) (if #f f 0)) (lambda (x) x))
          ((lambda (x) (if #t (car x) (cdr x))) ((cons 1) #f))
          ((lambda (x) (x x)) (lambda (y) y)))))

;; infer-programs : list? -> list?
;;   Return the inferred outer constructor of every expression.
(define (infer-programs programs)
  (map (lambda (expr) (vector-ref (find-type! (infer expr '())) 2)) programs))
