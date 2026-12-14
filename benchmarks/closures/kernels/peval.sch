;; Functional partial evaluator for Marc Feeley's ten PEVAL inputs.
;; Static values are quoted, dynamic values are residual syntax. The
;; examples bind one local procedure at a time and recurse on argument 1.

;; literal : any -> list?
;;   Keep a static value distinct from residual variable references.
(define (literal value) (list 'quote value))

;; static? : any -> boolean?
;;   Recognize a known argument or folded expression.
(define (static? x) (and (pair? x) (eq? (car x) 'quote)))

(define primitives
  (list (cons '+ +) (cons '- -) (cons '< <) (cons 'cons cons)
        (cons 'car car) (cons 'cdr cdr) (cons 'null? null?) (cons 'eq? eq?)
        (cons 'pair? pair?) (cons 'symbol? symbol?) (cons 'not not)))

;; reduce-call : symbol? list? -> list?
;;   Fold pure primitive calls when every operand is known.
(define (reduce-call op args)
  (define entry (assq op primitives))
  (let loop ((xs args))
    (cond ((not entry) (cons op args))
          ((null? xs) (literal (apply (cdr entry) (map cadr args))))
          ((static? (car xs)) (loop (cdr xs)))
          (else (cons op args)))))

;; extend : list? list? list? -> list?
;;   Bind each formal to its specialized argument in the lexical environment.
(define (extend names args env)
  (if (null? names)
      env
      (cons (cons (car names) (car args)) (extend (cdr names) (cdr args) env))))

;; specialize-binding : list? list? -> any
;;   Unfold recursive calls on static data. For an unknown controlling
;;   argument, retain a recursive definition and residualize its calls.
(define (specialize-binding expr env)
  (define recursive? (eq? (car expr) 'letrec))
  (define binding (car (cadr expr)))
  (define name (car binding))
  (define proc (cadr binding))
  (define params (cadr proc))
  (define body (caddr proc))
  ;; invoke : list? -> any
  ;;   Apply this local procedure to a mixture of syntax and constants.
  (define (invoke args)
    (cond ((and recursive? (not (static? (car args))))
           (let* ((open (extend params params (cons (cons name name) env)))
                  (code (list 'lambda params (specialize body open))))
             (list 'letrec (list (list name code)) (cons name args))))
          (else (specialize body (extend params args (if recursive? scope env))))))
  (define scope (cons (cons name invoke) env))
  (specialize (caddr expr) scope))

;; specialize : any list? -> any
;;   Substitute operands and visit only the selected branch of a static test.
(define (specialize expr env)
  (cond ((symbol? expr) (cdr (assq expr env)))
        ((not (pair? expr)) (literal expr))
        ((eq? (car expr) 'quote) expr)
        ((eq? (car expr) 'if)
         (let ((test (specialize (cadr expr) env)))
           (if (static? test)
               (specialize (if (cadr test) (caddr expr) (cadddr expr)) env)
               (list 'if test (specialize (caddr expr) env) (specialize (cadddr expr) env)))))
        ((memq (car expr) '(let letrec)) (specialize-binding expr env))
        (else
         (let ((binding (assq (car expr) env))
               (args (map (lambda (x) (specialize x env)) (cdr expr))))
           (if (and binding (procedure? (cdr binding)))
               ((cdr binding) args)
               (reduce-call (car expr) args))))))

;; residual : list? list? -> list?
;;   Specialize a guest lambda, leaving only its dynamic parameters.
(define (residual proc args)
  (let loop ((names (cadr proc)) (args args) (env '()) (dynamic '()))
    (cond ((null? names)
           (list 'lambda (reverse dynamic) (specialize (caddr proc) env)))
          ((eq? (car args) '?)
           (loop (cdr names) (cdr args) (cons (cons (car names) (car names)) env)
                 (cons (car names) dynamic)))
          (else (loop (cdr names) (cdr args)
                      (cons (cons (car names) (literal (car args))) env) dynamic)))))

(define example1
  '(lambda (a b c)
     (if (null? a) b (+ (car a) c))))

(define example2
  '(lambda (x y)
     (let ((q (lambda (a b) (if (< a 0) b (- 10 b)))))
       (if (< x 0) (q (- y) (- x)) (q y x)))))

(define example3
  '(lambda (l n)
     (letrec ((add-list
               (lambda (l n)
                 (if (null? l)
                   '()
                   (cons (+ (car l) n) (add-list (cdr l) n))))))
       (add-list l n))))

(define example4
  '(lambda (exp env)
     (letrec ((eval
               (lambda (exp env)
                 (letrec ((eval-list
                            (lambda (l env)
                              (if (null? l)
                                '()
                                (cons (eval (car l) env)
                                      (eval-list (cdr l) env))))))
                   (if (symbol? exp) (lookup exp env)
                     (if (not (pair? exp)) exp
                       (if (eq? (car exp) 'quote) (car (cdr exp))
                         (apply (eval (car exp) env)
                                (eval-list (cdr exp) env)))))))))
       (eval exp env))))

(define example5
  '(lambda (a b)
     (letrec ((funct
               (lambda (x)
                 (+ x b (if (< x 1) 0 (funct (- x 1)))))))
       (funct a))))

(define example6
  '(lambda ()
     (letrec ((fib
               (lambda (x)
                 (if (< x 2) x (+ (fib (- x 1)) (fib (- x 2)))))))
       (fib 10))))

(define example7
  '(lambda (input)
     (letrec ((copy (lambda (in)
                      (if (pair? in)
                        (cons (copy (car in))
                              (copy (cdr in)))
                        in))))
       (copy input))))

(define example8
  '(lambda (input)
     (letrec ((reverse (lambda (in result)
                         (if (pair? in)
                           (reverse (cdr in) (cons (car in) result))
                           result))))
       (reverse input '()))))

(define alphabet '(a b c d e f g h i j k l m n o p q r s t u v w x y z))

;; check-peval : -> boolean?
;;   Check the residual syntax of all ten specializations.
(define (check-peval)
  (and (equal? (residual example1 '((10 11) ? 1)) '(lambda (b) '11))
       (equal? (residual example2 '(? 1)) '(lambda (x) (if (< x '0) (- x) (- '10 x))))
       (equal? (residual example3 '(? 1))
               '(lambda (l)
                  (letrec ((add-list
                            (lambda (l n)
                              (if (null? l) '() (cons (+ (car l) n) (add-list (cdr l) n))))))
                    (add-list l '1))))
       (equal? (residual example3 '((1 2 3) ?))
               '(lambda (n) (cons (+ '1 n) (cons (+ '2 n) (cons (+ '3 n) '())))))
       (equal? (residual example4 '(x ?)) '(lambda (env) (lookup 'x env)))
       (equal? (residual example4 '((f 1 2 3) ?))
               '(lambda (env) (apply (lookup 'f env) '(1 2 3))))
       (equal? (residual example5 '(5 ?))
               '(lambda (b) (+ '5 b (+ '4 b (+ '3 b (+ '2 b (+ '1 b (+ '0 b '0))))))))
       (equal? (residual example6 '()) '(lambda () '55))
       (equal? (residual example7 (list alphabet)) (list 'lambda '() (literal alphabet)))
       (equal? (residual example8 (list alphabet)) (list 'lambda '() (literal (reverse alphabet))))))
