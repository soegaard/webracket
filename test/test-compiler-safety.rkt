;; Module-free regressions for the eight compiler reaudit findings.
;; Use bootstrap primitives only; the host harness also runs this as a module.

;; observe : (-> any) -> any/c
;;   Preserve exception classes and arity messages alongside successful values.
(define (observe thunk)
  (with-handlers ([exn:fail:contract:divide-by-zero? (lambda (_) 'divide-by-zero)]
                  ;; Encode the complete message as character codes so bootstrap
                  ;; displayln yields readable data without the write provider.
                  [exn:fail:contract:arity?
                   (lambda (e) (list 'arity (map char->integer (string->list (exn-message e)))))]
                  [exn:fail:contract? (lambda (_) 'contract)])
    (thunk)))

;; These bodies must compile even though the division would fail if called.
(define (unused-division) (/ 1 0))
(define (unused-division-prefix n) (/ 1 0 (if n 2 3)))

(define results
  (list
   ;; Source assignment, including an assignment after the reference and in a
   ;; nested procedure, determines constance before lowering introduces boxes.
   (list 'mutable-local
         (let ([x 0]) (set! x 1) (variable-reference-constant? (#%variable-reference x))))
   (list 'mutable-formal
         ((lambda (x) (set! x 1) (variable-reference-constant? (#%variable-reference x))) 0))
   (list 'assigned-after-reference
         (let ([x 0])
           (begin0 (variable-reference-constant? (#%variable-reference x)) (set! x 1))))
   (list 'captured-assignment
         (let ([x 0])
           (let ([change (lambda () (set! x 1))])
             (change)
             (variable-reference-constant? (#%variable-reference x)))))
   (list 'untaken-assignment
         (let ([x 0])
           (when (char? (read-char (open-input-string ""))) (set! x 1))
           (variable-reference-constant? (#%variable-reference x))))
   (list 'constant-local (let ([x 0]) (variable-reference-constant? (#%variable-reference x))))
   (list 'constant-formal ((lambda (x) (variable-reference-constant? (#%variable-reference x))) 0))
   (list 'shadowed-constant
         (let ([x 0]) (set! x 1)
           (let ([x 2]) (variable-reference-constant? (#%variable-reference x)))))
   (list 'shadowed-mutable
         (let ([x 0])
           (let ([x 2]) (set! x 3))
           (variable-reference-constant? (#%variable-reference x))))
   (list 'recursive-constant
         (letrec ([f (lambda () (variable-reference-constant? (#%variable-reference f)))]) (f)))
   (list 'letrec-initialization
         (letrec-values ([(x y) (values 1 2)])
           (list (variable-reference-constant? (#%variable-reference x))
                 (variable-reference-constant? (#%variable-reference y)))))
   ;; Equal syntax and equal bindings do not imply equal successive results.
   (list 'repeat-boolean-cas
         (let ([b (box #f)])
           (boolean=? (if (box-cas! b #f #t) #t #f) (if (box-cas! b #f #t) #t #f))))
   (list 'repeat-char-cas
         (let ([b (box #f)])
           (char=? (if (box-cas! b #f #t) #\a #\b) (if (box-cas! b #f #t) #\a #\b))))
   (list 'repeat-string-cas
         (let ([b (box #f)])
           (string=? (string (if (box-cas! b #f #t) #\a #\b))
                     (string (if (box-cas! b #f #t) #\a #\b)))))
   (list 'repeat-symbol-cas
         (let ([b (box #f)])
           (symbol=? (if (box-cas! b #f #t) 'a 'b) (if (box-cas! b #f #t) 'a 'b))))
   (list 'repeat-effects
         (let ([b (box #f)])
           (list (char=? (if (box-cas! b #f #t) #\a #\b)
                         (if (box-cas! b #f #t) #\a #\b))
                 (unbox b))))
   (list 'repeat-string-copy
         ((lambda (s) (string=? (string-copy s) (string-copy s))) "same"))
   (list 'repeat-copy-error
         (observe (lambda () ((lambda (s) (string=? (string-copy s) (string-copy s))) 42))))
   (list 'repeat-read
         (let ([p (open-input-string "ab")])
           (char=? (char-upcase (read-char p)) (char-upcase (read-char p)))))
   ;; The target's signed 30-bit fixnum range differs from the host's range.
   (list 'fixnum-upper (fixnum? 536870912))
   (list 'fixnum-lower (fixnum? -536870913))
   (list 'fixnum-max (fixnum? 536870911))
   (list 'fixnum-min (fixnum? -536870912))
   (list 'fixnum-computed (fixnum? (+ 536870911 1)))
   (list 'fixnum-computed-negative (fixnum? (- -536870912 1)))
   (list 'fixnum-huge (fixnum? 1000000000000000000000000000000))
   (list 'fixnum-inexact (fixnum? 1.0))
   (list 'fixnum-nonnumeric (fixnum? 'x))
   (list 'immutable-hash (immutable? '#hash((a . 1))))
   (list 'immutable-hasheq (immutable? '#hasheq((a . 1))))
   (list 'immutable-hasheqv (immutable? '#hasheqv((1 . 2))))
   (list 'immutable-hashalw (immutable? '#hashalw((a . 1))))
   (list 'immutable-empty-hash (immutable? '#hash()))
   (list 'mutable-hash (immutable? (make-hash)))
   (list 'immutable-vector (immutable? '#(1 2)))
   (list 'immutable-box (immutable? '#&1))
   (list 'immutable-string (immutable? "abc"))
   (list 'immutable-bytes (immutable? #"abc"))
   (list 'immutable-number (immutable? 1))
   (list 'rest-cons (observe (lambda () (rest (cons 1 2)))))
   (list 'rest-list-star (observe (lambda () (rest (list* 1 2 3)))))
   (list 'rest-quoted (observe (lambda () (rest '(1 . 2)))))
   (list 'rest-empty (observe (lambda () (rest '()))))
   (list 'rest-unknown (observe (lambda () ((lambda (tail) (rest (cons 1 tail))) 2))))
   (list 'rest-proper (rest (cons 1 '(2 3))))
   (list 'rest-proper-star (rest (list* 1 2 '(3))))
   (list 'rest-proper-list (rest (list 1 2 3)))
   (list 'rest-singleton (rest '(1)))
   (list 'rest-effects
         (let ([events '()])
           (list (observe (lambda ()
                            (rest (cons (begin (set! events (cons 'head events)) 1)
                                        (begin (set! events (cons 'tail events)) 2)))))
                 (reverse events))))
   (list 'division (observe (lambda () (/ 1 0))))
   (list 'division-prefix (observe (lambda () ((lambda (n) (/ 1 0 (if n 2 3))) #t))))
   (list 'division-suffix (observe (lambda () ((lambda (n) (/ (if n 2 3) 2 0)) #t))))
   (list 'division-effects
         (let ([b (box #f)])
           (list (observe (lambda () (/ 1 0 (begin (set-box! b #t) 2)))) (unbox b))))
   (list 'division-valid (/ 24 2 3))
   (list 'division-rational (/ 1 2 3))
   (list 'unused-division 'ok)
   (list 'boolean-one (observe (lambda () (boolean=? #t))))
   (list 'boolean-three (observe (lambda () (boolean=? #t #t #t))))
   ;; Direct invalid symbol=? calls are separately checked for lowering errors.
   (list 'symbol-one-apply (observe (lambda () (apply symbol=? '(a)))))
   (list 'symbol-three-apply (observe (lambda () (apply symbol=? '(a a a)))))
   (list 'boolean-valid (boolean=? #t #t))
   (list 'symbol-valid (symbol=? 'a 'a))
   (list 'char-valid (char=? #\a #\a #\a))
   (list 'string-valid (string=? "a" "a" "a"))
   (list 'lambda-missing (observe (lambda () ((lambda (x) x)))))
   (list 'lambda-extra (observe (lambda () ((lambda (x) x) 1 2))))
   (list 'lambda-two (observe (lambda () ((lambda (x y) x) 1))))
   (list 'bound-lambda (observe (lambda () (let ([f (lambda (x) x)]) (f)))))
   (list 'lambda-valid ((lambda (x) x) 42))
   (list 'lambda-zero ((lambda () 42)))
   (list 'lambda-rest ((lambda (x . xs) xs) 1 2 3))))

(displayln results)
