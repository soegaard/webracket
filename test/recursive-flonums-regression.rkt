#lang racket/base

(require rackunit "../pkgs/webracket-lib/compiler/private/recursive-flonums.rkt")

(define x '(local.get $x))
(define one '(struct.new $Flonum (i32.const 0) (f64.const 1.0)))
(define decrement `(call $-/2 ,x ,one))
(define recur '(call $walk (local.get $clos) (local.get $next)))

;; candidate : [#:base datum? #:step datum? #:call datum? #:result datum?
;;               #:before list? #:condition symbol? #:reversed? boolean?] -> datum?
;;   Construct a unary recurrence and vary one proof obligation at a time.
(define (candidate #:base [base x] #:step [step decrement] #:call [call recur]
                   #:result [result `(return_call $*/2 ,x (local.get $sub))]
                   #:before [before '()] #:condition [condition '$flag] #:reversed? [flip? #f])
  (define leaf `(return ,base))
  (define branch
    `(block (result (ref eq)) (block (local.set $next ,step))
       (block (result (ref eq)) (block (local.set $sub ,call)) ,result)))
  `(func $walk (type $UnaryClosureCode)
         (param $clos (ref $Closure)) (param $x (ref eq)) (result (ref eq))
         (local $flag (ref eq)) (local $next (ref eq)) (local $sub (ref eq))
         ,@before
         (block (result (ref eq))
           (block (local.set $flag (call $<=/2 ,x ,one)))
           (if (result (ref eq)) (ref.eq (local.get ,condition) (global.get $false))
               (then ,(if flip? leaf branch)) (else ,(if flip? branch leaf))))))

(module+ test
  (test-case "a direct non-tail recursive call preserves the flonum invariant"
    (define plan (analyze-flonum-recurrence (candidate)))
    (check-equal? (recurrence-base plan) x)
    (check-equal? (recurrence-steps plan)
                  '(($next (f64.sub (local.get $x) (f64.const 1.0)))
                    ($sub (self (local.get $next)))))
    (check-equal? (recurrence-result plan) '(f64.mul (local.get $x) (local.get $sub)))
    (define other (analyze-flonum-recurrence (candidate #:base one #:reversed? #t)))
    (check-equal? (recurrence-base other) '(f64.const 1.0))
    (check-equal? (recurrence-test other) '(i32.eqz (f64.le (local.get $x) (f64.const 1.0)))))
  (test-case "reject effects, mixed arithmetic, invalid local flow and other calls"
    (for ([f (in-list
              (list (candidate #:before '((call $tick)))
                    (candidate #:before (for/list ([i (in-range 24)])
                                          `(local ,(string->symbol (format "$x~a" i)) (ref eq))))
                    (candidate #:before '((local.set $x (ref.i31 (i32.const 79)))))
                    (candidate #:condition '$next)
                    (candidate #:base '(local.get $next))
                    (candidate #:base '(ref.i31 (i32.const 0)))
                    (candidate #:step '(call $*/2 (local.get $x) (ref.i31 (i32.const 0))))
                    (candidate #:step `(call $-/2 (local.get $next) ,one))
                    (candidate #:step `(call $-/2 (local.get $flag) ,one))
                    (candidate #:step `(call $-/2 (global.get $captured) ,one))
                    (candidate #:call '(call $other (local.get $clos) (local.get $next)))
                    (candidate #:call '(call $walk (global.get $other) (local.get $next)))
                    (candidate #:call decrement)
                    (candidate #:result '(return_call $eq? (local.get $x) (local.get $sub)))))])
      (check-false (analyze-flonum-recurrence f)))))
