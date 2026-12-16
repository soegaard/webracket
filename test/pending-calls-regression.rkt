#lang racket/base

(require rackunit
         "no-stdlib-result-tree-support.rkt"
         "../pkgs/webracket-lib/compiler/private/numeric-loops.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-debug-allocations? current-debug-procedures?))

(define inner '(call $walk (local.get $env) (local.get $x) (local.get $tmp)))
(define outer '(return_call $walk (local.get $env) (local.get $x) (local.get $r)))
(define base '(return (local.get $y)))

;; worker : [#:call datum? #:resume datum? #:base datum? #:rhs datum?] -> datum?
;;   Vary the proof obligations for a single nested call and its continuation.
(define (worker #:call [call inner] #:resume [resume outer] #:base [leaf base]
                #:rhs [rhs '(call $zero? (local.get $y))])
  `(func $walk (type $BinaryClosureCode)
         (param $env (ref $Closure)) (param $x (ref eq)) (param $y (ref eq))
         (result (ref eq)) (local $tmp (ref eq)) (local $r (ref eq))
         (block (result (ref eq)) (block (local.set $tmp ,rhs))
           (if (result (ref eq)) (ref.eq (local.get $tmp) (global.get $false))
               (then (block (result (ref eq)) (block (local.set $r ,call)) ,resume))
               (else ,leaf)))))

;; optimize : datum? [hash?] -> datum?
;;   Use the same scalar-worker selection as the compiler.
(define (optimize f [workers (hasheq '$walk 1)])
  (car (specialize-recursive-arithmetic (list f) (make-hasheq) workers)))

;; occurrences : datum? datum? -> natural?
;;   Count matching subtrees of folded Wasm.
(define (occurrences needle tree)
  (cond
    [(equal? needle tree) 1]
    [(pair? tree) (for/sum ([child (in-list tree)]) (occurrences needle child))]
    [else 0]))

(module+ test
  (define original (worker))
  (define result (optimize original))
  (check-equal? (occurrences 'loop result) 1)
  (check-equal? (occurrences '(ref.eq (local.get $pending-key) (local.get $x)) result) 1)
  (check-equal? (occurrences '(i32.ne (local.get $pending-count) (i32.const -1)) result) 1)
  (check-equal? (occurrences inner result) 1)
  (check-equal? (occurrences outer result) 0)
  (check-equal? (optimize original (hasheq)) original)
  (parameterize ([current-debug-allocations? #t]) (check-equal? (optimize original) original))
  (parameterize ([current-debug-procedures? #t]) (check-equal? (optimize original) original))
  (for ([unsafe
         (in-list
          (list
           (worker #:call '(call $walk (local.get $other) (local.get $x) (local.get $tmp)))
           (worker #:call '(call $walk (local.get $env) (local.get $y) (local.get $x)))
           (worker #:resume '(return_call $walk (local.get $env) (local.get $r) (local.get $r)))
           (worker #:resume '(return_call $walk (local.get $env) (global.get $key) (local.get $r)))
           (worker #:resume '(return_call $walk (local.get $env) (local.get $x) (local.get $tmp)))
           (worker #:rhs '(call $callback (local.get $x)))
           (worker #:base '(return_call $values (local.get $x) (local.get $y)))
           (worker #:base `(block (result (ref eq)) (block (local.set $r ,inner)) ,outer))))])
    (check-equal? (optimize unsafe) unsafe))
  (define zero '(ref.i31 (i32.const 0)))
  (define y '(local.get $y))
  (define guard `(ref.test (ref i31) ,y))
  (for ([rhs (in-list (list `(call $=/2 ,y ,zero) `(call $=/2 ,zero ,y)))])
    (define fast (optimize (worker #:rhs rhs)))
    (check-equal? (occurrences guard fast) 1)
    (check-equal? (occurrences `(i32.and (i31.get_s (ref.cast (ref i31) ,y)) (i32.const 1)) fast) 1)
    (check-equal? (occurrences `(ref.eq ,y ,zero) fast) 1)
    (check-equal? (occurrences rhs fast) 1))
  (check-equal? (occurrences guard result) 0)
  (check-equal? (occurrences guard (optimize (worker #:rhs `(call $=/2 ,y (ref.i31 (i32.const 2)))))) 0)
  (check-no-stdlib-result-tree "test/test-pending-calls.rkt"))
