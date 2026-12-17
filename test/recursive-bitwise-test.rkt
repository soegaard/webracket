#lang racket/base

(require rackunit racket/list
         "../pkgs/webracket-lib/compiler/private/numeric-loops.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-debug-allocations? current-debug-procedures?)
         "../pkgs/webracket-lib/compiler/private/recursive-bitwise.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/wasm-utils.rkt" Undefined))

;; procedure : symbol? datum? datum? -> datum?
;;   Put the state before another source argument, after a hidden environment.
(define (procedure name update extra)
  `(func ,name (type $BinaryClosureCode)
     (param $env (ref $Closure)) (param $state (ref eq)) (param $mask (ref eq)) (result (ref eq))
     (local $next (ref eq))
     (local.set $next ,(Undefined))
     (local.set $next ,update)
     ,extra
     (return_call ,name (local.get $env) (local.get $next) (local.get $mask))))

(define union '(call $bitwise-ior/2 (local.get $state) (local.get $mask)))
(define used (hasheq 'recursive-bitwise (hasheq '$f 1 '$g 1)))

(module+ test
  (test-case "discovery respects instrumentation and scalar registration"
    (define fs (list (procedure '$f union '(nop)) (procedure '$other union '(nop))))
    ;; discover : -> hash?
    ;;   Use the arithmetic scan to find direct scalar candidates.
    (define (discover)
      (define found (make-hasheq))
      (specialize-recursive-arithmetic fs found (hasheq '$f 1))
      (hash-ref found 'recursive-bitwise (hasheq)))
    (check-equal? (hash->list (discover)) '(($f . 1)))
    (parameterize ([current-debug-allocations? #t]) (check-true (hash-empty? (discover))))
    (parameterize ([current-debug-procedures? #t]) (check-true (hash-empty? (discover)))))
  (test-case "recursive workers share helpers and preserve both kinds of calls"
    (define f (procedure '$f union '(drop (call $f (local.get $env) (local.get $state) (local.get $mask)))))
    (define g (procedure '$g union '(nop)))
    (define result (specialize-recursive-bitwise (list f g) used))
    (check-equal? (map cadr result) '($f $u64.$f $g $u64.$g $u64.unpack $u64.box $u64.$bitwise-ior/2))
    (check-equal? (last (car result))
                  '(return_call $u64.$f (local.get $env) (call $u64.unpack (local.get $state)) (local.get $mask)))
    (check-equal? (last (second result))
                  '(return_call $u64.$f (local.get $env) (local.get $next) (local.get $u64.next) (local.get $mask)))
    (check-not-false (member '(drop (call $u64.$f (local.get $env) (local.get $state)
                                          (local.get $u64.bits) (local.get $mask)))
                             (second result))))
  (test-case "reject escapes, reassignment, extra uses and uncertified entries"
    (for ([extra '((return (local.get $state))
                   (global.set $saved (local.get $next))
                   (local.set $state (local.get $mask))
                   (local.set $next (local.get $mask))
                   (drop (call $eq? (local.get $state) (local.get $mask)))
                   (drop (call $unknown (local.get $state)))
                   (drop (call $f (local.get $env) (local.get $next) (local.get $mask))))])
      (define fs (list (procedure '$f union extra)))
      (check-eq? (specialize-recursive-bitwise fs used) fs))
    (define fs (list (procedure '$f union '(nop))))
    (check-eq? (specialize-recursive-bitwise fs (hasheq)) fs)
    (check-eq? (specialize-recursive-bitwise fs (hasheq 'recursive-bitwise (hasheq '$f 2))) fs)))
