#lang racket/base

(require racket/match "../private/parameters.rkt" (only-in "../private/wasm-utils.rkt" Undefined))
(provide specialize-owned-reversals)

;; Only private loops reached exclusively through generated adapters qualify.
;; Never expose a destructive operation as a Racket primitive. If multi-shot
;; continuations are added, exclude captures that could retain an old spine.
(define reverse-helper
  '(func $reverse-owned (param $xs (ref eq)) (result (ref eq))
     (local $p (ref $Pair)) (local $acc (ref eq))
     (local.set $acc (global.get $null))
     (loop $again
       (if (ref.eq (local.get $xs) (global.get $null)) (then (return (local.get $acc))))
       (local.set $p (ref.cast (ref $Pair) (local.get $xs)))
       (local.set $xs (struct.get $Pair $d (local.get $p)))
       (struct.set $Pair $d (local.get $p) (local.get $acc))
       (local.set $acc (local.get $p))
       (br $again))
     (unreachable)))

;; owned-position : list? -> (or/c #f exact-nonnegative-integer?)
;;   Check the entire use set of one accumulator and its optional ANF temporary.
;;   Every back edge must forward the spine or extend it with a fresh pair.
(define (owned-position f)
  (let/ec reject
    (define name (cadr f))
    (define acc #f)
    (define step #f)
    (define locals (make-hasheq))
    ;; find : datum? -> void?
    ;;   Require a single recursive transfer and a single terminal consumer.
    (define (find w)
      (when (pair? w)
        (match w
          [`(return_call $reverse (local.get ,x))
           (when acc (reject #f))
           (set! acc x)]
          [(list* 'return_call (== name) args)
           (when step (reject #f))
           (set! step args)]
          [`(local ,x (ref eq)) (hash-set! locals x #t)]
          [_ (void)])
        (for-each find (cdr w))))
    (for-each find (cddr f))
    (unless (and acc step) (reject #f))
    (define pos
      (for/first ([decl (in-list (cddr f))] [i (in-naturals)]
                  #:when (equal? decl `(param ,acc (ref eq))))
        i))
    (unless (and pos (< pos (length step))) (reject #f))
    (define next
      (match (list-ref step pos)
        [`(local.get ,x) #:when (hash-ref locals x #f) x]
        [_ #f]))
    (define grows? #f)
    ;; update : datum? -> void?
    ;;   The head expression may never see either spine binding.
    (define (update rhs)
      (match rhs
        [`(local.get ,(== acc)) (void)]
        [`(call $cons ,head (local.get ,(== acc)))
         (set! grows? #t)
         (check head #f)]
        [_ (reject #f)]))
    ;; check : datum? boolean? -> boolean?
    ;;   Propagate definite initialization only through sequences and both
    ;;   arms of a conditional. Reject all other reads, writes and transfers.
    (define (check w ready?)
      (match w
        [(? symbol?) (when (or (eq? w acc) (eq? w next) (eq? w name)) (reject #f)) ready?]
        [(list* (or 'param 'local) _) ready?]
        [`(return_call $reverse (local.get ,(== acc))) ready?]
        [(list* 'return_call (== name) args)
         (for ([arg (in-list args)] [i (in-naturals)])
           (cond
             [(not (= i pos)) (check arg #f)]
             [next (unless ready? (reject #f))]
             [else (update arg)]))
         ready?]
        [`(local.set ,(== next) ,rhs)
         (update rhs)
         #t]
        [`(if ,test (then ,yes) (else ,no))
         (check test #f)
         (define a (check yes ready?))
         (define b (check no ready?))
         (and a b)]
        [(list* (or 'loop 'br 'br_if 'br_table 'try 'try_table 'catch 'catch_all) _) (reject #f)]
        [(list* (or 'block 'then 'else) body)
         (when (and (pair? body) (symbol? (car body))) (reject #f))
         (for/fold ([r ready?]) ([x (in-list body)]) (check x r))]
        [(? pair?)
         (for ([x (in-list w)]) (check x ready?))
         ready?]
        [_ ready?]))
    (for/fold ([r #f]) ([x (in-list (cddr f))])
      (if (and next (equal? x `(local.set ,next ,(Undefined)))) #f (check x r)))
    (and grows? pos)))

;; specialize-owned-reversals : list? hash? -> list?
;;   Check every adapter once, including all adapters sharing a worker.
(define (specialize-owned-reversals clones private)
  (define positions (make-hasheq))
  (define seeded (make-hasheq))
  (unless (or (current-debug-allocations?) (current-debug-procedures?))
    (for ([f (in-list clones)] #:when (hash-has-key? private (cadr f)))
      (define pos (owned-position f))
      (when pos (hash-set! positions (cadr f) pos))))
  ;; inspect : datum? -> void?
  ;;   Reject nonempty seeds, missing operands and non-tail references.
  (define (inspect d)
    (match d
      [(list* 'return_call to args)
       #:when (hash-has-key? positions to)
       (define pos (hash-ref positions to))
       (cond
         [(and (< pos (length args)) (equal? (list-ref args pos) '(global.get $null)))
          (hash-set! seeded to #t)]
         [else (hash-remove! positions to)])
       (for-each inspect args)]
      [(? pair?) (for-each inspect d)]
      [(? symbol?) (hash-remove! positions d)]
      [_ (void)]))
  ;; rewrite : datum? -> datum?
  ;;   Redirect only the proved terminal transfer.
  (define (rewrite w)
    (match w
      [`(return_call $reverse (local.get ,x)) `(return_call $reverse-owned (local.get ,x))]
      [(? pair?) (map rewrite w)]
      [_ w]))
  (cond
    [(hash-empty? positions) clones]
    [else
     (for ([f (in-list clones)] #:unless (hash-has-key? private (cadr f))) (inspect f))
     (define out
       (for/list ([f (in-list clones)])
         (define name (cadr f))
         (if (and (hash-ref seeded name #f) (hash-has-key? positions name)) (rewrite f) f)))
     (if (for/or ([f clones] [g out]) (not (eq? f g))) (cons reverse-helper out) clones)]))

(module+ test
  (require rackunit)

  (define acc '(local.get $acc))
  (define cons-step `(call $cons (local.get $x) ,acc))
  (define exit `(return_call $reverse ,acc))
  (define advance `(if (i32.const 1)
                       (then (local.set $tmp ,acc))
                       (else (local.set $tmp ,cons-step))))
  (define recur '(return_call $worker (local.get $tmp) (local.get $x)))
  ;; worker : datum? ... -> list?
  ;;   Model a private accumulator with a terminal reverse and a recursive path.
  (define (worker . steps)
    `(func $worker (param $acc (ref eq)) (param $x (ref eq)) (result (ref eq))
       (local $tmp (ref eq)) (local.set $tmp ,(Undefined))
       (if (result (ref eq)) (i32.const 1) (then ,exit) (else ,@steps))))
  (define entry '(func $adapter (return_call $worker (global.get $null) (local.get $input))))
  (define private (hasheq '$worker #t))
  (define good (worker advance recur))
  (define fs (list good entry))
  (check-equal? (car (specialize-owned-reversals fs private)) reverse-helper)
  (check-equal? (owned-position (worker `(return_call $worker ,cons-step (local.get $x)))) 0)
  (for ([bad (in-list
              (list (worker recur)
                    (worker advance '(local.set $tmp (local.get $x)) recur)
                    (worker advance '(drop (call $save (local.get $tmp))) recur)
                    (worker `(drop (call $save ,acc)) advance recur)
                    (worker `(local.set $tmp (call $cons ,acc ,acc)) recur)
                    (worker advance `(return_call $worker (local.get $tmp) ,acc))
                    (worker `(if (i32.const 1) (then (local.set $tmp ,cons-step))) recur)
                    (worker '(local.set $acc (local.get $x)) advance recur)))])
    (check-false (owned-position bad)))
  (define aliases (cons '(func $second (return_call $worker (local.get $alias) (local.get $x))) fs))
  (check-eq? (specialize-owned-reversals aliases private) aliases)
  (check-eq? (specialize-owned-reversals fs (hasheq)) fs)
  (parameterize ([current-debug-allocations? #t])
    (check-eq? (specialize-owned-reversals fs private) fs)))
