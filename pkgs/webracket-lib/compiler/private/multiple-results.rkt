#lang racket/base

(require racket/list racket/match)
(provide specialize-result-calls port-location-result-count native-result-count?)

;; native-result-count? : any/c -> boolean?
;;   Keep the code-generation gates and the producer and binding proofs in sync.
(define (native-result-count? n)
  (case n [(2 3 4) #t] [else #f]))

;; Runtime entries with a matching .results worker. Only normal returns
;; count. The public entry still validates and boxes for generic callers.
(define port-location-result-count 3)
(define runtime-widths (hasheq '$port-next-location port-location-result-count))

;; A result summary covers every exit from one scalar entry. The original
;; entry still implements the boxed ABI for exports and indirect callers.
(struct producer (header body width tails))
;; An immediate values form has no callee and needs no worker or adapter.
(struct binding (callee width rhs targets))

;; straight? : datum? [hash?] -> boolean?
;;   Reject exits hidden inside operands or prefix statements. In particular
;;   no branch may deliver a boxed value to a block whose signature changes.
(define (straight? x [cache #f])
  ;; check : -> boolean?
  ;;   Share prefix checks between nested receiver sites.
  (define (check)
    (and (not (memq (car x) '(return return_call return_call_ref return_call_indirect
                              br br_if br_table br_on_cast br_on_cast_fail
                              br_on_null br_on_non_null try_table)))
         (for/and ([v (in-list x)]) (straight? v cache))))
  (cond
    [(not (pair? x)) #t]
    [cache (hash-ref! cache x check)]
    [else (check)]))

;; summarize : list? -> (or/c #f producer?)
;;   Record literal result counts and direct tail dependencies. An unproved
;;   return anywhere, including an implicit fallthrough, disqualifies the entry.
(define (summarize f)
  (let/ec reject
    (define width #f)
    (define tails '())
    ;; visit : datum? -> void?
    ;;   Follow exactly the result positions that emit-tail rewrites.
    (define (visit x)
      (match x
        [`(return (array.new_fixed $Values ,(? native-result-count? n) ,vs ...))
         (unless (and (= n (length vs)) (or (not width) (= n width)) (straight? vs))
           (reject #f))
         (set! width n)]
        [`(return_call ,name ,args ...)
         (unless (straight? args) (reject #f))
         (set! tails (cons name tails))]
        [`(block (result (ref eq)) ,prefix ... ,last)
         (unless (andmap straight? prefix) (reject #f))
         (visit last)]
        [`(if (result (ref eq)) ,test (then ,yes) (else ,no))
         (unless (straight? test) (reject #f))
         (visit yes)
         (visit no)]
        [_ (reject #f)]))
    (define-values (header body)
      (splitf-at (cddr f) (lambda (x) (memq (car x) '(type param result)))))
    (unless (and (pair? body) (member '(result (ref eq)) header)
                 (andmap straight? (drop-right body 1)))
      (reject #f))
    (visit (last body))
    (producer header body width tails)))

;; proven-widths : hash? -> hash?
;;   Propagate counts along reverse tail edges. Each node changes at most
;;   twice, from no observed normal return to a width and then to unknown.
(define (proven-widths producers)
  (define callers (make-hasheq))
  (define widths (make-hasheq))
  (define pending '())
  ;; add! : symbol? (or/c 2 3 4 'unknown) -> void?
  ;;   Invalidate a count when another path disagrees.
  (define (add! name n)
    (define old (hash-ref widths name #f))
    (unless (or (eq? old 'unknown) (eq? n old))
      (hash-set! widths name (if old 'unknown n))
      (set! pending (cons name pending))))
  (for ([(name n) (in-hash runtime-widths)]) (add! name n))
  (for ([(name p) (in-hash producers)])
    (when (producer-width p) (add! name (producer-width p)))
    (for ([target (in-list (producer-tails p))])
      (if (or (hash-has-key? producers target) (hash-has-key? runtime-widths target))
          (hash-update! callers target (lambda (xs) (cons name xs)) '())
          (add! name 'unknown))))
  ;; drain! : -> void?
  ;;   Visit dependents only when a summary changes.
  (define (drain!)
    (unless (null? pending)
      (define name (car pending))
      (set! pending (cdr pending))
      (for ([caller (in-list (hash-ref callers name '()))])
        (add! caller (hash-ref widths name)))
      (drain!)))
  (drain!)
  ;; Decline cycles with no known terminal rather than invent a signature.
  (for ([name (in-hash-keys producers)] #:unless (hash-has-key? widths name))
    (add! name 'unknown))
  (drain!)
  widths)

;; unpack : datum? hash? hash? -> (or/c #f binding?)
;;   Match the complete ordered let-values check and copies. Only peel the
;;   generated RHS blocks. Preserve their local initializers and evaluation order.
(define (unpack x widths cache)
  (match x
    [`(block (local.set ,first ,rhs)
             (local.set ,mv (call $expect-n-values (local.get ,raw) (i32.const ,(? native-result-count? n))))
             ,copies ...)
     #:when (and (eq? first raw) (= n (length copies)))
     (define targets
       (for/list ([copy (in-list copies)] [i (in-naturals)])
         (match copy
           [`(local.set ,dst (array.get $Values (local.get ,(== mv)) (i32.const ,(== i)))) dst]
           [_ #f])))
     (and (andmap symbol? targets) (eq? first (car targets))
          (not (check-duplicates (cons mv targets)))
          (let peel ([v rhs])
            (match v
              [`(array.new_fixed $Values ,(== n) ,vs ...)
               (and (= (length vs) n) (straight? vs cache) (binding #f n rhs targets))]
              [`(call ,name ,_ ...)
               (and (eq? n (hash-ref widths name #f)) (binding name n rhs targets))]
              [`(block $anf-rhs-region (result (ref eq)) ,before ... ,end)
               (and (straight? before cache) (peel end))]
              [`(block (result (ref eq)) ,before ... ,end)
               (and (straight? before cache) (peel end))]
              [_ #f])))]
    [_ #f]))

;; specialize-result-calls : list? hash? -> list?
;;   Split only workers with proven consumers. Move the body once, leaving a
;;   small boxing adapter for ordinary calls. Emit in original function order.
(define (specialize-result-calls functions scalar-prefixes)
  (define producers
    (for/hasheq ([f (in-list functions)]
                 #:when (and (eq? (car f) 'func) (hash-has-key? scalar-prefixes (cadr f)))
                 #:do [(define p (summarize f))]
                 #:when p)
      (values (cadr f) p)))
  (define widths (proven-widths producers))
  (define workers (make-hasheq))
  (define sites (make-hasheq))
  (define cache (make-hasheq))
  ;; request! : symbol? -> void?
  ;;   A native tail transfer requires the callee to share the same convention.
  (define (request! name)
    (unless (hash-has-key? workers name)
      (hash-set! workers name (string->symbol (format "~a.results" name)))
      (unless (hash-has-key? runtime-widths name)
        (for-each request! (producer-tails (hash-ref producers name))))))
  ;; inspect! : datum? -> void?
  ;;   Retain site identity so unrelated array operations stay untouched.
  (define (inspect! x)
    (when (pair? x)
      (when (eq? 'block (car x))
        (define site (unpack x widths cache))
        (when site
          (hash-set! sites x site)
          (when (binding-callee site) (request! (binding-callee site)))))
      (for-each inspect! x)))
  ;; Primitive and immediate results need no local producer.
  (for-each inspect! functions)
  ;; result : natural? -> list?
  ;;   Declare a Wasm result for each tagged value.
  (define (result n) `(result ,@(make-list n '(ref eq))))
  ;; emit-rhs : datum? natural? -> datum?
  ;;   Carry all results through the same scoped blocks to the binding.
  (define (emit-rhs v n)
    (match v
      ;; Leave every value on the stack before assigning any target. This
      ;; preserves left-to-right evaluation and simultaneous binding.
      [`(array.new_fixed $Values ,_ ,vs ...) `(block ,(result n) ,@(map rewrite vs))]
      [`(call ,name ,args ...) `(call ,(hash-ref workers name) ,@(map rewrite args))]
      [`(block $anf-rhs-region (result (ref eq)) ,prefix ... ,end)
       `(block $anf-rhs-region ,(result n) ,@(map rewrite prefix) ,(emit-rhs end n))]
      [`(block (result (ref eq)) ,prefix ... ,end)
       `(block ,(result n) ,@(map rewrite prefix) ,(emit-rhs end n))]))
  ;; rewrite : datum? -> datum?
  ;;   Pop results in reverse order into the existing distinct locals.
  (define (rewrite x)
    (cond
      [(hash-ref sites x #f)
       => (lambda (site)
            `(block ,(emit-rhs (binding-rhs site) (binding-width site))
                    ,@(for/list ([dst (in-list (reverse (binding-targets site)))])
                        `(local.set ,dst))))]
      [(pair? x) (map rewrite x)]
      [else x]))
  ;; emit-tail : datum? natural? -> datum?
  ;;   Convert only the proven returns of the private worker.
  (define (emit-tail x n)
    (match x
      [`(return (array.new_fixed $Values ,_ ,vs ...)) `(return ,@(map rewrite vs))]
      [`(return_call ,name ,args ...) `(return_call ,(hash-ref workers name) ,@(map rewrite args))]
      [`(block ,_ ,prefix ... ,end)
       `(block ,(result n) ,@(map rewrite prefix) ,(emit-tail end n))]
      [`(if ,_ ,test (then ,yes) (else ,no))
       `(if ,(result n) ,(rewrite test) (then ,(emit-tail yes n)) (else ,(emit-tail no n)))]))
  ;; emit : list? -> list?
  ;;   Keep the original entry's type and export surface unchanged.
  (define (emit f)
    (define name (cadr f))
    (cond
      [(and (eq? (car f) 'func) (hash-ref workers name #f))
       => (lambda (worker)
            (define p (hash-ref producers name))
            (define n (hash-ref widths name))
            (define header (producer-header p))
            (define params (filter (lambda (x) (eq? (car x) 'param)) header))
            (define args (for/list ([param (in-list params)]) `(local.get ,(cadr param))))
            (define body (producer-body p))
            (list `(func ,name ,@header
                         (array.new_fixed $Values ,n (call ,worker ,@args)))
                  `(func ,worker ,@params ,(result n)
                         ,@(map rewrite (drop-right body 1)) ,(emit-tail (last body) n))))]
      [else (list (rewrite f))]))
  (if (hash-empty? sites) functions (append-map emit functions)))

(module+ test
  (require rackunit)

  (test-case "tail cycles propagate a fixed width and reject conflicting or missing exits"
    ;; widths : datum? -> hash?
    ;;   Change one terminal of a mutually recursive pair.
    (define (widths other)
      (proven-widths (hasheq 'a (producer '() '() 2 '(b))
                             'b (producer '() '() other '(a))
                             'c (producer '() '() #f '(c))
                             'd (producer '() '() 3 '(external))
                             'e (producer '() '() 2 '(c)))))
    (define fixed (widths #f))
    (check-equal? (for/list ([x '(a b c d e)]) (hash-ref fixed x)) '(2 2 unknown unknown unknown))
    (check-equal? (hash-ref (widths 3) 'a) 'unknown))

  (test-case "runtime workers propagate counts through direct tails only"
    (define widths
      (proven-widths
       (hasheq 'location (producer '() '() #f '($port-next-location))
               'forward (producer '() '() 3 '(location))
               'mixed (producer '() '() 2 '(location))
               'unknown (producer '() '() #f '(location indirect)))))
    (check-equal? (map (lambda (k) (hash-ref widths k)) '(location forward mixed unknown))
                  '(3 3 unknown unknown)))

  (test-case "reject partial unpacking, wrong counts, reordered reads and hidden exits"
    (define store '(local.set $x (call $pair)))
    (define verify '(local.set $mv (call $expect-n-values (local.get $x) (i32.const 2))))
    (define first '(local.set $x (array.get $Values (local.get $mv) (i32.const 0))))
    (define second '(local.set $y (array.get $Values (local.get $mv) (i32.const 1))))
    (define exact `(block ,store ,verify ,first ,second))
    ;; immediate : datum? -> datum?
    ;;   Exercise immediate results with the same generated check and copies.
    (define (immediate rhs)
      `(block (local.set $x ,rhs) ,verify ,first ,second))
    (define pair (immediate '(array.new_fixed $Values 2 (local.get $y) (local.get $x))))
    (check-equal?
     (specialize-result-calls (list pair) (hasheq))
     '((block (block (result (ref eq) (ref eq)) (local.get $y) (local.get $x))
              (local.set $y) (local.set $x))))
    (for ([rhs '((array.new_fixed $Values 3 (local.get $x) (local.get $y) (local.get $z))
                 (array.new_fixed $Values 2 (br 0) (local.get $x)))])
      (check-false (unpack (immediate rhs) (hasheq) (make-hasheq))))
    (check-true (binding? (unpack exact (hasheq '$pair 2) (make-hasheq))))
    (check-false (unpack exact (hasheq '$pair 3) (make-hasheq)))
    (for ([bad (list `(block ,store ,verify ,first)
                     `(block ,store ,verify ,second ,first)
                     `(block ,store ,verify ,first ,first))])
      (check-false (unpack bad (hasheq '$pair 2) (make-hasheq))))
    (check-false
     (summarize '(func $bad (result (ref eq))
                       (block (result (ref eq))
                         (if (local.get $flag) (then (return (local.get $x))))
                         (return (array.new_fixed $Values 2 (local.get $x) (local.get $y)))))))))
