#lang racket/base

(require racket/match)

(provide private-record?)

;; A fact is (list-depth . token). A pair also carries all possible facts
;; for its elements one level deeper. Keep procedure targets separate from
;; the flag indicating that their environment can reach a private object.
(struct cell (facts uses) #:mutable)
(struct procedure-info (params body result) #:transparent)

;; private-record? : list? procedure? symbol? natural? hash? -> boolean?
;;   Prove that a fresh vector's field is observable only by packed-aware
;;   numeric entries. Describe one IR node at a time, following only reachable
;;   bodies. The caller verifies the exact constructor and kernel signatures.
(define (private-record? forms describe constructor slot kernels)
  (let/ec fail
    (define vars (make-hasheq))
    (define loops (make-hasheq))
    (define procedures (make-hasheq))
    (define reached (make-hasheq))
    (define calls '())
    (define pending '())
    (define consumed? #f)
    ;; node : -> cell?
    ;;   Allocate a fresh fact set.
    (define (node) (cell '() '()))
    ;; binding : symbol? -> cell?
    ;;   Share lexical bindings with their captured references.
    (define (binding x) (hash-ref! vars x node))
    ;; schedule! : procedure? pair? -> void?
    ;;   Deliver each fact to each edge once, even around recursive cycles.
    (define (schedule! k v) (set! pending (cons (cons k v) pending)))
    ;; add! : cell? pair? -> void?
    ;;   Bound both container nesting and indirect fan-out. Never drop facts.
    (define (add! c v)
      (unless (member v (cell-facts c))
        (when (or (> (car v) 2) (>= (length (cell-facts c)) 16)) (fail #f))
        (set-cell-facts! c (cons v (cell-facts c)))
        (for ([k (in-list (cell-uses c))]) (schedule! k v))))
    ;; watch! : cell? procedure? -> void?
    ;;   Subscribe to existing and future facts.
    (define (watch! c k)
      (set-cell-uses! c (cons k (cell-uses c)))
      (for ([v (in-list (cell-facts c))]) (schedule! k v)))
    ;; link! : cell? cell? -> void?
    ;;   Propagate every possible value along an assignment.
    (define (link! a b) (watch! a (lambda (v) (add! b v))))
    ;; seed : symbol? -> cell?
    ;;   Create a source with one known value kind.
    (define (seed kind)
      (define c (node))
      (add! c (cons 0 kind))
      c)
    (define data (seed 'data))
    (define nil (seed 'nil))
    ;; sensitive? : pair? -> boolean?
    ;;   Include containers and closures that can reach a private value.
    (define (sensitive? v) (memq (cdr v) '(record field captured)))
    ;; expose! : cell? -> void?
    ;;   Reject flows to public results, global storage or opaque consumers.
    (define (expose! c)
      (watch! c (lambda (v) (when (sensitive? v) (fail #f)))))
    ;; list! : cell? -> void?
    ;;   Only summarize proper lists built by the modeled operations.
    (define (list! c)
      (watch! c (lambda (v)
                  (when (and (zero? (car v)) (not (memq (cdr v) '(pair nil)))) (fail #f)))))
    ;; push! : cell? cell? -> void?
    ;;   Add an element to a list summary.
    (define (push! a b)
      (watch! a (lambda (v) (add! b (cons (add1 (car v)) (cdr v))))))
    ;; element : cell? -> cell?
    ;;   Project every possible list element.
    (define (element a)
      (define b (node))
      (list! a)
      (watch! a (lambda (v)
                  (when (positive? (car v)) (add! b (cons (sub1 (car v)) (cdr v))))))
      b)
    ;; connect! : list? list? -> void?
    ;;   Match fixed arities before connecting arguments.
    (define (connect! args params)
      (unless (= (length args) (length params)) (fail #f))
      (for-each link! args params))
    ;; call! : symbol? list? cell? boolean? -> void?
    ;;   Activate each body once. Only direct calls to the verified scalar
    ;;   entry can consume a private field without inspecting its source body.
    (define (call! name args out direct?)
      (define p (hash-ref procedures name #f))
      (unless p (fail #f))
      (define params (procedure-info-params p))
      (unless (= (length args) (length params)) (fail #f))
      (cond
        [(and direct? (hash-has-key? kernels name))
         (for ([a (in-list args)] [b (in-list params)])
           (watch! a (lambda (v)
                       (cond
                         [(equal? v '(0 . field)) (set! consumed? #t)]
                         [(sensitive? v) (fail #f)]
                         [else (add! b v)]))))]
        [else (connect! args params)])
      (link! (procedure-info-result p) out)
      (unless (hash-has-key? reached name)
        (hash-set! reached name #t)
        (link! (visit (procedure-info-body p)) (procedure-info-result p))))
    ;; invoke : cell? list? -> cell?
    ;;   Link every possible callback, rejecting an unknown or empty target set.
    (define (invoke f args)
      (define out (node))
      (set! calls (cons f calls))
      (watch! f (lambda (v)
                  (unless (zero? (car v)) (fail #f))
                  (unless (eq? (cdr v) 'captured) (call! (cdr v) args out #f))))
      out)
    ;; primitive : symbol? list? -> cell?
    ;;   Model list transport and fixed record projections. Ordinary vector
    ;;   fields may contain unknown values, never trusted callback targets.
    (define (primitive op args)
      (define xs (map visit args))
      (match (cons op xs)
        [(list 'vector-ref vec index)
         (define i (match (describe (cadr args)) [`(quote ,i) i] [_ #f]))
         (define out (node))
         (expose! index)
         (watch! vec
                 (lambda (v)
                   (cond
                     [(equal? v '(0 . record))
                      (unless (and (exact-nonnegative-integer? i)
                                   (< i width))
                        (fail #f))
                      (add! out (cons 0 (if (= i slot) 'field 'data)))]
                     [(sensitive? v) (fail #f)]
                     [else (add! out '(0 . data))])))
         out]
        [(list 'cons a d)
         (define out (seed 'pair))
         (list! d) (push! a out) (link! d out) out]
        [(cons 'list _)
         (define out (seed (if (null? xs) 'nil 'pair)))
         (for ([x (in-list xs)]) (push! x out)) out]
        [(cons 'append _)
         (define out (node))
         (for ([x (in-list xs)]) (list! x) (link! x out)) out]
        [(list 'car x) (element x)]
        [(list 'cdr x) (list! x) x]
        [(list 'null? _) data]
        [(list 'map f xs)
         (define out (seed 'pair))
         (push! (invoke f (list (element xs))) out) out]
        [(cons (or 'vector 'vector-immutable '+ '- '* '/ 'sin 'cos 'atan 'abs '> '< '= '<=
                   'sqrt 'sub1 'zero? 'current-inexact-milliseconds 'eq? 'equal? 'format) _)
         (for-each expose! xs) data]
        [_ (fail #f)]))
    ;; visit : Expr -> cell?
    ;;   Generate constraints once per reachable expression.
    (define (visit e)
      (match (describe e)
        [(? symbol? x) (hash-ref vars x (lambda () (fail #f)))]
        [`(quote ()) nil]
        [`(quote ,_) data]
        [`(closure ,name . ,env)
         (define f (seed name))
         (for ([a (in-list env)])
           (watch! (visit a) (lambda (v) (when (sensitive? v) (add! f '(0 . captured))))))
         f]
        [`(bind ,xs ,rhs ,body)
         (define params (map binding xs))
         (connect! (map visit rhs) params) (visit body)]
        [`(begin . ,xs) (for/fold ([v data]) ([x (in-list xs)]) (visit x))]
        [`(if ,c ,yes ,no)
         (define out (node))
         (expose! (visit c))
         (link! (visit yes) out) (link! (visit no) out) out]
        [`(loop ,name ,xs ,rhs ,body)
         (define params (map binding xs))
         (hash-set! loops name params)
         (connect! (map visit rhs) params) (visit body)]
        [`(jump ,name . ,args)
         (connect! (map visit args) (hash-ref loops name (lambda () (fail #f)))) (node)]
        [`(call ,name ,direct? . ,args)
         (define out (node))
         (call! name (map visit args) out direct?) out]
        [`(invoke ,f . ,args) (invoke (visit f) (map visit args))]
        [`(primitive ,op . ,args) (primitive op args)]
        [_ (fail #f)]))
    (for ([form (in-list forms)])
      (match form
        [`(procedure ,name ,xs ,body)
         (define result (if (eq? constructor name) (seed 'record) (node)))
         (hash-set! procedures name (procedure-info (map binding xs) body result))]
        [`(global ,x ,_) (binding x)]
        [_ (void)]))
    (define ctor (hash-ref procedures constructor #f))
    (define width (and ctor (length (procedure-info-params ctor))))
    (unless (and width (<= 0 slot) (< slot width)) (fail #f))
    (for ([form (in-list forms)])
      (match form
        [`(procedure . ,_) (void)]
        [`(global ,x ,e)
         (define v (visit e))
         (expose! v) (link! v (binding x))]
        [`(root ,e) (expose! (visit e))]
        [_ (fail #f)]))
    (let drain ()
      (when (pair? pending)
        (define job (car pending))
        (set! pending (cdr pending))
        ((car job) (cdr job))
        (drain)))
    (and consumed?
         (for/and ([f (in-list calls)])
           (for/or ([v (in-list (cell-facts f))])
             (hash-has-key? procedures (cdr v)))))))
(module+ test
  (require rackunit)

  ;; safe? : datum? -> boolean?
  ;;   Exercise the graph independently of the optimizer's profitability gate.
  (define (safe? expr)
    (private-record?
     `((procedure record-maker (id payload) (primitive vector id payload))
       (procedure consume (matrix) (primitive vector-ref matrix '0))
       (procedure read (r) (call consume #t (primitive vector-ref r '1)))
       (procedure scan (rs)
         (if (primitive null? rs) '()
             (primitive cons (call read #t (primitive car rs))
                        (call scan #t (primitive cdr rs)))))
       (procedure capture () entry)
       (root (bind (entry) ((call record-maker #t '1 'matrix)) ,expr)))
     values 'record-maker 1 (hasheq 'consume #t)))

  (test-case "recursive and higher-order consumers can privately transport records"
    (check-true (safe? '(call scan #t (primitive list entry))))
    (check-true (safe? '(primitive map (closure read) (primitive list entry))))
    (check-true (safe? '(call read #t (invoke (closure capture entry))))))
  (test-case "escape, mutation, opaque control and proof budget failures veto the whole group"
    (for ([use (in-list '(entry (primitive vector-ref entry '1)
                          (primitive vector-ref entry '3) (primitive vector-ref entry (primitive + '0 '1))
                          (primitive vector-set! entry '0 'other) (closure capture entry)
                          (primitive cons 'x entry) (primitive map 'unknown (primitive list entry))
                          (call consume #f (primitive vector-ref entry '1))
                          (invoke (if '#t (closure read) 'unknown) entry)
                          (primitive list (primitive list (primitive list entry)))))])
      (check-false (safe? `(begin (call read #t entry) ,use)) (format "~s" use)))))
