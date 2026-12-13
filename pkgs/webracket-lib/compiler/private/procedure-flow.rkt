#lang racket/base

;; A node starts empty, admits two distinct tokens and then widens to
;; unknown. Keep a non-procedure alternative distinct from no flow.
;; Tokens are interned per lifted procedure, primitive or allocation site.
(provide make-flow flow-node flow-add! flow-link! flow-escape! flow-call!
         flow-run! flow-targets flow-counts current-flow-observer flow-primitive-arity
         (struct-out flow-procedure))

(struct graph (pending escaped nodes edges events) #:mutable)
(struct cell (facts uses) #:mutable)
(struct flow-procedure (label formals result))
;; Created once per syntactic cons application. Fields are graph nodes,
;; so a recursive list never requires recursive expansion of its shape.
(struct flow-pair (left right))
(define current-flow-observer (make-parameter #f))

;; flow-primitive-arity : any/c -> (or/c #f natural?)
;;   Track only primitives with a direct lowering at the indicated arity.
;;   Other arities of variadic comparisons still use ordinary dispatch.
(define (flow-primitive-arity v)
  (case v
    [(car cdr) 1]
    [(cons < <= > >= =) 2]
    [else #f]))

;; make-flow : -> graph?
;;   Allocate a worklist and an escape set for one compilation.
(define (make-flow)
  (graph '() (make-hasheq) 0 0 0))

;; flow-counts : graph? -> (listof natural?)
;;   Report node, subscription and propagation counts for scaling tests.
(define (flow-counts g)
  (list (graph-nodes g) (graph-edges g) (graph-events g)))

;; flow-node : graph? [symbol? or flow-procedure?] -> cell?
;;   Make a variable, result or constant node.
(define (flow-node g [initial #f])
  (set-graph-nodes! g (add1 (graph-nodes g)))
  (cell (if initial (list initial) '()) '()))

;; enqueue! : graph? procedure? any/c -> void?
;;   Schedule delivery instead of recursing through a cycle of dependencies.
(define (enqueue! g use fact)
  (set-graph-pending! g (cons (cons use fact) (graph-pending g))))

;; watch! : graph? cell? procedure? -> void?
;;   Deliver existing facts and all subsequent changes to a new subscriber.
(define (watch! g node use)
  (set-graph-edges! g (add1 (graph-edges g)))
  (set-cell-uses! node (cons use (cell-uses node)))
  (for ([fact (in-list (cell-facts node))]) (enqueue! g use fact)))

;; escape! : graph? any/c -> void?
;;   Unknown consumers can call an escaped procedure and retain its result.
;;   Process each token once, even when many callers lose precision together.
(define (escape! g fact)
  (unless (hash-ref (graph-escaped g) fact #f)
    (hash-set! (graph-escaped g) fact #t)
    (when (flow-pair? fact)
      (flow-escape! g (flow-pair-left fact))
      (flow-escape! g (flow-pair-right fact)))
    (when (flow-procedure? fact)
      (for ([p (in-vector (flow-procedure-formals fact))])
        (flow-add! g p 'unknown))
      (flow-escape! g (flow-procedure-result fact)))))

;; flow-add! : graph? cell? any/c -> void?
;;   On overflow, expose both the forgotten tokens and all later arrivals.
(define (flow-add! g n fact)
  (define old (cell-facts n))
  (cond
    [(memq fact old) (void)]
    [(memq 'unknown old) (escape! g fact)]
    [else
     (define widen? (or (eq? fact 'unknown) (and (pair? old) (pair? (cdr old)))))
     (define next (if widen? 'unknown fact))
     (set-cell-facts! n (if widen? '(unknown) (cons fact old)))
     (when widen?
       (for ([v (in-list (cons fact old))]) (escape! g v)))
     (for ([use (in-list (cell-uses n))]) (enqueue! g use next))]))

;; flow-link! : graph? cell? cell? -> void?
;;   Include all values of the source in the destination.
(define (flow-link! g src dst)
  (watch! g src (lambda (v) (flow-add! g dst v))))

;; flow-escape! : graph? cell? -> void?
;;   Send this value to an opaque operation or external consumer.
(define (flow-escape! g n)
  (watch! g n (lambda (v) (escape! g v))))

;; flow-call! : graph? cell? (listof cell?) cell? -> void?
;;   Connect at most two callees. Unknown calls expose their arguments
;;   once, without searching for matching procedures in the program.
(define (flow-call! g operator args result)
  (define argc (length args))
  (watch! g operator
          (lambda (v)
            (cond
              [(and (flow-procedure? v) (= argc (vector-length (flow-procedure-formals v))))
               (for ([a (in-list args)] [p (in-vector (flow-procedure-formals v))])
                 (flow-link! g a p))
               (flow-link! g (flow-procedure-result v) result)]
              [(and (eq? v 'cons) (= argc 2))
               (flow-add! g result (flow-pair (car args) (cadr args)))]
              [(and (memq v '(car cdr)) (= argc 1))
               (define field (if (eq? v 'car) flow-pair-left flow-pair-right))
               (watch! g (car args)
                       (lambda (pair)
                         (if (flow-pair? pair)
                             (flow-link! g (field pair) result)
                             (flow-add! g result 'unknown))))]
              [else
               (for ([a (in-list args)]) (flow-escape! g a))
               (flow-add! g result 'unknown)]))))

;; flow-run! : graph? -> void?
;;   Drain the bounded worklist before consulting any caller facts.
(define (flow-run! g)
  (let loop ()
    (define pending (graph-pending g))
    (when (pair? pending)
      (set-graph-pending! g (cdr pending))
      (set-graph-events! g (add1 (graph-events g)))
      ((caar pending) (cdar pending))
      (loop))))

;; flow-targets : cell? natural? -> (or/c #f list?)
;;   Require every alternative to be callable with this exact argument count.
(define (flow-targets n argc)
  (define vs (cell-facts n))
  (and (pair? vs)
       (for/and ([v (in-list vs)])
         (cond
           [(flow-procedure? v) (= argc (vector-length (flow-procedure-formals v)))]
           [(flow-primitive-arity v) => (lambda (arity) (= argc arity))]
           [else #f]))
       vs))

(module+ test
  (require rackunit)
  (define g (make-flow))
  (for ([name '(< <= > >= =)])
    (define cmp (flow-node g name))
    (check-equal? (flow-targets cmp 2) (list name))
    (check-false (flow-targets cmp 1))
    (check-false (flow-targets cmp 3)))
  (define a (flow-node g))
  (define b (flow-node g))
  (define r (flow-node g))
  (define f (flow-procedure 'f (vector a) a))
  (define h (flow-procedure 'h (vector b) b))
  (define op (flow-node g f))
  (flow-link! g a b)
  (flow-link! g b a)
  (flow-call! g op (list (flow-node g 'car)) r)
  (check-false (flow-targets r 1))
  (flow-run! g)
  (check-equal? (flow-targets r 1) '(car))
  (flow-add! g op h)
  (flow-run! g)
  (check-equal? (length (flow-targets op 1)) 2)
  (check-false (flow-targets op 2))
  (flow-add! g op 'cdr)
  (flow-run! g)
  (check-false (flow-targets op 1))
  (check-false (flow-targets a 1))
  (check-false (flow-targets r 1))
  (define later (flow-node g 'car))
  (flow-add! g op (flow-procedure 'later (vector later) later))
  (check-false (flow-targets later 1))
  (define mixed (flow-node g 'nonprocedure))
  (flow-add! g mixed f)
  (check-false (flow-targets mixed 1))
  (define pairs (flow-node g))
  (define out (flow-node g))
  (flow-call! g (flow-node g 'cdr) (list pairs) out)
  (for ([v '(car cdr)])
    (flow-call! g (flow-node g 'cons) (list pairs (flow-node g v)) pairs))
  (flow-run! g)
  (check-equal? (length (flow-targets out 1)) 2)
  (flow-add! g pairs 'unknown)
  (flow-run! g)
  (check-false (flow-targets out 1)))
