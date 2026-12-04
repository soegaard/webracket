#lang racket/base

(provide dependency-sccs stable-topological-order)

;; dependency-sccs : (listof any/c) (any/c -> (listof any/c)) -> (listof (listof any/c))
;;   Compute dependency-first SCCs in O(V + E), distinguishing nodes by eq?.
;;   Nodes and successor lists determine traversal order; hash order is never used.
(define (dependency-sccs nodes successors)
  (define indices  (make-hasheq))
  (define lowlinks (make-hasheq))
  (define active   (make-hasheq))
  (define next     0)
  (define stack    '())
  (define sccs     '())
  ;; visit : any/c -> void?
  ;;   Visit a node once and extract a component when its root is complete.
  (define (visit node)
    (hash-set! indices node next)
    (hash-set! lowlinks node next)
    (hash-set! active node #t)
    (set! next (add1 next))
    (set! stack (cons node stack))
    (for ([dep (in-list (successors node))])
      (cond
        [(not (hash-has-key? indices dep))
         (visit dep)
         (hash-set! lowlinks node (min (hash-ref lowlinks node) (hash-ref lowlinks dep)))]
        [(hash-ref active dep #f)
         (hash-set! lowlinks node (min (hash-ref lowlinks node) (hash-ref indices dep)))]))
    (when (= (hash-ref indices node) (hash-ref lowlinks node))
      (define component
        (let pop ()
          (define top (car stack))
          (set! stack (cdr stack))
          (hash-remove! active top)
          (cons top (if (eq? top node) '() (pop)))))
      (set! sccs (cons component sccs))))
  (for ([node (in-list nodes)])
    (unless (hash-has-key? indices node) (visit node)))
  (reverse sccs))

;; stable-topological-order : (vectorof (listof exact-nonnegative-integer?)) -> (listof exact-nonnegative-integer?)
;;   Order a DAG, choosing the lowest numbered ready node in O(E + V log V).
;;   Edges go from a prerequisite to its users. Duplicate edges are allowed.
(define (stable-topological-order successors)
  (define count    (vector-length successors))
  (define indegree (make-vector count 0))
  (define heap     (make-vector count 0))
  (define size     0)
  ;; enqueue! : exact-nonnegative-integer? -> void?
  ;;   Insert a newly ready node into the bounded minimum heap.
  (define (enqueue! node)
    (define end size)
    (set! size (add1 size))
    (let bubble ([i end])
      (define parent (quotient (sub1 i) 2))
      (cond
        [(and (> i 0) (< node (vector-ref heap parent)))
         (vector-set! heap i (vector-ref heap parent))
         (bubble parent)]
        [else (vector-set! heap i node)])))
  ;; dequeue! : -> exact-nonnegative-integer?
  ;;   Remove the earliest ready node and restore the heap invariant.
  (define (dequeue!)
    (define first (vector-ref heap 0))
    (set! size (sub1 size))
    (define last (vector-ref heap size))
    (let sink ([i 0])
      (define left  (add1 (* 2 i)))
      (define right (add1 left))
      (cond
        [(>= left size) (vector-set! heap i last)]
        [else
         (define child
           (if (and (< right size) (< (vector-ref heap right) (vector-ref heap left)))
               right left))
         (cond
           [(< (vector-ref heap child) last)
            (vector-set! heap i (vector-ref heap child))
            (sink child)]
           [else (vector-set! heap i last)])]))
    first)
  (for* ([deps (in-vector successors)] [dep (in-list deps)])
    (vector-set! indegree dep (add1 (vector-ref indegree dep))))
  (for ([degree (in-vector indegree)] [i (in-naturals)] #:when (zero? degree))
    (enqueue! i))
  (let loop ([seen 0] [order '()])
    (cond
      [(zero? size)
       (unless (= seen count)
         (error 'stable-topological-order "internal error: cyclic component graph"))
       (reverse order)]
      [else
       (define node (dequeue!))
       (for ([dep (in-list (vector-ref successors node))])
         (define degree (sub1 (vector-ref indegree dep)))
         (vector-set! indegree dep degree)
         (when (zero? degree) (enqueue! dep)))
       (loop (add1 seen) (cons node order))])))
