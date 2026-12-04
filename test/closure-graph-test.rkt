#lang racket

(require rackunit
         "../pkgs/webracket-lib/compiler/private/dependency-graph.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  direct-letrec-sccs direct-letrec-allocation-order
                  direct-letrec-recursive-edges))

;; reference-sccs : (listof symbol?) (listof (list/c symbol? symbol?)) -> list?
;;   Find small graph components independently by mutual reachability.
(define (reference-sccs nodes edges)
  (define (reachable start)
    (let loop ([todo (list start)] [seen (seteq)])
      (cond
        [(null? todo) seen]
        [(set-member? seen (car todo)) (loop (cdr todo) seen)]
        [else
         (define node (car todo))
         (loop (append (for/list ([edge edges] #:when (eq? node (first edge)))
                         (second edge))
                       (cdr todo))
               (set-add seen node))])))
  (define reach (for/hasheq ([node nodes]) (values node (reachable node))))
  (let loop ([remaining nodes])
    (cond
      [(null? remaining) '()]
      [else
       (define start (car remaining))
       (define component
         (filter (lambda (node)
                   (and (set-member? (hash-ref reach start) node)
                        (set-member? (hash-ref reach node) start)))
                 nodes))
       (cons component (loop (remove* component remaining eq?)))])))

;; reference-order : (listof symbol?) (listof (list/c symbol? symbol?)) -> list?
;;   Exhaustively choose small-component order and the earliest ready component.
(define (reference-order nodes edges)
  (define (optimize component)
    (define internal
      (filter (lambda (edge) (and (memq (first edge) component)
                                 (memq (second edge) component))) edges))
    (define (cost order)
      (length (direct-letrec-recursive-edges order internal)))
    (define (rank-key order)
      (format "~s" (map (lambda (node) (index-of nodes node eq?)) order)))
    (if (> (length component) 6)
        component
        (car (sort (permutations component)
                   (lambda (a b)
                     (or (< (cost a) (cost b))
                         (and (= (cost a) (cost b))
                              (string<? (rank-key a) (rank-key b)))))))))
  (let loop ([remaining (reference-sccs nodes edges)] [done '()])
    (cond
      [(null? remaining) done]
      [else
       (define ready
         (findf (lambda (component)
                  (for/and ([edge edges] #:when (memq (first edge) component))
                    (or (memq (second edge) component) (memq (second edge) done))))
                remaining))
       (loop (remq ready remaining) (append done (optimize ready)))])))

;; check-graph : (listof symbol?) (listof (list/c symbol? symbol?)) -> void?
;;   Compare component membership, ordering, and duplicate-edge behavior.
(define (check-graph nodes edges)
  (check-equal? (direct-letrec-sccs nodes edges) (reference-sccs nodes edges))
  (check-equal? (direct-letrec-allocation-order nodes edges) (reference-order nodes edges)))

(test-case "every directed graph on three binders retains exact allocation order"
  (define nodes '(a b c))
  (define possible (for*/list ([a nodes] [b nodes]) (list a b)))
  (for ([mask (in-range (expt 2 (length possible)))])
    (define edges (for/list ([edge possible] [bit (in-naturals)]
                            #:when (bitwise-bit-set? mask bit)) edge))
    (check-graph nodes edges)))

(test-case "empty, disconnected, duplicate, self, and multiple recursive components"
  (check-graph '() '())
  (check-graph '(a b c) '())
  (check-graph '(a b c d e f g h)
               '((a b) (b a) (a b) (c d) (d c) (e b) (e d) (f f) (g e)))
  ;; Preserve the existing tie-break even for source ranks with two digits.
  (check-graph '(a b c d e f g h i j k l) '((c k) (k l) (l c))))

(test-case "same-spelling uninterned binders remain distinct"
  (define nodes (build-list 4 (lambda (_) (string->uninterned-symbol "f"))))
  (check-graph nodes (list (list (first nodes) (third nodes))
                          (list (third nodes) (first nodes))
                          (list (second nodes) (fourth nodes)))))

(test-case "chain reproducer and independent binders retain deterministic order"
  (define nodes (build-list 400 (lambda (_) (gensym 'f))))
  (define edges (map list (drop-right nodes 1) (cdr nodes)))
  (check-equal? (direct-letrec-sccs nodes edges) (map list nodes))
  (check-equal? (direct-letrec-allocation-order nodes edges) (reverse nodes))
  (check-equal? (direct-letrec-allocation-order nodes '()) nodes))

(test-case "large recursive component preserves source order above search cap"
  (define nodes (build-list 400 (lambda (_) (gensym 'f))))
  (define edges (map list nodes (append (cdr nodes) (list (car nodes)))))
  (check-equal? (direct-letrec-sccs nodes edges) (list nodes))
  (check-equal? (direct-letrec-allocation-order nodes edges) nodes))

(test-case "SCC traversal reads each successor list once, including a long cycle"
  (define nodes (build-list 10000 (lambda (_) (gensym 'node))))
  (define nexts (for/hasheq ([a nodes] [b (append (cdr nodes) (list (car nodes)))])
                  (values a (list b))))
  (define reads (make-hasheq))
  (define result
    (dependency-sccs nodes
                     (lambda (node)
                       (hash-update! reads node add1 0)
                       (hash-ref nexts node))))
  (check-equal? result (list (reverse nodes)))
  (check-equal? (hash-count reads) (length nodes))
  (check-true (for/and ([count (in-hash-values reads)]) (= count 1))))

(test-case "ready queue preserves priority when an earlier node becomes ready"
  (check-equal? (stable-topological-order #()) '())
  (check-equal? (stable-topological-order #((4 4) () (0) () ())) '(1 2 0 3 4))
  (check-equal? (stable-topological-order (make-vector 10000 '())) (range 10000))
  (check-exn #rx"cyclic" (lambda () (stable-topological-order #((1) (0))))))
