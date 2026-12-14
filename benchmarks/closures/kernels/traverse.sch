;; A local version of Richard Gabriel's TRAVERSE with shared descendants.

;; make-graph : positive-integer? -> vector?
;;   Connect node i to nodes 2i+1, 2i+2 and 2i+3 when present.
(define (make-graph size)
  (define nodes (make-vector size))
  (do ([i (- size 1) (- i 1)]) ((< i 0))
    (let children ([j (+ (* 2 i) 3)] [edges '()])
      (cond
        [(= j (* 2 i))
         (vector-set! nodes i (vector (+ i 1) edges #f #f #f #f #f #f #f))]
        [(>= j size) (children (- j 1) edges)]
        [else (children (- j 1) (cons (vector-ref nodes j) edges))])))
  (vector-ref nodes 0))

;; traverse : vector? positive-integer? -> list?
;;   Alternate marks, toggle six payload fields and add the node ID per true field.
;;   An even number of passes restores the graph for the next batch.
(define (traverse root passes)
  (define visits 0)
  (define checksum 0)
  ;; visit! : vector? boolean? -> void?
  ;;   Follow every edge, processing a shared node just once per pass.
  (define (visit! node mark)
    (unless (eq? mark (vector-ref node 2))
      (vector-set! node 2 mark)
      (set! visits (+ 1 visits))
      (do ([j 3 (+ j 1)]) ((= j 9))
        (vector-set! node j (not (vector-ref node j)))
        (when (vector-ref node j)
          (set! checksum (+ checksum (vector-ref node 0)))))
      (for-each (lambda (child) (visit! child mark)) (vector-ref node 1))))
  (do ([i passes (- i 1)] [mark #t (not mark)]) ((zero? i))
    (visit! root mark))
  (list visits checksum))
