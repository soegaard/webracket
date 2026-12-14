;; Ellis and Kovac's GC benchmark, following Boehm and Clinger's tree sizes.
;; A node is a four-slot vector. The last two slots are deliberate padding.

;; tree-size : natural? -> integer?
;;   Count nodes in a complete binary tree with leaves at depth d.
(define (tree-size d)
  (if (= d 0) 1 (+ 1 (* 2 (tree-size (- d 1))))))

;; build-tree : natural? -> vector?
;;   Allocate children before their parent.
(define (build-tree d)
  (if (= d 0)
      (vector #f #f 0 0)
      (vector (build-tree (- d 1)) (build-tree (- d 1)) 0 0)))

;; populate : natural? vector? -> vector?
;;   Install younger children in an existing node before descending.
(define (populate d node)
  (when (> d 0)
    (vector-set! node 0 (vector #f #f 0 0))
    (vector-set! node 1 (vector #f #f 0 0))
    (populate (- d 1) (vector-ref node 0))
    (populate (- d 1) (vector-ref node 1)))
  node)

;; spine : vector? integer? -> integer?
;;   Observe one root-to-leaf path without timing a full traversal.
(define (spine node side)
  (if node (+ 1 (spine (vector-ref node side) side)) 0))

;; gcbench : integer? -> list?
;;   Hold a tree and a half-filled array live throughout both allocation patterns.
(define (gcbench stretch)
  (define live-depth (- stretch 2))
  (define budget (* 2 (tree-size stretch)))
  (define initial (spine (build-tree stretch) 0))
  (define live (populate live-depth (vector #f #f 0 0)))
  (define size (* 4 (tree-size live-depth)))
  (define data (make-vector size 0.0))
  (do ((i 0 (+ i 1))) ((= i (quotient size 2)))
    (vector-set! data i (/ 1.0 (+ i 1))))
  (let depths ((d 4) (sum 0))
    (if (> d live-depth)
        (list initial sum (spine live 1) (= (vector-ref data 1000) (/ 1.0 1001)))
        (let ((count (quotient budget (tree-size d))))
          (let top ((n count) (total sum))
            (if (= n 0)
                (let bottom ((n count) (total total))
                  (if (= n 0)
                      (depths (+ d 2) total)
                      (bottom (- n 1) (+ total (spine (build-tree d) 1)))))
                (top (- n 1) (+ total (spine (populate d (vector #f #f 0 0)) 0)))))))))
