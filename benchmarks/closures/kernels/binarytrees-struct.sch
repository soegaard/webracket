;; Adapted from Racket shootout/binarytrees-normal.rkt (see LICENSE-MIT.txt).
;;; The Computer Language Benchmarks Game
;;; Derived from the Chicken variant by Sven Hartrumpf

(struct leaf (val))
(struct node leaf (left right))

;; make : fixnum? natural? -> leaf?
;;   Grow a full tree with distinct left and right child keys.
(define (make item d)
  (if (unsafe-fx= d 0)
    (leaf item)
    (let ([item2 (unsafe-fx* item 2)] [d2 (unsafe-fx- d 1)])
      (node item (make (unsafe-fx- item2 1) d2) (make item2 d2)))))

;; check : leaf? -> fixnum?
;;   Accumulate the signed key sum through the inherited value field.
(define (check t)
  (let loop ([t t] [acc 0])
    (let ([acc (unsafe-fx+ (leaf-val t) acc)])
      (if (node? t)
        (loop (node-left t)
              (unsafe-fx- acc (loop (node-right t) 0)))
        acc))))

(define min-depth 4)

;; tree-checks : natural? -> list?
;;   Return the checks in print order, retaining the long-lived tree.
(define (tree-checks n)
  (define max-depth (max (+ min-depth 2) n))
  (define stretch (check (make 0 (+ max-depth 1))))
  (define long-lived-tree (make 0 max-depth))
  (define checks
    (for/list ([d (in-range 4 (+ max-depth 1) 2)])
      (define iterations (expt 2 (+ (- max-depth d) min-depth)))
      (for/fold ([c 0]) ([i (in-range iterations)])
        (unsafe-fx+ c (unsafe-fx+ (check (make i d))
                                  (check (make (unsafe-fx- 0 i) d)))))))
  (cons stretch (append checks (list (check long-lived-tree)))))
