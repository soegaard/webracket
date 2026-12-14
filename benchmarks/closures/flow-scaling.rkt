#lang racket/base

;; Run through tools/verify-separate.py tests. Each row times construction and
;; saturation of the actual compiler graph, excluding input generation and GC
;; before each trial. The byte delta includes garbage from the measured work.
(require racket/list rackunit "../../pkgs/webracket-lib/compiler/private/procedure-flow.rkt")

;; exercise : symbol? natural? -> (values list? boolean?)
;;   Check the final fact as well as work counts, including cyclic inputs.
(define (exercise shape n)
  (define g (make-flow))
  (define seed (flow-node g 'car))
  ;; identity : -> cell?
  ;;   Share the argument node with the procedure's result.
  (define (identity)
    (define x (flow-node g))
    (flow-node g (flow-procedure (gensym) (vector x) x)))
  (define shared (identity))
  (define slots (and (eq? shape 'vector-shared) (flow-make-vector g seed)))
  (define result
    (for/fold ([prev seed]) ([i (in-range n)])
      (define out (flow-node g))
      (case shape
        [(alias) (flow-link! g prev out)]
        [(cycle) (flow-link! g prev out) (flow-link! g out prev)]
        [(nested) (flow-call! g (identity) (list prev) out)]
        [(mutual)
         (define f (identity))
         (define h (identity))
         (flow-call! g f (list prev) out)
         (flow-call! g h (list out) prev)]
        [(independent) (flow-call! g (identity) (list seed) out)]
        [(shared) (flow-call! g shared (list seed) out)]
        [(overflow)
         (define choices (flow-node g 'car))
         (flow-add! g choices 'cdr)
         (flow-link! g (identity) choices)
         (flow-call! g choices (list prev) out)]
        [(unknown)
         (flow-call! g (flow-node g 'unknown) (list (identity) shared) out)]
        [(vector-shared)
         ;; A separate edge from every write to every read would be quadratic.
         (flow-vector-set! g slots prev)
         (flow-link! g (flow-vector-ref g slots) out)]
        [(vector-chain)
         (define slot (flow-make-vector g prev))
         (flow-link! g (flow-vector-ref g slot) out)]
        [(pairs)
         (define p (flow-node g))
         (flow-call! g (flow-node g 'cons) (list p prev) p)
         (flow-call! g (flow-node g 'cdr) (list p) out)])
      out))
  (flow-run! g)
  (values (flow-counts g) (flow-targets result 1)))

(module+ test
  (for ([shape '(alias cycle nested mutual independent shared overflow unknown pairs
                       vector-shared vector-chain)])
    (define previous #f)
    (for ([n '(128 256 512 1024 2048 4096 8192)])
      (define rows
        (for/list ([i (in-range 5)])
          (collect-garbage 'minor)
          (define before (current-memory-use 'cumulative))
          (define start (current-inexact-monotonic-milliseconds))
          (define-values (counts result) (exercise shape n))
          (define elapsed (- (current-inexact-monotonic-milliseconds) start))
          (define bytes (- (current-memory-use 'cumulative) before))
          (check-equal? result (if (memq shape '(overflow unknown)) #f '(car)))
          (list elapsed bytes counts)))
      (define median (list-ref (sort rows < #:key car) 2))
      (define counts (caddr median))
      (when previous
        (for ([old (in-list previous)] [new (in-list counts)])
          (check-true (<= new (+ (* 2 old) 4)))))
      (set! previous counts)
      (printf "~a ~a ~a ~a ~a ~a ~a\n" shape n (car counts) (cadr counts)
              (caddr counts) (car median) (cadr median)))))
