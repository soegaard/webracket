#lang racket/base

(require (only-in racket/function arity-includes?)
         (only-in "primitive-arity.rkt" core-primitive-arity))

;; A node starts empty, admits two distinct tokens and then widens to
;; unknown. Keep a non-procedure alternative distinct from no flow.
;; Tokens are interned per lifted procedure, primitive or allocation site.
(provide make-flow flow-node flow-add! flow-link! flow-escape! flow-call!
         flow-make-vector flow-vector-ref flow-vector-set! flow-guarded-target
         flow-make-box flow-box-ref flow-box-set!
         flow-run! flow-targets flow-counts current-flow-observer flow-primitive-arity
         (struct-out flow-procedure))

(struct graph (pending escaped nodes edges events) #:mutable)
(struct cell (facts uses) #:mutable)
(struct flow-procedure (label formals result))
;; Created once per syntactic cons application. Fields are graph nodes,
;; so a recursive list never requires recursive expansion of its shape.
(struct flow-pair (left right))
;; One bounded summary per compiler box or vector allocation site, shared
;; across aliases and (for vectors) all indices. Keep their operations distinct.
(struct flow-storage (kind contents))
(define current-flow-observer (make-parameter #f))

;; Only admit ordinary procedure objects whose small positional calls can
;; use the existing primapp lowering. Registration alone also covers control
;; operations, compiler-only helpers and entries with special conventions.
;; Keep result-count proofs independent of this list.
(define ordinary-primitive-arities
  (for/hasheq ([name (in-list
                      '(make-bytes bytes-length bytes-ref bytes-set! bytes-append subbytes
                        bytes->string/utf-8 string->bytes/utf-8
                        make-string string-length string-ref string-set! substring string-copy
                        string-foldcase string-upcase string-downcase
                        char->integer integer->char char-upcase char-downcase
                        cons car cdr cadr caddr list append reverse length list-ref list-tail
                        box box-immutable unbox set-box!
                        vector vector-immutable make-vector vector-length vector-ref vector-set!
                        vector-copy vector->list list->vector vector->values
                        not eq? eqv? null? pair? list? box? vector? bytes? byte? string?
                        char? boolean? symbol? number? integer? exact-integer? fixnum? flonum?
                        zero? negative? positive? even? odd?
                        add1 sub1 abs + - * / quotient remainder modulo quotient/remainder))])
    (values name (core-primitive-arity name))))

;; flow-primitive-arity : any/c -> (or/c #f procedure-arity?)
;;   Recognize only the binary lowering for variadic comparisons.
(define (flow-primitive-arity v)
  (case v
    [(< <= > >= =) 2]
    [else (hash-ref ordinary-primitive-arities v #f)]))

;; make-flow : -> graph?
;;   Allocate a worklist and an escape set for one compilation.
(define (make-flow)
  (graph '() (make-hasheq) 0 0 0))

;; flow-counts : graph? -> (listof natural?)
;;   Report node, subscription and propagation counts for scaling tests.
(define (flow-counts g)
  (list (graph-nodes g) (graph-edges g) (graph-events g)))

;; flow-node : graph? [any/c] -> cell?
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
    (when (flow-storage? fact)
      ;; An unknown consumer can both read and overwrite any slot. Widening
      ;; exposes the contents already stored, as well as future writes.
      (flow-add! g (flow-storage-contents fact) 'unknown))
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

;; flow-make-storage : graph? symbol? (or/c cell? #f) -> cell?
;;   Copy fill facts into a fresh summary. A missing fill represents a
;;   known non-callable value, such as a vector's zero or a letrec sentinel.
(define (flow-make-storage g kind fill)
  (define contents (flow-node g (and (not fill) 'noncallable-fill)))
  (when fill (flow-link! g fill contents))
  (flow-node g (flow-storage kind contents)))

;; flow-storage-ref : graph? symbol? cell? -> cell?
;;   Subscribe to each possible source, including subsequent writes.
(define (flow-storage-ref g kind src)
  (define result (flow-node g))
  (watch! g src
          (lambda (v)
            (if (and (flow-storage? v) (eq? kind (flow-storage-kind v)))
                (flow-link! g (flow-storage-contents v) result)
                (flow-add! g result 'unknown))))
  result)

;; flow-storage-set! : graph? symbol? cell? cell? -> void?
;;   Expose the stored value if any destination is opaque.
(define (flow-storage-set! g kind dst value)
  (watch! g dst
          (lambda (v)
            (if (and (flow-storage? v) (eq? kind (flow-storage-kind v)))
                (flow-link! g value (flow-storage-contents v))
                (flow-escape! g value)))))

;; flow-make-vector : graph? (or/c cell? #f) -> cell?
;;   Summarize the initial contents of all slots.
(define (flow-make-vector g fill) (flow-make-storage g 'vector fill))

;; flow-vector-ref : graph? cell? -> cell?
;;   Read from any slot of a known vector.
(define (flow-vector-ref g src) (flow-storage-ref g 'vector src))

;; flow-vector-set! : graph? cell? cell? -> void?
;;   Account for a write to any vector slot.
(define (flow-vector-set! g dst value) (flow-storage-set! g 'vector dst value))

;; flow-make-box : graph? (or/c cell? #f) -> cell?
;;   Track one compiler-created lexical cell.
(define (flow-make-box g fill) (flow-make-storage g 'box fill))

;; flow-box-ref : graph? cell? -> cell?
;;   Read through a local or captured compiler box.
(define (flow-box-ref g src) (flow-storage-ref g 'box src))

;; flow-box-set! : graph? cell? cell? -> void?
;;   Include initialization and every later assignment.
(define (flow-box-set! g dst value) (flow-storage-set! g 'box dst value))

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
              ;; Applying a non-callable fill cannot return or
              ;; pass the arguments to an unknown procedure.
              [(eq? v 'noncallable-fill) (void)]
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

;; flow-guarded-target : (or/c #f list?) -> (or/c #f flow-procedure?)
;;   Recognize exactly one closure and a non-callable fill, in either order.
(define (flow-guarded-target vs)
  (and (pair? vs) (pair? (cdr vs)) (null? (cddr vs))
       (memq 'noncallable-fill vs) (findf flow-procedure? vs)))

;; flow-targets : cell? natural? -> (or/c #f list?)
;;   Check the call against each target. Only small primitive calls are
;;   specialized. Keep the default alongside a closure to force a callability check.
(define (flow-targets n argc)
  (define vs (cell-facts n))
  (and (pair? vs)
       (for/and ([v (in-list vs)])
         (cond
           [(flow-procedure? v) (= argc (vector-length (flow-procedure-formals v)))]
           [(eq? v 'noncallable-fill) (flow-guarded-target vs)]
           [(and (<= argc 3) (flow-primitive-arity v))
            => (lambda (arity) (arity-includes? arity argc))]
           [else #f]))
       vs))

(module+ test
  (require rackunit)
  (define g (make-flow))
  (for ([name '(even? odd?)])
    (define pred (flow-node g name))
    (check-equal? (flow-targets pred 1) (list name))
    (check-false (flow-targets pred 0))
    (check-false (flow-targets pred 2)))
  (for ([name '(< <= > >= =)])
    (define cmp (flow-node g name))
    (check-equal? (flow-targets cmp 2) (list name))
    (check-false (flow-targets cmp 1))
    (check-false (flow-targets cmp 3)))
  (for ([(name arity) (in-hash ordinary-primitive-arities)])
    (check-pred procedure-arity? arity (symbol->string name)))
  (for ([entry '((make-bytes 1 2) (bytes-ref 2) (bytes-set! 3)
                 (bytes->string/utf-8 1 2 3) (string->bytes/utf-8 1 2 3)
                 (append 0 1 2 3) (+ 0 1 2 3) (- 1 2 3) (vector-copy 1 2 3)
                 (substring 2 3) (vector-set! 3) (string-foldcase 1)
                 (apply) (call-with-values) (values) (catch) (unknown))])
    (define op (flow-node g (car entry)))
    (for ([argc (in-range 5)])
      (check-equal? (flow-targets op argc)
                    (and (memv argc (cdr entry)) (list (car entry))))))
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
  (check-false (flow-targets out 1))

  ;; A read subscribed before a write must also see later writes through aliases.
  (define slots (flow-make-vector g #f))
  (define alias (flow-node g))
  (define read-slot (flow-vector-ref g slots))
  (flow-run! g)
  (check-false (flow-targets read-slot 1))
  (flow-vector-set! g alias (flow-node g f))
  (flow-link! g slots alias)
  (flow-run! g)
  (check-eq? (flow-guarded-target (flow-targets read-slot 1)) f)
  (check-false (flow-targets read-slot 2))
  (check-false (flow-guarded-target (list f h 'noncallable-fill)))
  (check-false (flow-guarded-target '(noncallable-fill car)))
  (flow-vector-set! g slots (flow-node g h))
  (flow-run! g)
  (check-false (flow-targets read-slot 1))

  (test-case "a captured box tracks late writes and loses its proof on escape"
    (define box (flow-make-box g #f))
    (define capture (flow-node g))
    (define read (flow-box-ref g capture))
    (flow-link! g box capture)
    (flow-run! g)
    (check-false (flow-targets read 1))
    (flow-box-set! g box (flow-node g f))
    (flow-run! g)
    (check-eq? (flow-guarded-target (flow-targets read 1)) f)
    (check-false (flow-targets read 2))
    (flow-escape! g capture)
    (flow-run! g)
    (check-false (flow-targets read 1))
    (define late-param (flow-node g 'car))
    (define late-target (flow-procedure 'late (vector late-param) late-param))
    (flow-box-set! g box (flow-node g late-target))
    (flow-run! g)
    (check-false (flow-targets late-param 1)))

  (test-case "two writes through a box alias invalidate a guarded target"
    (define box (flow-make-box g #f))
    (define alias (flow-node g))
    (flow-link! g box alias)
    (define read (flow-box-ref g box))
    (flow-box-set! g alias (flow-node g f))
    (flow-box-set! g box (flow-node g h))
    (flow-run! g)
    (check-false (flow-targets read 1)))

  ;; A conditional destination can refer to either vector. Neither write
  ;; changes the original fill binding.
  (define fill (flow-node g 'car))
  (define v1 (flow-make-vector g fill))
  (define v2 (flow-make-vector g fill))
  (define dest (flow-node g))
  (define first-read (flow-vector-ref g v1))
  (define second-read (flow-vector-ref g v2))
  (flow-link! g v1 dest)
  (flow-link! g v2 dest)
  (flow-vector-set! g dest (flow-node g 'cdr))
  (flow-run! g)
  (check-equal? (flow-targets fill 1) '(car))
  (for ([read (list first-read second-read)])
    (check-equal? (sort (flow-targets read 1) symbol<?) '(car cdr)))
  (flow-add! g dest 'unknown)
  (flow-run! g)
  (check-false (flow-targets first-read 1))
  (check-false (flow-targets second-read 1))

  ;; A write through an unknown destination can publish a private vector.
  (define nested (flow-make-vector g (flow-node g f)))
  (define nested-read (flow-vector-ref g nested))
  (flow-run! g)
  (check-equal? (flow-targets nested-read 1) (list f))
  (flow-vector-set! g (flow-node g 'unknown) nested)
  (flow-run! g)
  (check-false (flow-targets nested-read 1))

  ;; Unknown code can call a stored procedure with arbitrary arguments,
  ;; including when the store happens after the vector escaped.
  (for ([late? '(#f #t)])
    (define param (flow-node g 'car))
    (define callback (flow-node g (flow-procedure 'callback (vector param) param)))
    (define v (flow-make-vector g (and (not late?) callback)))
    (define item (flow-vector-ref g v))
    (flow-escape! g v)
    (flow-run! g)
    (when late? (flow-vector-set! g v callback))
    (flow-run! g)
    (check-false (flow-targets param 1))
    (check-false (flow-targets item 1)))

  ;; Escaping a cycle visits each summary once.
  (define cycle (flow-make-vector g #f))
  (define cycle-read (flow-vector-ref g cycle))
  (flow-vector-set! g cycle cycle)
  (flow-run! g)
  (check-equal? (length (cell-facts cycle-read)) 2)
  (flow-escape! g cycle)
  (flow-run! g)
  (check-equal? (cell-facts cycle-read) '(unknown)))
