;; Hash/HAMT regression tests for WebRacket.
;;
;; This file is intentionally separate from test-basics.rkt. It should stay
;; focused on public hash behavior and small internal HAMT/stencil-vector
;; invariants that protect the immutable hash implementation.
;;
;; Compile this file with `--no-stdlib`.

(define (insert-range n empty make-key make-val)
  (let loop ([i 0] [h empty])
    (if (equal? i n)
        h
        (loop (+ i 1)
              (hash-set h (make-key i) (make-val i))))))

(define (all? pred xs)
  (cond
    [(null? xs) #t]
    [else (and (pred (car xs)) (all? pred (cdr xs)))]))

(define (contains-equal? xs v)
  (cond
    [(null? xs) #f]
    [(equal? (car xs) v) #t]
    [else (contains-equal? (cdr xs) v)]))

(define (list-subset-equal? xs ys)
  (all? (lambda (x) (contains-equal? ys x)) xs))

(define (same-values? xs ys)
  (and (equal? (length xs) (length ys))
       (list-subset-equal? xs ys)
       (list-subset-equal? ys xs)))

;; immutable-walk-agrees? : immutable-hash? -> boolean?
;;   Compare callback order and key identity with the public integer positions.
(define (immutable-walk-agrees? h)
  (define pos (hash-iterate-first h))
  (define count 0)
  (define ok? #t)
  (define result
    (hash-for-each h
      (lambda (k v)
        (set! ok? (and ok? pos
                       (eq? k (hash-iterate-key h pos))
                       (equal? v (hash-iterate-value h pos))
                       (equal? (cons k v) (hash-iterate-pair h pos))
                       (equal? (cons k v) (call-with-values
                                           (lambda () (hash-iterate-key+value h pos))
                                           cons))
                       (equal? v (hash-ref h k))))
        (set! count (add1 count))
        (set! pos (and pos (hash-iterate-next h pos)))
        (values k v))))
  (and ok? (not pos) (void? result) (= count (hash-count h))))

;; immutable-walk-reentrant? : -> boolean?
;;   Traverse distinct versions of a persistent tree from inside a callback.
(define (immutable-walk-reentrant?)
  (define outer (insert-range 48 (hasheq) (lambda (i) (* 8 i)) add1))
  (define inner (hash-remove outer 16))
  (define calls 0)
  (hash-for-each outer
    (lambda (k v)
      (hash-for-each inner
        (lambda (k2 v2)
          (when (and (= v (hash-ref outer k)) (= v2 (hash-ref inner k2)))
            (set! calls (add1 calls)))))))
  (and (= calls (* 48 47))
       (immutable-walk-agrees? outer)
       (immutable-walk-agrees? inner)
       (immutable-walk-agrees? (hash))
       (immutable-walk-agrees? (hash (vector 33) 1 "key" 2))
       (immutable-walk-agrees? (hasheqv 1 11 2 22))
       (immutable-walk-agrees? (hashalw "key" 3 "foo" 4))))

;; immutable-fold-agrees? : immutable-hash? -> boolean?
;;   Check projection order, callback order, and single- and two-value consumers.
(define (immutable-fold-agrees? h)
  (define entries '())
  (define calls '())
  (hash-for-each h (lambda (k v) (set! entries (cons (cons k v) entries))))
  (define mapped
    (hash-map h (lambda (k v)
                  (set! calls (cons (cons k v) calls))
                  #f)))
  (define copy (hash-map/copy h (lambda (k v) (values k v))))
  (and (equal? calls entries)
       (equal? (hash->list h) entries)
       (equal? (hash-keys h) (map car entries))
       (equal? (hash-values h) (map cdr entries))
       (= (length mapped) (hash-count h))
       (all? not mapped)
       (equal? h copy)
       (equal? h (hash-filter h (lambda (k v) 'keep)))
       (equal? h (hash-filter-keys h (lambda (k) #t)))
       (equal? h (hash-filter-values h (lambda (v) #t)))))

;; immutable-folds? : -> boolean?
;;   Distinguish missing keys from false values and keep filter argument modes separate.
(define (immutable-folds?)
  (define h (hash 'a 1 'b 2 'c #f))
  (and (immutable-fold-agrees? h)
       (immutable-fold-agrees? (hashalw))
       (immutable-fold-agrees? (insert-range 33 (hasheq) (lambda (i) (* 64 i)) add1))
       (immutable-fold-agrees? (hasheqv 0 #f 1 'x))
       (equal? (hash-filter-keys h (lambda (k) (eq? k 'c))) (hash 'c #f))
       (equal? (hash-filter-values h not) (hash 'c #f))
       (equal? (hash-map/copy h (lambda (k v) (values v k))) (hash 1 'a 2 'b #f 'c))
       (not (equal? h (hash 'a 1 'b 2 'd #f)))
       (not (equal? h (hash 'a 1 'b 2 'c 3)))))

(define (collision/subtree-lookup-and-remove)
  (struct a (hash n)
    #:property prop:equal+hash
    (list
     (lambda (self other recur)
       (and (a? other)
            (equal? (a-hash self) (a-hash other))
            (equal? (a-n self) (a-n other))))
     (lambda (self hash) (a-hash self))
     (lambda (self hash) (a-hash self))))
  (define ht0 (hash (a 1 0) #t))
  (define ht1 (hash (a 1 0) #t
                    (a 1 2) #t))
  (define ht2 (hash (a 1 0) #t
                    (a 1 2) #t
                    (a 33 0) #t))
  (define ht3 (hash (a 1 0) #t
                    (a 33 0) #t))
  (define ht2* (hash-remove ht2 (a 1 2)))
  (and (immutable-walk-agrees? ht0)
       (immutable-walk-agrees? ht1)
       (immutable-walk-agrees? ht2)
       (immutable-fold-agrees? ht2)
       (equal? (hash-count ht0) 1)
       (equal? (hash-count ht1) 2)
       (equal? (hash-count ht2) 3)
       (equal? (hash-count ht3) 2)
       (hash-has-key? ht2 (a 1 0))
       (hash-has-key? ht2 (a 1 2))
       (hash-has-key? ht2 (a 33 0))
       (equal? (hash-ref ht2 (a 1 0)) #t)
       (equal? (hash-ref ht2 (a 1 2)) #t)
       (equal? (hash-ref ht2 (a 33 0)) #t)
       (equal? (hash-count ht2*) 2)
       (not (hash-has-key? ht2* (a 1 2)))
       (hash-has-key? ht2* (a 1 0))
       (hash-has-key? ht2* (a 33 0))))

(define (shifted-integer-immutable-stress)
  (define expected
    (let loop ([i 1] [acc '()])
      (if (equal? i 101)
          (reverse acc)
          (loop (+ i 1) (cons i acc)))))
  (define (exercise shift)
    (define h
      (let loop ([j 0] [h (hash)])
        (if (equal? j 100)
            h
            (loop (+ j 1)
                  (hash-set h (arithmetic-shift j shift) (+ j 1))))))
    (same-values? (hash-values h) expected))
  (and (exercise 0)
       (exercise 1)
       (exercise 5)
       (exercise 7)
       (exercise 12)))

;; immutable-rank-persistence? : -> boolean?
;;   Populate counts before updating a deep child, then revisit every version.
(define (immutable-rank-persistence?)
  (define original (insert-range 64 (hasheq) (lambda (i) (* 512 i)) add1))
  (and (immutable-walk-agrees? original)
       (let* ([larger (hash-set original (* 512 64) 'extra)]
              [changed (hash-set larger 512 #f)]
              [smaller (hash-remove changed 1024)])
         (and (immutable-walk-agrees? larger)
              (immutable-walk-agrees? changed)
              (immutable-walk-agrees? smaller)
              (immutable-walk-agrees? original)
              (equal? (hash-ref original 512) 2)
              (not (hash-ref changed 512))
              (not (hash-has-key? smaller 1024))
              (equal? (hash-count smaller) 64)
              (equal? (hash-count larger) 65)))))

(define (immutable-iterator-invalid-index-defaults)
  (define h (hash 'a 1 'b 2))
  (define pos (hash-iterate-first h))
  (and (fixnum? pos)
       (equal? (hash-iterate-key h (expt 2 80) 'bad) 'bad)
       (equal? (hash-iterate-value (hash) 0 'empty) 'empty)
       (not (hash-iterate-next h 1))
       (equal? (hash-iterate-key h 999 'bad) 'bad)
       (equal? (hash-iterate-value h 999 'bad) 'bad)
       (equal? (hash-iterate-pair h 999 'bad) '(bad . bad))
       (equal? (call-with-values
                (lambda () (hash-iterate-key+value h 999 'bad))
                cons)
               '(bad . bad))))

(define (hash-ref-key-retains-equal-key)
  (define k1 (list 'same))
  (define k2 (list 'same))
  (define h (hash-set (hash) k1 'value))
  (and (not (eq? k1 k2))
       (equal? k1 k2)
       (equal? (hash-ref h k2) 'value)
       (eq? (hash-ref-key h k2) k1)))

(define (hash-keys-subset-basic-immutable)
  (define h0 (hash 'a 1))
  (define h1 (hash 'a 1 'b 2))
  (define h2 (hash 'a 1 'b 2 'c 3))
  (define heq0 (hasheq 'a 1))
  (define heq1 (hasheq 'a 1 'b 2))
  (and (hash-keys-subset? h0 h1)
       (hash-keys-subset? h1 h2)
       (not (hash-keys-subset? h2 h1))
       (not (hash-keys-subset? h1 h0))
       (hash-keys-subset? heq0 heq1)
       (not (hash-keys-subset? heq1 heq0))))

(define (immutable-equality-basic)
  (define h1 (hash 'a 1 'b 2))
  (define h2 (hash 'b 2 'a 1))
  (define h3 (hash 'a 1 'b 3))
  (define heq1 (hasheq 'a 1 'b 2))
  (define heq2 (hasheq 'b 2 'a 1))
  (and (equal? h1 h2)
       (not (equal? h1 h3))
       (equal? heq1 heq2)
       (not (equal? h1 heq1))))

(define (immutable-hash-constructor-kinds)
  (define h (make-immutable-hash '((a . 1) (b . 2))))
  (define heq (make-immutable-hasheq '((a . 1) (b . 2))))
  (define heqv (make-immutable-hasheqv '((1 . one) (2 . two))))
  (define halw (make-immutable-hashalw '((a . 1) (b . 2))))
  (and (immutable-hash? h)
       (hash-equal? h)
       (hash-eq? heq)
       (hash-eqv? heqv)
       (hash-equal-always? halw)
       (equal? (hash-ref h 'a) 1)
       (equal? (hash-ref heq 'b) 2)
       (equal? (hash-ref heqv 2) 'two)
       (equal? (hash-ref halw 'a) 1)))

(define (cross-kind-persistent-update/remove)
  (define expected '(0 2 3 5 6 8 9 11 12 14 15))
  (define (keep? i)
    (not (equal? (remainder i 3) 1)))
  (define (exercise empty make-key same-key?)
    (define built (insert-range 16 empty make-key (lambda (i) (* i 10))))
    (define trimmed
      (let loop ([i 0] [h built])
        (cond
          [(equal? i 16) h]
          [(keep? i) (loop (+ i 1) h)]
          [else (loop (+ i 1) (hash-remove h (make-key i)))])))
    (define pairs (hash->list trimmed))
    (and (equal? (hash-count built) 16)
         (equal? (hash-count trimmed) (length expected))
         (all? (lambda (i)
                 (and (hash-has-key? trimmed (make-key i))
                      (equal? (hash-ref trimmed (make-key i)) (* i 10))
                      (same-key? (hash-ref-key trimmed (make-key i))
                                 (make-key i))))
               expected)
         (all? (lambda (i)
                 (not (hash-has-key? trimmed (make-key i))))
               '(1 4 7 10 13))
         (same-values? (map cdr pairs)
                       (map (lambda (i) (* i 10)) expected))))
  (and (exercise (hasheq)
                 (lambda (i)
                   (list-ref '(k0 k1 k2 k3 k4 k5 k6 k7
                                  k8 k9 k10 k11 k12 k13 k14 k15)
                             i))
                 eq?)
       (exercise (hasheqv) (lambda (i) i) equal?)
       (exercise (hash) (lambda (i) (list i)) equal?)
       (exercise (hashalw) (lambda (i) (list i)) equal?)))

(define (hash-update-functional-basics)
  (define h0 (hash 'a 1))
  (define h1 (hash-update h0 'a add1))
  (define h2 (hash-update h1 'b add1 10))
  (define h3 (hash-update h2 'c add1 (lambda () 20)))
  (and (equal? (hash-ref h0 'a) 1)
       (equal? (hash-ref h1 'a) 2)
       (equal? (hash-ref h2 'b) 11)
       (equal? (hash-ref h3 'c) 21)
       (not (hash-has-key? h0 'b))
       (not (hash-has-key? h2 'c))))

(define (stencil-vector-update-basics)
  (define sv (stencil-vector #b101 'a 'b))
  (define added (stencil-vector-update sv #b0 #b10 'x))
  (define removed (stencil-vector-update added #b100 #b0))
  (define system ($system-stencil-vector #b111 'a 'b 'c))
  ($system-stencil-vector-truncate! system #b011)
  (and (stencil-vector? sv)
       (not (stencil-vector? system))
       ($system-stencil-vector? system)
       (equal? (stencil-vector-mask sv) #b101)
       (equal? (stencil-vector-length sv) 2)
       (equal? (stencil-vector-ref sv 0) 'a)
       (equal? (stencil-vector-ref sv 1) 'b)
       (equal? (stencil-vector-mask added) #b111)
       (equal? (stencil-vector-length added) 3)
       (equal? (stencil-vector-ref added 1) 'x)
       (equal? (stencil-vector-mask removed) #b011)
       (equal? (stencil-vector-length removed) 2)
       (equal? ($stencil-vector-mask system) #b011)
       (equal? ($stencil-vector-length system) 2)))

(list
 (list "immutable hash upstream-derived HAMT regressions"
       (list
        (list "immutable nested traversal and key identity"
              (immutable-walk-reentrant?))
        (list "immutable folds and equality" (immutable-folds?))
        (list "collision/subtree lookup and remove"
              (collision/subtree-lookup-and-remove))
        (list "shifted integer immutable stress"
              (shifted-integer-immutable-stress))
        (list "cached ranks across persistent updates" (immutable-rank-persistence?))
        (list "immutable iterator invalid index defaults"
              (immutable-iterator-invalid-index-defaults))
        (list "hash-ref-key retained key for equal immutable hash"
              (hash-ref-key-retains-equal-key))
        (list "hash-keys-subset? basic immutable"
              (hash-keys-subset-basic-immutable))
        (list "immutable hash equality basic"
              (immutable-equality-basic))
        (list "immutable hash constructor kinds"
              (immutable-hash-constructor-kinds))
        (list "cross-kind persistent update/remove"
              (cross-kind-persistent-update/remove))
        (list "hash-update functional basics"
              (hash-update-functional-basics))
        (list "stencil-vector update basics"
              (stencil-vector-update-basics)))))
