;; Adapted from Jim Miller's R7RS Conform type checker. A node stores its
;; name, proved conformances, provisional conformances and operation edges.
;; Each edge carries an operation name, an argument type and a result type.

;; node : string? -> vector?
;;   Allocate a type before installing its possibly recursive signatures.
(define (node name) (vector name '() '() '()))

;; name-of : vector? -> string?
;;   Return the type's printable name.
(define (name-of x) (vector-ref x 0))

;; edges : vector? -> list?
;;   Return the operations implemented by a type.
(define (edges x) (vector-ref x 3))

;; adjoin : any/c list? -> list?
;;   Extend an identity set without introducing duplicates.
(define (adjoin item xs) (if (memq item xs) xs (cons item xs)))

;; shortest-first : list? -> list?
;;   Preserve the upstream split and merge order for equally short names.
(define (shortest-first xs)
  ;; merge : list? list? -> list?
  ;;   Merge the two sorted halves, choosing the first on a tie.
  (define (merge a b)
    (cond
      [(null? a) b]
      [(< (string-length (name-of (car b))) (string-length (name-of (car a))))
       (cons (car b) (merge (cdr b) a))]
      [else (cons (car a) (merge (cdr a) b))]))
  (if (null? (cdr xs))
      xs
      (let split ([rest xs] [a '()] [b '()])
        (if (null? rest)
            (merge (shortest-first a) (shortest-first b))
            (split (cdr rest) b (cons (car rest) a))))))

;; conform : symbol? symbol? string? string? -> list?
;;   Close four recursive types under meet and join until the lattice stabilizes.
(define (conform a0 b0 c0 d0)
  (define any (node "any"))
  (define none (node "none"))
  (define a (node (symbol->string a0)))
  (define b (node (symbol->string b0)))
  (define c (node c0))
  (define d (node d0))
  (define nodes (list a b c d any none))
  (define meets (vector '()))
  (define joins (vector '()))

  ;; conforms? : vector? vector? -> boolean?
  ;;   Break cycles with provisional edges. Commit them only if every check succeeds.
  (define (conforms? x y)
    (define touched '())
    ;; visit : vector? vector? -> boolean?
    ;;   Compare results covariantly and arguments contravariantly.
    (define (visit x y)
      (cond
        [(or (eq? x none) (eq? y any)) #t]
        [(or (eq? x any) (eq? y none)) #f]
        [(or (memq y (vector-ref x 1)) (memq y (vector-ref x 2))) #t]
        [else
         (vector-set! x 2 (cons y (vector-ref x 2)))
         (set! touched (adjoin x touched))
         (let loop ([todo (edges y)])
           (cond
             [(null? todo) #t]
             [else
              (define target (car todo))
              (define source (assq (car target) (edges x)))
              (and source (visit (caddr source) (caddr target))
                   (visit (cadr target) (cadr source)) (loop (cdr todo)))]))]))
    (define ok (visit x y))
    (for-each (lambda (t)
                (when ok (vector-set! t 1 (append (vector-ref t 2) (vector-ref t 1))))
                (vector-set! t 2 '()))
              touched)
    ok)

  ;; combine : boolean? vector? vector? -> vector?
  ;;   Memoize a meet or join before recursively combining its signatures.
  (define (combine meet? x y)
    (define table (if meet? meets joins))
    (define row (assq x (vector-ref table 0)))
    (define hit (and row (assq y (vector-ref (cdr row) 0))))
    (cond
      [(eq? x y) x]
      [hit (cdr hit)]
      [(conforms? x y) (if meet? y x)]
      [(conforms? y x) (if meet? x y)]
      [else
       (define result (node (string-append "(" (name-of x) (if meet? " ^ " " v ") (name-of y) ")")))
       (define line (if row (cdr row) (vector '())))
       (define left (map car (edges x)))
       (define right (map car (edges y)))
       (define ops
         (let loop ([xs left] [ys right])
           (cond
             [(null? xs) (if meet? '() ys)]
             [(not meet?) (loop (cdr xs) (adjoin (car xs) ys))]
             [(memq (car xs) ys) (cons (car xs) (loop (cdr xs) ys))]
             [else (loop (cdr xs) ys)])))
       ;; signature : symbol? vector? -> pair?
       ;;   Supply the default signature for an operation absent on one side.
       (define (signature op t) (or (assq op (edges t)) (list op none any)))
       (set! nodes (cons result nodes))
       (unless row (vector-set! table 0 (cons (cons x line) (vector-ref table 0))))
       (vector-set! line 0 (cons (cons y result) (vector-ref line 0)))
       (vector-set! result 3
                    (map (lambda (op)
                           (let* ([l (signature op x)] [r (signature op y)]
                                  [arg (combine (not meet?) (cadr l) (cadr r))]
                                  [res (combine meet? (caddr l) (caddr r))])
                             (list op arg res)))
                         ops))
       result]))

  ;; classify : list? -> list?
  ;;   Group mutually conforming nodes and choose a shortest name per class.
  (define (classify xs)
    (let loop ([xs xs] [classes '()])
      (cond
        [(null? xs) (map shortest-first classes)]
        [else
         (define x (car xs))
         ;; insert : list? -> list?
         ;;   Place x into its first matching class or start a new one.
         (define (insert cs)
           (cond
             [(null? cs) (list (list x))]
             [(and (conforms? x (caar cs)) (conforms? (caar cs) x))
              (cons (cons x (car cs)) (cdr cs))]
             [else (cons (car cs) (insert (cdr cs)))]))
         (loop (cdr xs) (insert classes))])))

  ;; reduce! : list? -> void?
  ;;   Redirect the graph to class representatives and prune obsolete cache entries.
  (define (reduce! classes)
    ;; rep : vector? -> vector?
    ;;   Find the representative of a node in the current partition.
    (define (rep x)
      (let loop ([cs classes])
        (if (memq x (car cs)) (caar cs) (loop (cdr cs)))))
    ;; retain : list? procedure? -> list?
    ;;   Keep rows keyed by representatives and rewrite their values.
    (define (retain rows update)
      (cond
        [(null? rows) '()]
        [(eq? (caar rows) (rep (caar rows)))
         (cons (cons (caar rows) (update (cdar rows))) (retain (cdr rows) update))]
        [else (retain (cdr rows) update)]))
    (set! nodes (map car classes))
    (for-each (lambda (x)
                (vector-set! x 1 (map rep (vector-ref x 1)))
                (vector-set! x 3 (map (lambda (e) (list (car e) (rep (cadr e)) (rep (caddr e))))
                                      (edges x))))
              nodes)
    (for-each (lambda (table)
                (vector-set! table 0
                             (retain (vector-ref table 0)
                                     (lambda (row) (vector (retain (vector-ref row 0) rep))))))
              (list meets joins)))

  (vector-set! a 3 (list (list 'phi any b)))
  (vector-set! b 3 (list (list 'phi any a) (list 'theta any b)))
  (vector-set! c 3 (list (list 'theta any b)))
  (vector-set! d 3 (list (list 'phi any c) (list 'theta any d)))
  (let step ([old nodes])
    (for-each (lambda (x)
                (for-each (lambda (y) (combine #t x y) (combine #f x y)) old))
              old)
    (reduce! (classify nodes))
    (if (= (length old) (length nodes)) (map name-of nodes) (step nodes))))
