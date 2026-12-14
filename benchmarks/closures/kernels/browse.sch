;; Based on Richard Gabriel's public-domain BROWSE patterns. Classify the
;; three named variables directly so matching needs no string conversion.

;; pattern-matches? : list? list? list? -> boolean?
;;   Backtrack over sequence variables and check repeated bindings by value.
(define (pattern-matches? pattern data env)
  (cond
    [(null? pattern) (null? data)]
    [else
     (let ([p (car pattern)] [rest (cdr pattern)])
       (cond
         [(pair? p)
          (and (pair? data) (pair? (car data))
               (pattern-matches? p (car data) env)
               (pattern-matches? rest (cdr data) env))]
         [(eq? p '*)
          (or (pattern-matches? rest data env)
              (and (pair? data) (pattern-matches? pattern (cdr data) env)))]
         [(or (eq? p '*a) (eq? p '*b))
          (let ([binding (assq p env)])
            (if binding
                (pattern-matches? (append (cdr binding) rest) data env)
                (let split ([prefix '()] [suffix data])
                  (or (pattern-matches? rest suffix (cons (cons p (reverse prefix)) env))
                      (and (pair? suffix)
                           (split (cons (car suffix) prefix) (cdr suffix)))))))]
         [(null? data) #f]
         [(eq? p '?b)
          (let ([binding (assq p env)])
            (if binding
                (and (equal? (cdr binding) (car data))
                     (pattern-matches? rest (cdr data) env))
                (pattern-matches? rest (cdr data) (cons (cons p (car data)) env))))]
         [else
          (and (or (eq? p '?) (eq? p (car data)))
               (pattern-matches? rest (cdr data) env))]))]))

;; browse-database : positive-integer? -> list?
;;   Give each unit four records, rotating the first record across units.
(define (browse-database n)
  (define records
    '#((a a a b b b b a a a a a b b a a a)
       (a a b b b b a a (a a) (b b))
       (a a a b (b a) b a b a)))
  (let loop ([i 0] [units '()])
    (if (= i n)
        units
        (let ([a (vector-ref records (modulo i 3))]
              [b (vector-ref records (modulo (+ i 1) 3))]
              [c (vector-ref records (modulo (+ i 2) 3))])
          (loop (+ i 1) (cons (list a b c a) units))))))

;; browse : list? -> list?
;;   Count successful matches for each of the three queries.
(define (browse units)
  (map (lambda (query)
         (let scan ([xs units] [hits 0])
           (if (null? xs)
               hits
               (let search ([rows (car xs)] [n hits])
                 (cond
                   [(null? rows) (scan (cdr xs) n)]
                   [(pattern-matches? query (car rows) '()) (search (cdr rows) (+ n 1))]
                   [else (search (cdr rows) n)])))))
       '((*a ?b *b ?b a *a a *b *a)
         (*a *b *b *a (*a) (*b))
         (? ? * (b a) * ? ?))))
