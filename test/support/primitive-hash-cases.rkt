#lang racket/base

(require racket/list)

(provide hash-operation-arities hash-operation-primitives hash-operation-arity-checks
         hash-lookup-primitives hash-boolean-result-primitives hash-single-result-refinements
         hash-operation-arguments hash-operation-cases module-hash-operation-cases hash-operation-imports)

(define variadic-hash-constructors '(hash hasheq hasheqv hashalw))
(define mutable-alist-constructors '(make-hash make-hasheq make-hasheqv make-hashalw))
(define immutable-alist-constructors
  '(make-immutable-hash make-immutable-hasheq make-immutable-hasheqv make-immutable-hashalw))
(define hash-lookup-primitives '(hash-ref hash-ref-key))
(define hash-boolean-result-primitives '(hash-empty? hash-has-key?))
(define hash-single-result-refinements
  '(hash-empty? hash-has-key? hash-set hash-set! hash-remove hash-remove! hash-clear!))

(define hash-operation-arities
  (append (for/list ([name (in-list variadic-hash-constructors)])
            (cons name (arity-at-least 0)))
          (for/list ([name (in-list (append mutable-alist-constructors immutable-alist-constructors))])
            (cons name '(0 1)))
          '((hash-count . 1) (hash-copy . 1) (hash-empty? . 1) (hash-has-key? . 2)
            (hash-set . 3) (hash-set! . 3) (hash-remove . 2) (hash-remove! . 2)
            (hash-clear . 1) (hash-clear! . 1) (hash-ref . (2 3)) (hash-ref-key . (2 3)))))
(define hash-operation-primitives (map car hash-operation-arities))

(define hash-operation-arity-checks
  (for/list ([entry (in-list hash-operation-arities)])
    (define arity (cdr entry))
    (for/list ([n '(0 1 2 3 6)])
      (cond [(arity-at-least? arity) (>= n (arity-at-least-value arity))]
            [(list? arity) (and (memv n arity) #t)]
            [else (= n arity)]))))

;; hash-operation-arguments : symbol? -> (listof list?)
;;   Supply finite valid and invalid calls independently of the declarations.
(define (hash-operation-arguments name)
  (cond
    [(memq name variadic-hash-constructors)
     '(() ('key) ('key #f) ('a 1 'b 2 'c) ('a 1 'b 2 'c 3))]
    [(or (memq name mutable-alist-constructors) (memq name immutable-alist-constructors))
     '(() ('()) ('((a . 1) (b . #f))) (#f) ('(invalid)) ('((a . 1) . invalid)))]
    [else
     (case name
       [(hash-count hash-copy hash-empty?)
        '(((hash)) ((hashalw 'a #f)) ((make-hasheq)) ((make-hasheqv '((a . 1)))) (#f))]
       [(hash-has-key?)
        '(((hasheq 'a #f) 'a) ((make-hash '((a . 1))) 'a) ((hash) 'a) ((make-hash) 'a) (#f 'a))]
       [(hash-set hash-set!)
        '(((hash 'a 1) 'a #f) ((make-hash '((a . 1))) 'a #f)
          ((hashalw) 'b 2) ((make-hasheqv) 'b 2) (#f 'a 2))]
       [(hash-remove hash-remove!)
        '(((hash 'a 1) 'a) ((hash 'a 1) 'missing) ((make-hasheq '((a . 1))) 'a)
          ((make-hashalw '((a . 1))) 'missing) (#f 'a))]
       [(hash-clear hash-clear!) '(((hash)) ((hasheq 'a 1)) ((make-hasheqv '((a . 1)))) (#f))]
       [(hash-ref hash-ref-key)
        '(((hash 'a #f) 'a) ((make-hash '((a . #f))) 'a)
          ((hash) 'missing) ((make-hash) 'missing)
          ((hash) 'missing 'fallback)
          ((hash) 'missing (lambda () (values)))
          ((make-hash) 'missing (lambda () (values 'left 'right)))
          (#f 'a) (#f 'a 'fallback))])]))

;; hash-call : symbol? symbol? list? -> list?
;;   Construct a direct call or pass the procedure through an opaque apply.
(define (hash-call style name arguments)
  (if (eq? style 'direct)
      (cons name arguments)
      `(runtime-apply ,name (list ,@arguments))))

(define odd-constructor-cases
  (for*/list ([name (in-list variadic-hash-constructors)] [style '(direct first-class)])
    (define args '((mark 'a) (mark 'value) (mark 'b)))
    (list (string->symbol (format "hash-odd-~a-~a" name style))
          `(let ([events '()])
             (define (mark value)
               (set! events (cons value events))
               value)
             (define result (observe-single-result (lambda () ,(hash-call style name args))))
             (list (procedure-arity-includes? ,name 3) result (reverse events)))
          '(returned (#t contract (a value b))))))

(define lookup-fallback-cases
  (for*/list ([name (in-list hash-lookup-primitives)] [style '(direct first-class)]
              [table '((hash) (make-hash))] [payload '(() (left right))])
    (define call (hash-call style name
                            (list table ''missing
                                  `(lambda () (set! calls (add1 calls)) (values ,@(map (lambda (v) (list 'quote v)) payload))))))
    (list (string->symbol (format "hash-fallback-~a-~a-~a-~a" name style (car table) (length payload)))
          `(let ([calls 0])
             (define delivered (call-with-values (lambda () ,call) list))
             (define one-value
               (observe-single-result (lambda () (let ([value ,call]) value))))
             (list delivered one-value calls))
          `(returned (,payload arity 2)))))

(define hash-operation-cases
  (append
   odd-constructor-cases lookup-fallback-cases
   '((hash-equal-always-emptiness
      (list (hash-empty? (hashalw)) (hash-empty? (hashalw 'a #f)))
      (returned (#t #f)))
     (hash-mutate-and-copy
      (let* ([original (hasheq 'id 1)]
             [copy (hash-copy original)]
             [set-result (let ([r (hash-set! copy 'id 2)]) r)]
             [after-set (hash-ref copy 'id)]
             [remove-result (hash-remove! copy 'id)])
        (hash-set! copy 'other 3)
        (let ([clear-result (hash-clear! copy)])
          (list (hash-ref original 'id) after-set (void? set-result) (void? remove-result)
                (void? clear-result) (hash-eq? copy) (hash-empty? copy))))
      (returned (1 2 #t #t #t #t #t)))
     (hash-functional-edits
      (let* ([original (hashalw 'a #f)]
             [added (hash-set original 'b 7)]
             [removed (hash-remove added 'a)]
             [cleared (hash-clear removed)])
        (list (hash-has-key? original 'a) (hash-has-key? original 'b)
              (hash-ref removed 'b) (hash-count removed) (hash-has-key? removed 'a)
              (hash-equal-always? cleared) (immutable? cleared) (hash-empty? cleared)))
      (returned (#t #f 7 1 #f #t #t #t)))
     (hash-stored-key-identity
      (let* ([stored (list 'key)] [query (list 'key)] [table (hash stored #f)])
        (list (eq? stored query) (eq? (hash-ref-key table query) stored)))
      (returned (#f #t)))
     (hash-read-across-mutation
      (let ([table (make-hash)])
        (define before (hash-empty? table))
        (hash-set! table 'key #f)
        (list before (hash-empty? table) (hash-has-key? table 'key)))
      (returned (#t #f #t)))
     (hash-membership-invokes-key-comparison
      (let ([called? #f])
        (struct key (id)
          #:property prop:equal+hash
          (list (lambda (a b recur) (set! called? #t) (= (key-id a) (key-id b)))
                (lambda (v recur) (set! called? #t) (key-id v))
                (lambda (v recur) (set! called? #t) (key-id v))))
        (define table (hash (key 7) #t))
        (set! called? #f)
        (hash-has-key? table (key 7))
        called?)
      (returned #t))
     (hash-unused-membership-check (begin (hash-has-key? #f 'a) 'done) contract)
     (hash-unused-mutation-check (begin (hash-set! (hash) 'a 1) 'done) contract)
     (hash-discarded-operand-arity (begin (hash-empty? (values 1 2)) 'done) arity)
     (hash-shadowed-result
      (let ([hash-set (lambda (h k v) (values k v))])
        (let ([result (hash-set (hash) 'a #f)]) result))
      arity)
     (hash-shadowed-predicate
      (let ([hash-empty? (lambda (h) 'non-boolean)])
        (hash-empty? (hash)))
      (returned non-boolean)))))

(define hash-operation-imports
  '((require (only-in racket/base [hash renamed-hash] [hash-set! renamed-hash-set!]
                                  [hash-empty? renamed-hash-empty?] [hash-ref-key renamed-hash-ref-key]))))

(define module-hash-operation-cases
  '((hash-renamed-constructor (hash-ref (renamed-hash 'a 7) 'a) (returned 7))
    (hash-renamed-mutation
     (let ([m (make-hasheq)])
       (define result (renamed-hash-set! m 'a #f))
       (list (void? result) (renamed-hash-empty? m)))
     (returned (#t #f)))
    (hash-renamed-fallback
     (call-with-values (lambda () (renamed-hash-ref-key (hash) 'a (lambda () (values 7 8)))) list)
     (returned (7 8)))))
