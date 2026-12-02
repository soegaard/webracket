;; Module-free fixture; the host regression also wraps this exact body in a module.
;; Original repro: compilation used to fail in datum->construction-expr.
(displayln (prefab-struct-key '#s(point 1 2)))

;; prefab-literal-point : -> prefab-struct?
;;   Return the same quoted point on every call, including calls across modules.
(define (prefab-literal-point) '#s(point 1 2))

;; prefab-literal-field : prefab-struct? exact-nonnegative-integer? -> any/c
;;   Read a stored field without depending on a generated accessor name.
(define (prefab-literal-field p i)
  (vector-ref (struct->vector p) (add1 i)))

;; prefab-literal-getter : any/c -> (-> prefab-struct?)
;;   Keep a shared literal inside separately created closures.
(define (prefab-literal-getter unused)
  (lambda () '#s(prefab-quote-closure (1 2))))

(define prefab-literal-results
  (list
   (list 'key (eq? (prefab-struct-key (prefab-literal-point)) 'point))
   (list 'fields (equal? (struct->vector (prefab-literal-point)) '#(struct:point 1 2)))
   (list 'zero-fields
         (and (eq? (prefab-struct-key '#s(prefab-quote-empty)) 'prefab-quote-empty)
              (equal? (struct->vector '#s(prefab-quote-empty)) '#(struct:prefab-quote-empty))))
   (list 'repeated-calls (eq? (prefab-literal-point) (prefab-literal-point)))
   (list 'separate-closures
         (eq? ((prefab-literal-getter 1)) ((prefab-literal-getter 2))))
   (list 'nested-fields
         (let ([p '#s(prefab-quote-nested #s(point 1 2) #(a #s(point 3 4))
                                        #&(#s(point 5 6)) #hash((p . #s(point 7 8))))])
           (and (equal? (struct->vector (prefab-literal-field p 0)) '#(struct:point 1 2))
                (equal? (struct->vector (vector-ref (prefab-literal-field p 1) 1)) '#(struct:point 3 4))
                (equal? (struct->vector (car (unbox (prefab-literal-field p 2)))) '#(struct:point 5 6))
                (equal? (struct->vector (hash-ref (prefab-literal-field p 3) 'p)) '#(struct:point 7 8))
                (immutable? (prefab-literal-field p 1))
                (immutable? (prefab-literal-field p 2))
                (immutable? (prefab-literal-field p 3)))))
   (list 'prefab-in-container
         (let ([v '#(#s(point 1 2) (#s(prefab-quote-empty)))])
           (and (eq? (prefab-struct-key (vector-ref v 0)) 'point)
                (eq? (prefab-struct-key (car (vector-ref v 1))) 'prefab-quote-empty))))
   (list 'inherited-fields
         (let ()
           (define p '#s((prefab-quote-child prefab-quote-parent 2) 10 20 30))
           (define-values (parent make-parent parent? parent-ref parent-set!)
             (make-struct-type 'prefab-quote-parent #f 2 0 #f '() 'prefab #f '(0 1)))
           (define-values (child make-child child? child-ref child-set!)
             (make-struct-type 'prefab-quote-child parent 1 0 #f '() 'prefab #f '(0)))
           (and (parent? p) (child? p) (= (parent-ref p 0) 10)
                (= (parent-ref p 1) 20) (= (child-ref p 0) 30)
                (equal? (prefab-struct-key p) (prefab-struct-key (make-child 10 20 30))))))
   (list 'constructor-shadowing
         (let ([make-prefab-struct (lambda args 'user-constructor)])
           (and (eq? (make-prefab-struct) 'user-constructor)
                (equal? (struct->vector '#s(prefab-quote-shadow 9)) '#(struct:prefab-quote-shadow 9)))))
   (list 'runtime-construction-remains-fresh
         (let ([p (make-prefab-struct 'point 1 2)]
               [q (make-prefab-struct 'point 1 2)])
           (and (equal? p q) (not (eq? p q)))))))

(displayln prefab-literal-results)
