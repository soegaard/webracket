;; Focused bootstrap checks for prefab automatic fields.
;; The same result tree can also be evaluated by Racket.

;; prefab-auto-check : string? (-> any/c) -> list?
;;   Keep every case visible even when a constructor or accessor raises.
(define (prefab-auto-check name thunk)
  (with-handlers ([exn:fail?
                   (lambda (exn)
                     (list (string-append name ": " (exn-message exn)) #f))])
    (list name (thunk))))

;; prefab-auto-contract? : (-> any/c) -> boolean?
;;   Check that an invalid operation raises a contract exception.
(define (prefab-auto-contract? thunk)
  (with-handlers ([exn:fail:contract? (lambda (_exn) #t)])
    (thunk)
    #f))

;; prefab-auto-mask : prefab-key? -> vector?
;;   Read the mutable-field vector from a parentless key, including short keys.
(define (prefab-auto-mask key)
  (let loop ([parts (if (symbol? key) '() (cdr key))])
    (cond
      [(null? parts) #()]
      [(vector? (car parts)) (car parts)]
      [else (loop (cdr parts))])))

(list
 (prefab-auto-check
  "repro: automatic fields are absent from the mutable-field key"
  (lambda ()
    (define-values (st make-p p? p-ref p-set!)
      (make-struct-type 'prefab-mask-repro #f 1 1 #f '() 'prefab #f '(0)))
    (equal? (prefab-auto-mask (prefab-struct-key (make-p 42))) #())))
 (prefab-auto-check
  "repro: missing automatic-field values are rejected"
  (lambda ()
    (prefab-auto-contract?
     (lambda () (make-prefab-struct '(prefab-count-repro 1 (1 #f) #()) 42)))))
 (prefab-auto-check
  "full field values match a type created first"
  (lambda ()
    (define-values (st make-p p? p-ref p-set!)
      (make-struct-type 'prefab-type-first #f 1 1 #f '() 'prefab #f '(0)))
    (define p (make-prefab-struct '(prefab-type-first 1 (1 #f) #()) 42 99))
    (and (p? p)
         (equal? (p-ref p 0) 42)
         (equal? (p-ref p 1) 99)
         (equal? (prefab-struct-key p) (prefab-struct-key (make-p 42))))))
 (prefab-auto-check
  "full field values match a type created afterward"
  (lambda ()
    (define p (make-prefab-struct '(prefab-value-first 1 (1 #f) #()) 42 #f))
    (define-values (st make-p p? p-ref p-set!)
      (make-struct-type 'prefab-value-first #f 1 1 #f '() 'prefab #f '(0)))
    (and (p? p) (equal? (p-ref p 0) 42) (equal? (p-ref p 1) #f))))
 (prefab-auto-check
  "generated constructors retain defaults and their original arity"
  (lambda ()
    (define-values (st make-p p? p-ref p-set!)
      (make-struct-type 'prefab-defaults #f 1 2 'default '() 'prefab #f '(0)))
    (define p (make-p 42))
    (and (equal? (procedure-arity make-p) 1)
         (equal? (p-ref p 1) 'default)
         (equal? (p-ref p 2) 'default)
         (prefab-auto-contract? (lambda () (make-p 42 99))))))
 (prefab-auto-check
  "multiple automatic values are stored in field order"
  (lambda ()
    (define-values (st make-p p? p-ref p-set!)
      (make-struct-type 'prefab-multiple-auto #f 1 2 'default '() 'prefab #f '(0)))
    (define p
      (make-prefab-struct '(prefab-multiple-auto 1 (2 default) #()) 42 'first 'second))
    (and (p? p)
         (equal? (list (p-ref p 0) (p-ref p 1) (p-ref p 2)) '(42 first second)))))
 (prefab-auto-check
  "types containing only automatic fields"
  (lambda ()
    (define-values (st make-p p? p-ref p-set!)
      (make-struct-type 'prefab-only-auto #f 0 2 #f '() 'prefab))
    (define p (make-prefab-struct '(prefab-only-auto 0 (2 #f) #()) 'first 'second))
    (and (p? p)
         (equal? (procedure-arity make-p) 0)
         (equal? (p-ref (make-p) 0) #f)
         (equal? (list (p-ref p 0) (p-ref p 1)) '(first second)))))
 (prefab-auto-check
  "too few and too many total field values are rejected"
  (lambda ()
    (and
     (prefab-auto-contract?
      (lambda () (make-prefab-struct '(prefab-counts 1 (2 #f) #()) 42 #f)))
     (prefab-auto-contract?
      (lambda () (make-prefab-struct '(prefab-counts 1 (2 #f) #()) 42 #f #f 'extra)))
     (prefab-auto-contract?
      (lambda () (make-prefab-struct '(prefab-only-counts 0 (2 #f) #())))))))
 (prefab-auto-check
  "automatic fields remain mutable through generic and specialized mutators"
  (lambda ()
    (define-values (st make-p p? p-ref p-set!)
      (make-struct-type 'prefab-auto-mutation #f 1 1 #f '() 'prefab #f '(0)))
    (define p (make-p 42))
    (define set-auto! (make-struct-field-mutator p-set! 1))
    (p-set! p 1 99)
    (define generic-ok? (equal? (p-ref p 1) 99))
    (set-auto! p 100)
    (and generic-ok?
         (equal? (p-ref p 1) 100)
         (prefab-auto-contract? (lambda () (p-set! p 0 'bad)))
         (prefab-auto-contract?
          (lambda () ((make-struct-field-mutator p-set! 0) p 'bad))))))
 (prefab-auto-check
  "inherited automatic values and mutable field offsets"
  (lambda ()
    (define-values (parent make-parent parent? parent-ref parent-set!)
      (make-struct-type 'prefab-auto-parent #f 2 1 'parent-default '() 'prefab #f '(0)))
    (define-values (child make-child child? child-ref child-set!)
      (make-struct-type 'prefab-auto-child parent 2 1 'child-default '() 'prefab #f '(0)))
    (define p
      (make-prefab-struct '(prefab-auto-child 2 (1 child-default) #(1)
                           prefab-auto-parent 2 (1 parent-default) #(1))
                         10 20 'parent-value 30 40 'child-value))
    (define original-ok?
      (and (parent? p) (child? p)
           (equal? (list (parent-ref p 0) (parent-ref p 1) (parent-ref p 2)
                         (child-ref p 0) (child-ref p 1) (child-ref p 2))
                   '(10 20 parent-value 30 40 child-value))))
    (parent-set! p 1 21)
    (parent-set! p 2 'parent-changed)
    (child-set! p 1 41)
    ((make-struct-field-mutator child-set! 2) p 'child-changed)
    (and original-ok?
         (equal? (list (parent-ref p 1) (parent-ref p 2) (child-ref p 1) (child-ref p 2))
                 '(21 parent-changed 41 child-changed))
         (prefab-auto-contract? (lambda () (parent-set! p 0 'bad)))
         (prefab-auto-contract? (lambda () (child-set! p 0 'bad)))
         (equal? (parent-ref (make-child 10 20 30 40) 2) 'parent-default)
         (equal? (child-ref (make-child 10 20 30 40) 2) 'child-default))))
 (prefab-auto-check
  "automatic fields through three inheritance levels"
  (lambda ()
    (define-values (parent make-parent parent? parent-ref parent-set!)
      (make-struct-type 'prefab-auto-root #f 1 1 0 '() 'prefab #f '(0)))
    (define-values (child make-child child? child-ref child-set!)
      (make-struct-type 'prefab-auto-middle parent 1 1 1 '() 'prefab #f '(0)))
    (define-values (grandchild make-grandchild grandchild? grandchild-ref grandchild-set!)
      (make-struct-type 'prefab-auto-leaf child 1 1 2 '() 'prefab #f '(0)))
    (define p
      (make-prefab-struct '(prefab-auto-leaf 1 (1 2) #()
                           prefab-auto-middle 1 (1 1) #()
                           prefab-auto-root 1 (1 0) #())
                         10 100 20 200 30 300))
    (and (grandchild? p)
         (equal? (list (parent-ref p 0) (parent-ref p 1)
                       (child-ref p 0) (child-ref p 1)
                       (grandchild-ref p 0) (grandchild-ref p 1))
                 '(10 100 20 200 30 300)))))
 (prefab-auto-check
  "omitted initialized-field counts subtract automatic fields"
  (lambda ()
    (define-values (st make-p p? p-ref p-set!)
      (make-struct-type 'prefab-inferred-auto #f 1 1 #f '() 'prefab #f '(0)))
    (define p (make-prefab-struct '(prefab-inferred-auto (1 #f)) 42 99))
    (and (prefab-key? '(prefab-inferred-auto (1 #f)))
         (p? p) (equal? (p-ref p 0) 42) (equal? (p-ref p 1) 99))))
 (prefab-auto-check
  "inferred counts subtract both inherited and local automatic fields"
  (lambda ()
    (define-values (parent make-parent parent? parent-ref parent-set!)
      (make-struct-type 'prefab-inferred-parent #f 1 1 #f '() 'prefab #f '(0)))
    (define-values (child make-child child? child-ref child-set!)
      (make-struct-type 'prefab-inferred-child parent 1 1 0 '() 'prefab))
    (define key '(prefab-inferred-child (1 0) #(0) prefab-inferred-parent 1 (1 #f) #()))
    (define p (make-prefab-struct key 10 20 30 40))
    (child-set! p 0 31)
    (and (prefab-key? key) (child? p)
         (equal? (list (parent-ref p 0) (parent-ref p 1) (child-ref p 0) (child-ref p 1))
                 '(10 20 31 40))
         (equal? (prefab-struct-key p) (prefab-struct-key (make-child 10 30))))))
 (prefab-auto-check
  "inferred counts reject insufficient values without changing the reported key"
  (lambda ()
    (define key '(prefab-inferred-too-short (2 #f)))
    (define message
      (with-handlers ([exn:fail:contract? exn-message])
        (make-prefab-struct key 42)
        #f))
    (and (string? message)
         (string-contains? message (format "~s" key))
         (prefab-auto-contract?
          (lambda ()
            (make-prefab-struct '(prefab-inferred-short-child (1 #f) #()
                                 prefab-inferred-short-parent 1 (1 #f) #())
                                10 20)))
         (not (prefab-key? '(prefab-malformed-auto (x #f))))
         (prefab-auto-contract?
          (lambda () (make-prefab-struct '(prefab-malformed-auto (x #f)) 42))))))
 (prefab-auto-check
  "scalar and compound defaults do not replace supplied automatic values"
  (lambda ()
    (andmap
     (lambda (name default)
       (define-values (st make-p p? p-ref p-set!)
         (make-struct-type name #f 1 1 default '() 'prefab #f '(0)))
       (define p (make-prefab-struct (list name 1 (list 1 default) #()) 42 'supplied))
       (and (p? p)
            (equal? (p-ref p 1) 'supplied)
            (equal? (p-ref (make-p 42) 1) default)
            (equal? (prefab-struct-key p) (prefab-struct-key (make-p 42)))))
     '(prefab-default-false prefab-default-zero prefab-default-one prefab-default-list prefab-default-vector)
     (list #f 0 1 '(0 marker) #(0 marker)))))
 (prefab-auto-check
  "different automatic defaults still identify different types"
  (lambda ()
    (define-values (zero make-zero zero? zero-ref zero-set!)
      (make-struct-type 'prefab-distinct-auto #f 1 1 0 '() 'prefab #f '(0)))
    (define-values (one make-one one? one-ref one-set!)
      (make-struct-type 'prefab-distinct-auto #f 1 1 1 '() 'prefab #f '(0)))
    (define p0 (make-prefab-struct '(prefab-distinct-auto 1 (1 0) #()) 42 99))
    (define p1 (make-prefab-struct '(prefab-distinct-auto 1 (1 1) #()) 42 99))
    (and (zero? p0) (one? p1) (not (zero? p1)) (not (one? p0)))))
 (prefab-auto-check
  "ordinary inferred prefab fields retain their values"
  (lambda ()
    (define-values (st make-p p? p-ref p-set!)
      (make-struct-type 'prefab-no-auto #f 2 0 #f '() 'prefab #f '(0 1)))
    (define p (make-prefab-struct 'prefab-no-auto 10 20))
    (and (p? p) (equal? (p-ref p 0) 10) (equal? (p-ref p 1) 20)))))
