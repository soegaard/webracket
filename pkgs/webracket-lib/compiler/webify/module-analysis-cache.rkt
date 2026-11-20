#lang racket/base

(provide call-with-module-analysis-cache
         define/analysis-cache
         module-analysis-cache-ref!
         module-analysis-cache-ref2!)

;; Analysis belongs to one dynamic operation in one resolver environment.
;; Report keys use identity: slices and renamed reports may share a module name.
(struct analysis-cache (namespace resolver collections directory relative-directory tables))
(define current-analysis-cache (make-parameter #f))

;; analysis-cache-current? : analysis-cache? -> boolean?
;;   Check that cached metadata belongs to the current resolution environment.
(define (analysis-cache-current? cache)
  (and (eq? (analysis-cache-namespace cache) (current-namespace))
       (eq? (analysis-cache-resolver cache) (current-module-name-resolver))
       (equal? (analysis-cache-collections cache) (current-library-collection-paths))
       (equal? (analysis-cache-directory cache) (current-directory))
       (equal? (analysis-cache-relative-directory cache) (current-load-relative-directory))))

;; call-with-module-analysis-cache : (-> any) -> any
;;   Reuse analysis within an operation and release its caches when it finishes.
(define (call-with-module-analysis-cache thunk)
  (define cache (current-analysis-cache))
  (cond
    [(and cache (analysis-cache-current? cache)) (thunk)]
    [else
     (parameterize ([current-analysis-cache
                     (analysis-cache (current-namespace)
                                     (current-module-name-resolver)
                                     (current-library-collection-paths)
                                     (current-directory)
                                     (current-load-relative-directory)
                                     (make-hasheq))])
       (thunk))]))

;; define/analysis-cache : definition -> definition
;;   Give a procedure a shared analysis scope without changing its arguments.
(define-syntax-rule (define/analysis-cache (name . arguments) body ...)
  (define (name . arguments)
    (call-with-module-analysis-cache (lambda () body ...))))

;; module-analysis-cache-ref! : symbol? any/c (-> any/c) -> any/c
;;   Memoize an identity-keyed calculation inside the current analysis scope.
(define (module-analysis-cache-ref! kind key compute)
  (define cache (current-analysis-cache))
  (cond
    [cache
     (define table
       (hash-ref! (analysis-cache-tables cache) kind make-hasheq))
     (hash-ref! table key compute)]
    [else (compute)]))

;; module-analysis-cache-ref2! : symbol? any/c any/c (-> any/c) -> any/c
;;   Memoize a calculation for an owner and a second identity key.
(define (module-analysis-cache-ref2! kind owner key compute)
  (define table (module-analysis-cache-ref! kind owner make-hasheq))
  (hash-ref! table key compute))

(module+ test
  (require rackunit)
  (test-case "analysis caches distinguish identities and expire between operations"
    (define count 0)
    (define first (string->uninterned-symbol "same"))
    (define second (string->uninterned-symbol "same"))
    ;; compute : -> exact-positive-integer?
    ;;   Count uncached evaluations.
    (define (compute) (set! count (add1 count)) count)
    (call-with-module-analysis-cache
     (lambda ()
       (check-equal? (module-analysis-cache-ref! 'test first compute) 1)
       (check-equal? (module-analysis-cache-ref! 'test first compute) 1)
       (check-equal? (module-analysis-cache-ref! 'test second compute) 2)))
    (call-with-module-analysis-cache
     (lambda () (check-equal? (module-analysis-cache-ref! 'test first compute) 3))))
  (test-case "analysis caches respect nested namespaces and restore their parent"
    (define count 0)
    ;; compute : -> exact-positive-integer?
    ;;   Count evaluations in distinct namespace scopes.
    (define (compute) (set! count (add1 count)) count)
    (call-with-module-analysis-cache
     (lambda ()
       (check-equal? (module-analysis-cache-ref! 'test 'key compute) 1)
       (parameterize ([current-namespace (make-base-namespace)])
         (call-with-module-analysis-cache
          (lambda () (check-equal? (module-analysis-cache-ref! 'test 'key compute) 2))))
       (check-equal? (module-analysis-cache-ref! 'test 'key compute) 1))))
  (test-case "analysis caches respect changed module resolvers"
    (define count 0)
    (define resolver (current-module-name-resolver))
    ;; compute : -> exact-positive-integer?
    ;;   Count evaluations in distinct resolver scopes.
    (define (compute) (set! count (add1 count)) count)
    (call-with-module-analysis-cache
     (lambda ()
       (check-equal? (module-analysis-cache-ref! 'test 'key compute) 1)
       (parameterize ([current-module-name-resolver (lambda args (apply resolver args))])
         (call-with-module-analysis-cache
          (lambda () (check-equal? (module-analysis-cache-ref! 'test 'key compute) 2))))
       (check-equal? (module-analysis-cache-ref! 'test 'key compute) 1)))))
