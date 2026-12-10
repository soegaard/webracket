#lang racket/base

(provide synchronization-groups synchronization-names synchronization-arities
         synchronization-boolean-names synchronization-arity-checks synchronization-arguments
         synchronization-variable-results synchronization-single-refinements
         synchronization-repros synchronization-cases synchronization-module-cases
         synchronization-target-cases synchronization-library-definition
         synchronization-consumer-check synchronization-consumer-expected)

;; Public arities and checked Wasm entry-point types are independent expectations.
(define synchronization-groups
  `((channels
     (make-channel 0 $Prim0)
     (channel? 1 $Prim1)
     (channel-put-evt? 1 $Prim1)
     (channel-put 2 $Prim2)
     (channel-get 1 $Prim1)
     (channel-try-get 1 $Prim1)
     (channel-put-evt 2 $Prim2))
    (semaphores
     (make-semaphore (0 1) $Prim01)
     (semaphore? 1 $Prim1)
     (semaphore-peek-evt? 1 $Prim1)
     (semaphore-post 1 $Prim1)
     (semaphore-try-wait? 1 $Prim1)
     (call-with-semaphore ,(arity-at-least 2) $Prim>=2)
     (semaphore-peek-evt 1 $Prim1))
    (events
     (evt? 1 $Prim1)
     (handle-evt? 1 $Prim1)
     (handle-evt 2 $Prim2)
     (sync ,(arity-at-least 0) $Prim>=0)
     (sync/timeout ,(arity-at-least 1) $Prim>=1))
    (will-executors
     (make-will-executor 0 $Prim0)
     (will-executor? 1 $Prim1)
     (will-register 3 $Prim3)
     (will-try-execute (1 2) $Prim12)
     (will-execute 1 $Prim1))))

(define synchronization-arities
  (for*/list ([group (in-list synchronization-groups)] [row (in-list (cdr group))])
    (cons (car row) (cadr row))))

(define synchronization-names (map car synchronization-arities))

(define synchronization-boolean-names
  '(channel? channel-put-evt? semaphore? semaphore-peek-evt? semaphore-try-wait?
    evt? handle-evt? will-executor?))

(define synchronization-variable-results
  '(call-with-semaphore sync sync/timeout will-try-execute will-execute))

(define synchronization-single-refinements
  '(channel-put channel-get channel-try-get channel-put-evt semaphore-post semaphore-try-wait?
    evt? handle-evt? will-register))

(define synchronization-arity-checks
  (for/list ([entry (in-list synchronization-arities)])
    (define arity (cdr entry))
    (for/list ([count '(0 1 2 3 6)])
      (cond
        [(arity-at-least? arity) (>= count (arity-at-least-value arity))]
        [(list? arity) (and (memv count arity) #t)]
        [else (= count arity)]))))

;; synchronization-arguments : symbol? -> (listof list?)
;;   Sample the common nonblocking paths and argument checks for both runtimes.
(define (synchronization-arguments name)
  (case name
    [(make-channel make-will-executor) '(())]
    [(channel?) '(((make-channel)) (#f))]
    [(channel-put-evt?) '(((channel-put-evt (make-channel) 'value)) ((make-channel)) (#f))]
    [(channel-put) '((#f 'value))]
    [(channel-get will-execute) '((#f))]
    [(channel-try-get) '(((make-channel)) (#f))]
    [(channel-put-evt) '(((make-channel) 'value) (#f 'value))]
    [(make-semaphore) '(() (0) (1) (-1) (#f))]
    [(semaphore?) '(((make-semaphore)) (#f))]
    [(semaphore-peek-evt?) '(((semaphore-peek-evt (make-semaphore))) ((make-semaphore)) (#f))]
    [(semaphore-post semaphore-peek-evt) '(((make-semaphore)) (#f))]
    [(semaphore-try-wait?) '(((make-semaphore 1)) ((make-semaphore)) (#f))]
    [(call-with-semaphore)
     '(((make-semaphore 1) (lambda () (values)))
       ((make-semaphore 1) (lambda (x y z) (values x y z)) #f 1 2 3)
       ((make-semaphore) (lambda () 'acquired) (lambda () 'unavailable))
       ((make-semaphore 1) #f)
       ((make-semaphore 1) void (lambda (x) x)))]
    [(evt?) '((always-evt) (never-evt) ((make-channel)) ((make-will-executor)) (#f))]
    [(handle-evt?) '(((handle-evt always-evt values)) (always-evt) (#f))]
    [(handle-evt) '((always-evt values) (#f values) (always-evt #f))]
    [(sync) '((always-evt) (never-evt always-evt) (#f) (always-evt 42))]
    [(sync/timeout)
     '((0) (0 never-evt) (0 (make-semaphore 1))
       ((lambda () (values 'x 'y))) ((lambda () 'timeout) (handle-evt always-evt (lambda (_) #f)))
       ((lambda (x) x) always-evt) (-1 always-evt) (0 always-evt 42))]
    [(will-executor?) '(((make-will-executor)) (#f))]
    [(will-register) '(((make-will-executor) (box 'value) (lambda (x) x))
                       (#f (box 'value) values)
                       ((make-will-executor) (box 'value) (lambda () 'wrong-arity)))]
    [(will-try-execute) '(((make-will-executor)) ((make-will-executor) 'empty) (#f))]
    [else (error 'synchronization-arguments "missing inputs for ~s" name)]))

;; late-invalid-event : datum? -> datum?
;;   Report both the contract outcome and whether the semaphore was consumed.
(define (late-invalid-event call)
  `(let ([semaphore (make-semaphore 1)])
     (define outcome
       (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
         ,call
         'returned))
     (list outcome (semaphore-try-wait? semaphore))))

(define synchronization-repros
  `((nested-handler-receives-ready-false
     (sync (handle-evt (handle-evt always-evt (lambda (_) #f))
                       (lambda (value) (list 'handled value))))
     (returned (handled #f)))
    (sync-validates-all-events-before-consuming
     ,(late-invalid-event '(sync semaphore 42))
     (returned (contract #t)))
    (timeout-validates-all-events-before-consuming
     ,(late-invalid-event '(sync/timeout 0 semaphore 42))
     (returned (contract #t)))
    (timeout-thunk-without-events-returns-all-values
     (call-with-values (lambda () (sync/timeout (lambda () (values 'a 'b)))) list)
     (returned (a b)))))

(define synchronization-cases
  (append
   synchronization-repros
   '((ready-false-skips-the-timeout-thunk
      (let ([timeouts 0])
        (define result
          (sync/timeout (lambda () (set! timeouts (add1 timeouts)) 'timeout)
                        (handle-evt always-evt (lambda (_) #f))))
        (list result timeouts))
      (returned (#f 0)))
     (unready-event-runs-timeout-thunk-once
      (let ([timeouts 0])
        (define result (sync/timeout (lambda () (set! timeouts (add1 timeouts)) 'timeout) never-evt))
        (list result timeouts))
      (returned (timeout 1)))
     (first-class-timeout-forwards-zero-values
      (apply sync/timeout (list (lambda () (values)) never-evt))
      (returned))
     (first-class-sync-forwards-multiple-values
      (apply sync (list (handle-evt always-evt (lambda (_) (values 1 2)))))
      (returned 1 2))
     (event-arity-minima
      (list (arity-at-least-value (procedure-arity sync))
            (arity-at-least-value (procedure-arity sync/timeout))
            (sync/timeout 0)
            (apply sync/timeout '(0)))
      (returned (0 1 #f #f)))
     (peek-preserves-the-semaphore-count
      (let* ([semaphore (make-semaphore 1)] [event (semaphore-peek-evt semaphore)])
        (list (eq? (sync/timeout 0 event) event)
              (eq? (sync/timeout 0 event) event)
              (semaphore-try-wait? semaphore)
              (semaphore-try-wait? semaphore)))
      (returned (#t #t #t #f)))
     (call-with-semaphore-releases-after-an-exception
      (let ([semaphore (make-semaphore 1)])
        (define observed
          (with-handlers ([exn:fail? (lambda (_) 'raised)])
            (call-with-semaphore semaphore (lambda () (error 'callback "failed")))))
        (list observed (semaphore-try-wait? semaphore)))
      (returned (raised #t)))
     (call-with-semaphore-forwards-rest-and-callback-values
      (let ([semaphore (make-semaphore 1)])
        (apply call-with-semaphore (list semaphore (lambda (x y) (values x y)) #f 'a 'b)))
      (returned a b))
     (call-with-semaphore-forwards-the-try-fail-thunk
      (call-with-semaphore (make-semaphore) (lambda () 'acquired) (lambda () (values 'no 'permit)))
      (returned no permit))
     (local-semaphore-predicate-keeps-its-ordinary-result
      (let ([semaphore-try-wait? (lambda (x) x)])
        (semaphore-try-wait? 'local))
      (returned local))
     (will-registration-and-empty-poll
      (let ([executor (make-will-executor)] [value (box 'keep)])
        (list (will-executor? executor)
              (evt? executor)
              (void? (will-register executor value values))
              (will-try-execute executor 'empty)
              (unbox value)))
      (returned (#t #t #t empty keep))))))

(define synchronization-module-cases
  '((renamed-sync-retains-the-timeout-thunk
     (apply renamed-sync-timeout (list (lambda () (values 'renamed 'timeout))))
     (returned renamed timeout))))

;; These cases exercise the immediate behavior of the single-threaded runtime.
(define synchronization-target-cases
  '((inactive-polls-return-immediately
     (list (sync) (apply sync '()) (sync never-evt) (sync/timeout 1 never-evt))
     (returned (#f #f #f #f)))
    (channel-reads-and-writes-the-pending-value
     (let ([channel (make-channel)])
       (list (void? (apply channel-put (list channel 'pending)))
             (apply channel-get (list channel))
             (channel-try-get channel)))
     (returned (#t pending #f)))
    (a-channel-event-delivers-a-pending-false
     (let* ([channel (make-channel)] [put (channel-put-evt channel #f)]
            [handled (handle-evt channel (lambda (value) (list 'received value)))])
       (list (eq? (sync/timeout 0 put) put)
             (sync/timeout 0 handled)
             (sync/timeout 0 handled)))
     (returned (#t (received #f) #f)))
    (inert-will-executor-polls-immediately
     (will-execute (make-will-executor))
     (returned #f))))

(define synchronization-library-definition
  `(define (synchronization-export)
     (list ,@(map cadr synchronization-repros))))

(define synchronization-consumer-check '(synchronization-export))
(define synchronization-consumer-expected (map (lambda (row) (cadr (caddr row))) synchronization-repros))
