#lang racket/base

(provide runtime-resource-groups runtime-resource-names runtime-resource-arities
         runtime-resource-boolean-names runtime-resource-arity-checks
         runtime-resource-arguments runtime-resource-cases runtime-resource-module-cases
         runtime-resource-target-cases runtime-resource-single-refinements
         runtime-resource-imports runtime-resource-native-imports
         runtime-resource-library-definition runtime-resource-consumer-check
         runtime-resource-consumer-expected)

;; The public arities and Wasm entry-point types are independent expectations.
(define runtime-resource-groups
  `((random-generators
     (make-pseudo-random-generator 0 $Prim0)
     (pseudo-random-generator? 1 $Prim1)
     (random (0 1 2 3) $Prim03)
     (random-seed 1 $Prim1)
     (flrandom (0 1) $Prim01))
    (thread-state
     (make-thread-group (0 1) $Prim01)
     (thread-group? 1 $Prim1)
     (make-thread-cell (1 2) $Prim12)
     (thread-cell? 1 $Prim1)
     (thread-cell-ref 1 $Prim1)
     (thread-cell-set! 2 $Prim2))
    (custodians-and-guards
     (make-custodian (0 1) $Prim01)
     (custodian? 1 $Prim1)
     (custodian-shutdown-all 1 $Prim1)
     (custodian-shut-down? 1 $Prim1)
     (make-custodian-box 2 $Prim2)
     (custodian-box? 1 $Prim1)
     (custodian-box-value 1 $Prim1)
     (make-security-guard (3 4) $Prim34)
     (security-guard? 1 $Prim1))
    (logging
     (make-logger ,(arity-at-least 0) $Prim>=0)
     (logger? 1 $Prim1)
     (logger-name 1 $Prim1)
     (log-level? (2 3) $Prim23)
     (log-max-level (1 2) $Prim12)
     (log-message (3 4 5 6) $Prim>=3)
     (make-log-receiver ,(arity-at-least 2) $Prim>=2)
     (log-receiver? 1 $Prim1))))

(define runtime-resource-arities
  (for*/list ([group (in-list runtime-resource-groups)] [row (in-list (cdr group))])
    (cons (car row) (cadr row))))

(define runtime-resource-names (map car runtime-resource-arities))

(define runtime-resource-boolean-names
  '(pseudo-random-generator? thread-group? thread-cell? custodian? custodian-shut-down?
    custodian-box? security-guard? logger? log-level? log-receiver?))

(define runtime-resource-single-refinements
  '(random flrandom custodian-shutdown-all make-logger log-message))

(define runtime-resource-arity-checks
  (for/list ([entry (in-list runtime-resource-arities)])
    (define arity (cdr entry))
    (for/list ([count '(0 1 2 3 6)])
      (cond
        [(arity-at-least? arity) (>= count (arity-at-least-value arity))]
        [(list? arity) (and (memv count arity) #t)]
        [else (= count arity)]))))

;; runtime-resource-arguments : symbol? -> (listof list?)
;;   Sample each positional shape with portable values and contract violations.
(define (runtime-resource-arguments name)
  (case name
    [(make-pseudo-random-generator) '(())]
    [(pseudo-random-generator?) '(((make-pseudo-random-generator)) (#f))]
    [(random) '(() (1) ((make-pseudo-random-generator)) (-1 0)
                 (1 (make-pseudo-random-generator)) (10 11 (make-pseudo-random-generator))
                 (0) (0 0) (10 11 #f) (10 #f (make-pseudo-random-generator)))]
    [(random-seed) '((7) (-1) (#f))]
    [(flrandom) '(() ((make-pseudo-random-generator)) (42))]
    [(make-thread-group) '(() ((current-thread-group)) (#f))]
    [(thread-group?) '(((make-thread-group)) (#f))]
    [(make-thread-cell) '(('initial) (42 #t) (#f 'preserved))]
    [(thread-cell?) '(((make-thread-cell 11)) (11))]
    [(thread-cell-ref) '(((make-thread-cell 11)) (#f))]
    [(thread-cell-set!) '(((make-thread-cell 11) 22) (#f 22))]
    [(make-custodian) '(() ((current-custodian)) (#f))]
    [(custodian?) '(((make-custodian)) (#f))]
    [(custodian-shutdown-all) '(((make-custodian)) (#f))]
    [(custodian-shut-down?)
     '(((make-custodian)) ((let ([c (make-custodian)]) (custodian-shutdown-all c) c)))]
    [(make-custodian-box) '(((make-custodian) 'live) (#f 'value))]
    [(custodian-box?) '(((make-custodian-box (make-custodian) #f)) (#f))]
    [(custodian-box-value)
     '(((make-custodian-box (make-custodian) 'live))
       ((let* ([c (make-custodian)] [b (make-custodian-box c 'live)])
          (custodian-shutdown-all c)
          b))
       (#f))]
    [(make-security-guard)
     '(((current-security-guard) void void) ((current-security-guard) void void #f)
       ((current-security-guard) void void void)
       ((current-security-guard) (lambda (path) path) void)
       ((current-security-guard) void void (lambda () #f))
       (#f void void))]
    [(security-guard?) '(((make-security-guard (current-security-guard) void void)) (#f))]
    [(make-logger) '(() ('topic) ('topic #f) ('topic (make-logger) 'warning 'nested) (42))]
    [(logger?) '(((make-logger)) (#f))]
    [(logger-name) '(((make-logger 'topic)) ((make-logger)) (#f))]
    [(log-level?)
     '(((make-logger) 'info) ((make-logger) 'none 'topic) ((make-logger) 'invalid) (#f 'info))]
    [(log-max-level) '(((make-logger)) ((make-logger) 'topic) (#f) ((make-logger) 42))]
    [(log-message)
     '(((make-logger) 'info "note") ((make-logger) 'info "note" 'data)
       ((make-logger) 'info #f "note") ((make-logger) 'info #f "note" 'data)
       ((make-logger) 'info 'topic "note" 'data #f) ((make-logger) 'info "note" 'data #f)
       ((make-logger) 'info #f 42) ((make-logger) 'info 'topic)
       ((make-logger) 'info "note" 'data #f #f)
       ((make-logger) 'info "note" 'data #f #f #f) (#f 'info "note"))]
    [(make-log-receiver)
     '(((make-logger) 'info) ((make-logger) 'debug 'topic 'warning 'other)
       (#f 'info) ((make-logger) 42) ((make-logger) 'info 42))]
    [(log-receiver?) '(((make-log-receiver (make-logger) 'debug)) (#f))]
    [else (error 'runtime-resource-arguments "missing inputs for ~s" name)]))

(define runtime-resource-native-imports
  '((require (only-in racket/flonum [flrandom native-flrandom]))
    (define (flrandom [generator (current-pseudo-random-generator)])
      (native-flrandom generator))))

(define runtime-resource-imports
  '((require (only-in webracket/primitives flrandom)
             (only-in racket/flonum [flrandom native-flrandom]))))

(define runtime-resource-cases
  '((random-with-two-bounds-and-generator
     (random 10 11 (make-pseudo-random-generator))
     (returned 10))
    (first-class-random-with-two-bounds-and-generator
     (apply random (list 10 11 (make-pseudo-random-generator)))
     (returned 10))
    (random-explicit-generator-has-independent-state
     (let ([explicit (make-pseudo-random-generator)] [matching (make-pseudo-random-generator)]
           [scoped (make-pseudo-random-generator)] [untouched (make-pseudo-random-generator)])
       (parameterize ([current-pseudo-random-generator explicit]) (random-seed 104))
       (parameterize ([current-pseudo-random-generator matching]) (random-seed 104))
       (parameterize ([current-pseudo-random-generator scoped]) (random-seed 639))
       (parameterize ([current-pseudo-random-generator untouched]) (random-seed 639))
       (define n (parameterize ([current-pseudo-random-generator scoped]) (random -17 22 explicit)))
       (list (and (<= -17 n) (< n 22))
             (= n (random -17 22 matching))
             (= (random explicit) (random matching))
             (= (random scoped) (random untouched))))
     (returned (#t #t #t #t)))
    (random-rejects-invalid-third-argument
     (random 10 11 #f)
     contract)
    (flrandom-honors-explicit-generator
     (let ([explicit (make-pseudo-random-generator)] [matching (make-pseudo-random-generator)]
           [scoped (make-pseudo-random-generator)] [untouched (make-pseudo-random-generator)])
       (parameterize ([current-pseudo-random-generator explicit]) (random-seed 172))
       (parameterize ([current-pseudo-random-generator matching]) (random-seed 172))
       (parameterize ([current-pseudo-random-generator scoped]) (random-seed 820))
       (parameterize ([current-pseudo-random-generator untouched]) (random-seed 820))
       (define n (parameterize ([current-pseudo-random-generator scoped]) (flrandom explicit)))
       (list (and (flonum? n) (< 0.0 n 1.0))
             (= n (flrandom matching))
             (= (random explicit) (random matching))
             (= (random scoped) (random untouched))))
     (returned (#t #t #t #t)))
    (flrandom-rejects-non-generator
     (flrandom 42)
     contract)
    (first-class-thread-cell-with-default
     (thread-cell-ref (apply make-thread-cell '(initial)))
     (returned initial))
    (first-class-thread-cell-with-preserved-flag
     (thread-cell-ref (apply make-thread-cell '(initial #t)))
     (returned initial))
    (thread-cell-writes-are-visible-across-reads
     (let ([cell (make-thread-cell 'initial)])
       (list (thread-cell-ref cell)
             (void? (thread-cell-set! cell 'updated))
             (let ([result (thread-cell-ref cell)]) result)))
     (returned (initial #t updated)))
    (custodian-box-reflects-shutdown
     (let* ([c (make-custodian)] [b (make-custodian-box c 'live)])
       (list (custodian-box-value b)
             (custodian-shut-down? c)
             (void? (custodian-shutdown-all c))
             (custodian-shut-down? c)
             (custodian-box-value b)))
     (returned (live #f #t #t #f)))
    (guard-checks-link-procedure-arity
     (make-security-guard (current-security-guard) void void (lambda () #f))
     contract)
    (first-class-log-message
     (void? (apply log-message (list (make-logger) 'info "note")))
     (returned #t))
    (log-message-with-false-topic
     (void? (log-message (make-logger) 'info #f "note" 'data))
     (returned #t))
    (log-message-first-class-optional-shapes
     (let ([logger (make-logger)])
       (map (lambda (args) (void? (apply log-message logger 'info args)))
            '(("note") (#f "note") ("note" data) (#f "note" data) (topic "note" data #f))))
     (returned (#t #t #t #t #t)))
    (log-message-rejects-too-many-arguments
     (apply log-message (list (make-logger) 'info #f "note" 'data #f 'extra))
     arity)
    (log-message-validates-the-message-after-a-topic
     (log-message (make-logger) 'info #f 42 'data)
     contract)
    (log-message-validates-the-topic-in-the-six-argument-shape
     (log-message (make-logger) 'info "not-a-topic" "note" 'data #f)
     contract)))

(define runtime-resource-module-cases
  '((flrandom-imports-keep-distinct-arities
     (list (procedure-arity flrandom)
           (procedure-arity native-flrandom)
           (flonum? (flrandom))
           (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)])
             (native-flrandom)))
     (returned ((0 1) 1 #t arity)))
    (racket-flonum-wrapper-forwards-its-generator
     (let ([g0 (make-pseudo-random-generator)] [g1 (make-pseudo-random-generator)])
       (parameterize ([current-pseudo-random-generator g0]) (random-seed 123))
       (parameterize ([current-pseudo-random-generator g1]) (random-seed 123))
       (define draw (native-flrandom g0))
       (= draw (random g1)))
     (returned #t))
    (renamed-thread-cell-uses-core-dispatch
     (thread-cell-ref (apply renamed-resource-cell '(renamed)))
     (returned renamed))
    (same-name-thread-cell-keeps-its-multiple-values
     (let ([thread-cell-ref (lambda (x) (values x x))])
       (let ([result (thread-cell-ref 'local)]) result))
     arity)))

;; Racket 9.3.0.2 reports an invalid memory reference for this argument.
(define runtime-resource-target-cases
  '((custodian-status-checks-its-argument
     (custodian-shut-down? #f)
     contract)))

(define runtime-resource-library-definition
  '(define (runtime-resource-export)
     (define generator (make-pseudo-random-generator))
     (define matching (make-pseudo-random-generator))
     (define cell (apply make-thread-cell '(initial)))
     (define custodian (make-custodian))
     (define attached (make-custodian-box custodian 'live))
     (define logger (make-logger 'published))
     (parameterize ([current-pseudo-random-generator generator]) (random-seed 123))
     (parameterize ([current-pseudo-random-generator matching]) (random-seed 123))
     (define same-draw? (= (flrandom generator) (random matching)))
     (list (random 10 11 generator)
           same-draw?
           (thread-cell-ref cell)
           (void? (thread-cell-set! cell 'updated))
           (thread-cell-ref cell)
           (custodian-box-value attached)
           (void? (custodian-shutdown-all custodian))
           (custodian-box-value attached)
           (void? (apply log-message (list logger 'info #f "note" 'payload)))
           (logger-name logger))))

(define runtime-resource-consumer-check '(runtime-resource-export))
(define runtime-resource-consumer-expected '(10 #t initial #t updated live #t #f #t published))
