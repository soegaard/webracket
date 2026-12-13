#lang racket/base

(require racket/match "wasm-utils.rkt"
         (only-in "immediates.rkt" fixnum-shift most-negative-fixnum most-positive-fixnum))
(provide lower-bounded-induction)

;; fixnum-literal : datum? -> (or/c exact-integer? #f)
;;   Decode only canonical tagged fixnums. Odd i31s include booleans and chars.
(define (fixnum-literal v)
  (match v
    [`(ref.i31 (i32.const ,(? exact-integer? tag)))
     (and (even? tag) (<= (imm most-negative-fixnum) tag (imm most-positive-fixnum))
          (arithmetic-shift tag (- fixnum-shift)))]
    [_ #f]))

;; lower-bounded-induction : datum? list? hash? procedure? -> (values list? datum?)
;;   In an already validated scalar loop, prove one unit-stride recurrence
;;   from a literal start to a literal limit. At the limit the body must exit
;;   before the increment. Other iterations may exit earlier. No range iteration
;;   or additional loop version is needed. Failure keeps the checked body.
(define (lower-bounded-induction body initial private fresh)
  (let/ec reject
    ;; decline : -> none/c
    ;;   Retain the checked counter without allocating an unused Wasm local.
    (define (decline) (reject '() body))
    (define candidates
      (for/list ([store (in-list initial)] #:when (fixnum-literal (caddr store))) store))
    (unless (= (length candidates) 1) (decline))
    (match-define (list 'local.set counter init) (car candidates))
    (define start (fixnum-literal init))
    (define limit #f)
    (define at-limit? #t)
    (define truth (make-hasheq))
    (define reads (make-hasheq))
    (define pending #f)
    (define forwarded '())
    (define updated? #f)
    (define replacements (make-hasheq))

    ;; forward! : datum? symbol? -> void?
    ;;   Follow a straight-line chain of private, single-use copies from the
    ;;   increment to its parameter store. Do the addition at that store.
    (define (forward! form dst)
      (when (or at-limit? updated?) (decline))
      (cond
        [(eq? dst counter)
         (set! updated? #t)
         (set! pending #f)
         (hash-set! replacements form 'update)]
        [else
         (unless (hash-has-key? private dst) (decline))
         (set! pending dst)
         (set! forwarded (cons dst forwarded))
         (hash-set! replacements form 'omit)]))

    ;; visit : datum? -> void?
    ;;   Track the path taken when the counter equals the limit. Propagate
    ;;   known booleans through copies, including the expansion of short-circuit or.
    (define (visit form)
      (match form
        [`(block ,forms ...) (for-each visit forms)]
        ['(result (ref eq)) (void)]
        [`(local.set ,dst ,rhs)
         (when (eq? dst pending) (decline))
         (match rhs
           [`(call $loop-fx-inc (local.get ,(== counter)))
            (when pending (decline))
            (forward! form dst)]
           [`(local.get ,(== pending)) #:when pending (forward! form dst)]
           [_
            (when (eq? dst counter) (decline))
            (when at-limit?
              (match rhs
                [`(call ,(and op (or '$loop-fx-eq '$loop-fx-ge '$loop-fx-lt))
                        (local.get ,(== counter)) ,bound)
                 (define n (fixnum-literal bound))
                 (unless (and n (<= start n) (not limit)) (decline))
                 (set! limit n)
                 (hash-set! truth dst (not (eq? op '$loop-fx-lt)))
                 (hash-set! replacements rhs 'test)]
                [`(local.get ,x)
                 (if (hash-has-key? truth x)
                     (hash-set! truth dst (hash-ref truth x))
                     (hash-remove! truth dst))]
                [_ (hash-remove! truth dst)]))])]
        [`(if ,_ ... (ref.eq (local.get ,v) (global.get $false)) (then ,a) (else ,b))
         (when pending (decline))
         (define reachable? at-limit?)
         (define value (and reachable? (hash-ref truth v decline)))
         (set! at-limit? (and reachable? (not value)))
         (visit a)
         (when pending (decline))
         (set! at-limit? (and reachable? value))
         (visit b)
         (when pending (decline))
         (set! at-limit? reachable?)]
        [`(return ,_) (when pending (decline))]
        [`(br ,_) (when (or pending at-limit?) (decline))]
        [_ (decline)]))

    ;; check-reads : datum? -> void?
    ;;   Require every forwarded temporary to be consumed only by its copy.
    (define (check-reads w)
      (when (pair? w)
        (match w
          [`(local.get ,x) (hash-update! reads x add1 0)]
          [_ (for-each check-reads w)])))

    (visit body)
    (unless (and updated? limit (not pending)) (decline))
    (check-reads body)
    (for ([x (in-list forwarded)])
      (unless (= (hash-ref reads x 0) 1) (decline)))

    (define index (fresh 'i32))
    ;; emit : datum? -> datum?
    ;;   Keep the counter untagged until a boxed use, typically its return.
    (define (emit w)
      (case (hash-ref replacements w #f)
        [(omit) '(nop)]
        [(update) `(local.set ,index (i32.add (local.get ,index) (i32.const 1)))]
        [(test)
         (define op (if (eq? (cadr w) '$loop-fx-lt) 'i32.lt_s 'i32.eq))
         `(select (result (ref eq)) ,(Imm #t) ,(Imm #f)
                  (,op (local.get ,index) (i32.const ,limit)))]
        [else
         (match w
           [`(local.get ,(== counter))
            `(ref.i31 (i32.shl (local.get ,index) (i32.const ,fixnum-shift)))]
           [(? pair?) (map emit w)]
           [_ w])]))
    (values `((local.set ,index (i32.const ,start))) (emit body))))
