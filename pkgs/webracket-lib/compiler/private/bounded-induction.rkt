#lang racket/base

(require racket/match "wasm-utils.rkt"
         (only-in "immediates.rkt" fixnum-shift most-negative-fixnum most-positive-fixnum))
(provide lower-bounded-induction fixnum-literal)

;; fixnum-literal : datum? -> (or/c exact-integer? #f)
;;   Decode only canonical tagged fixnums. Odd i31s include booleans and chars.
(define (fixnum-literal v)
  (match v
    [`(ref.i31 (i32.const ,(? exact-integer? tag)))
     (and (even? tag) (<= (imm most-negative-fixnum) tag (imm most-positive-fixnum))
          (arithmetic-shift tag (- fixnum-shift)))]
    [_ #f]))

;; straight-operand? : datum? -> boolean?
;;   Ordinary calls can have effects, but their operands must not hide a
;;   local assignment, branch or exit. No accepted operation is moved.
(define (straight-operand? x)
  (match x
    [(list (or 'local.get 'global.get 'i32.const) _) #t]
    [`(ref.i31 ,v) (straight-operand? v)]
    [`(ref.cast (ref ,_) ,v) (straight-operand? v)]
    [`(block (result (ref eq)) ,v) (straight-operand? v)]
    [(list* 'call _ args) (andmap straight-operand? args)]
    [(list* 'array.new_fixed '$Args _ args) (andmap straight-operand? args)]
    [_ #f]))

;; lower-bounded-induction : datum? list? hash? procedure? [symbol?] -> (values list? datum?)
;;   Prove one unit-stride recurrence in a validated scalar loop or a
;;   single-test ordinary loop with an explicit back-edge label. Proceed
;;   from a literal start to a literal limit. At the limit the body must exit
;;   before the increment. Other iterations may exit earlier. No range iteration
;;   or additional loop version is needed. Failure keeps the checked body.
(define (lower-bounded-induction body initial private fresh [label #f])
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
    (define branched? #f)
    (define tested? #f)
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
         (when (and label (not (straight-operand? rhs))) (decline))
         (match rhs
           [`(call $+/2 (local.get ,(== counter)) ,(== (Imm 1)))
            #:when label
            (when pending (decline))
            (forward! form dst)]
           [`(call $loop-fx-inc (local.get ,(== counter)))
            (when pending (decline))
            (forward! form dst)]
           [`(local.get ,(== pending)) #:when pending (forward! form dst)]
           [_
            (when (eq? dst counter) (decline))
            (when at-limit?
              (match rhs
                [`(call ,(and op (or '$loop-fx-eq '$loop-fx-ge '$loop-fx-lt '$=/2 '$>=/2 '$</2))
                        (local.get ,(== counter)) ,bound)
                 (define n (fixnum-literal bound))
                 (unless (and n (<= start n) (not limit)) (decline))
                 (set! limit n)
                 (hash-set! truth dst (not (memq op '($loop-fx-lt $</2))))
                 (hash-set! replacements rhs 'test)]
                [`(local.get ,x)
                 (if (hash-has-key? truth x)
                     (hash-set! truth dst (hash-ref truth x))
                     (hash-remove! truth dst))]
                [_ (hash-remove! truth dst)]))])]
        [`(if ,results ... (ref.eq (local.get ,v) (global.get $false)) (then ,a) (else ,b))
         (when pending (decline))
         (when label
           (when (or tested? (pair? results)) (decline))
           (set! tested? #t))
         (define reachable? at-limit?)
         (define value (and reachable? (hash-ref truth v decline)))
         (set! at-limit? (and reachable? (not value)))
         (visit a)
         (when pending (decline))
         (set! at-limit? (and reachable? value))
         (visit b)
         (when pending (decline))
         (set! at-limit? reachable?)]
        [`(drop ,rhs)
         (unless (and label (not pending) (straight-operand? rhs)) (decline))]
        [`(return ,_) (when (or label pending) (decline))]
        [`(br ,target)
         (when (or pending at-limit?) (decline))
         (when label
           (unless (and (eq? label target) updated? (not branched?)) (decline))
           (set! branched? #t))]
        [_ (decline)]))

    ;; check-reads : datum? -> void?
    ;;   Require every forwarded temporary to be consumed only by its copy.
    (define (check-reads w)
      (when (pair? w)
        (match w
          [`(local.get ,x) (hash-update! reads x add1 0)]
          [_ (for-each check-reads w)])))

    (visit body)
    (unless (and updated? limit (not pending) (or (not label) branched?)) (decline))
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
         (define op (if (memq (cadr w) '($loop-fx-lt $</2)) 'i32.lt_s 'i32.eq))
         `(select (result (ref eq)) ,(Imm #t) ,(Imm #f)
                  (,op (local.get ,index) (i32.const ,limit)))]
        [else
         (match w
           [`(local.get ,(== counter))
            `(ref.i31 (i32.shl (local.get ,index) (i32.const ,fixnum-shift)))]
           [(? pair?) (map emit w)]
           [_ w])]))
    (values `((local.set ,index (i32.const ,start))) (emit body))))
