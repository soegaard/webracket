#lang racket/base

;; Split compiler-owned startup functions at completed expression boundaries.
;; Private direct calls preserve eager execution; an invocation-local frame
;; carries only locals that are live across a stage boundary.
(provide split-startup-initializers)

(require racket/list racket/match racket/set
         "initializer-definite-assignment.rkt"
         (only-in "../private/wasm-utils.rkt" Undefined))

;; local-effects : datum? -> (values (set/c symbol?) (set/c symbol?))
;;   Find reads before a definite write and writes guaranteed on normal return.
(define (local-effects form)
  ;; sequence : list? -> (values (set/c symbol?) (set/c symbol?))
  ;;   Follow operand and instruction evaluation order.
  (define (sequence forms)
    (for/fold ([reads (seteq)] [writes (seteq)]) ([part (in-list forms)])
      (define-values (r w) (local-effects part))
      (values (set-union reads (set-subtract r writes)) (set-union writes w))))
  (match form
    [`(local.get ,name) (values (seteq name) (seteq))]
    [`(,(or 'local.set 'local.tee) ,name ,rhs)
     (define-values (reads writes) (local-effects rhs))
     (values reads (set-add writes name))]
    [`(if ,parts ...)
     (define instructions (filter (lambda (p) (not (and (pair? p) (eq? (car p) 'result)))) parts))
     (match instructions
       [(list condition `(then ,yes ...) `(else ,no ...))
        (define-values (cr cw) (local-effects condition))
        (define-values (yr yw) (sequence yes))
        (define-values (nr nw) (sequence no))
        (values (set-union cr (set-subtract (set-union yr nr) cw))
                (set-union cw (set-intersect yw nw)))]
       [(list condition `(then ,yes ...))
        (define-values (cr cw) (local-effects condition))
        (define-values (yr _yw) (sequence yes))
        (values (set-union cr (set-subtract yr cw)) cw)]
       [_ (error 'local-effects "unexpected generated if: ~s" form)])]
    [(? list?) (sequence form)]
    [_ (values (seteq) (seteq))]))

;; contains-op? : datum? (listof symbol?) -> boolean?
;;   Reject control transfers whose target could change when a body is outlined.
(define (contains-op? form names)
  (and (pair? form)
       (or (memq (car form) names)
           (for/or ([part (in-list form)]) (contains-op? part names)))))

;; local-names : datum? -> (set/c symbol?)
;;   Collect local reads and writes, including dead writes that must still execute.
(define (local-names form)
  (match form
    [`(local.get ,name) (seteq name)]
    [`(,(or 'local.set 'local.tee) ,name ,rhs) (set-add (local-names rhs) name)]
    [(? list?) (for/fold ([names (seteq)]) ([part (in-list form)])
                 (set-union names (local-names part)))]
    [_ (seteq)]))

;; frame-type? : datum? -> boolean?
;;   Accept only non-null GC values that fit the existing core Array type.
(define (frame-type? type)
  ;; Case-lambda arity tables are non-null GC arrays, so the existing Array
  ;; frame can carry them and read-slot restores their precise type.
  (and (member type '((ref eq) (ref $Free) (ref $Args) (ref $Array) (ref $I32Array)
                     (ref $Closure) (ref $Procedure) (ref $Values))) #t))

;; initializer-prologue? : datum? -> boolean?
;;   Leave logical invocation probes and arity validation in the public wrapper.
(define (initializer-prologue? form)
  (match form
    [`(global.set ,(or '$debug-current-procedure-name '$debug-current-procedure) ,_) #t]
    ['(call $debug-invoke-tick) #t]
    [`(if (i32.eqz (i32.eq (array.len (local.get $args)) (i32.const ,_)))
          (then (call $raise-arity-mismatch/proc ,_ (array.len (local.get $args))) (unreachable))) #t]
    [_ #f]))

;; split-startup-initializers : (listof datum?) (set/c symbol?)
;;   [#:max-expressions positive-integer?] [#:max-locals positive-integer?] -> (listof datum?)
;;   Outline eligible large functions; defaults: 4000 expressions and 128 locals.
(define (split-startup-initializers functions roots
                                    #:max-expressions [max-expressions 4000]
                                    #:max-locals [max-locals 128])
  (define reserved (list->mutable-seteq (map cadr functions)))
  (define void-functions
    (for/seteq ([function (in-list functions)]
                #:unless (ormap (lambda (p) (and (pair? p) (eq? (car p) 'result))) (cddr function)))
      (cadr function)))
  ;; statement? : datum? -> boolean?
  ;;   Require an empty operand stack at every outlined expression boundary.
  (define (statement? form)
    (match form
      [`(,(or 'local.set 'global.set 'struct.set 'array.set 'array.copy 'array.fill
              'drop 'nop 'unreachable 'throw 'throw_ref) ,_ ...) #t]
      [`(,(or 'block 'if) ,parts ...)
       (not (ormap (lambda (p) (and (pair? p) (memq (car p) '(result param)))) parts))]
      [`(call ,callee ,_ ...) (set-member? void-functions callee)]
      [_ #f]))
  ;; fresh : symbol? (set/c symbol?) -> symbol?
  ;;   Avoid collisions with original function or local names.
  (define (fresh base names)
    (let loop ([name base] [suffix 0])
      (if (set-member? names name)
          (loop (string->symbol (format "~a:~a" base suffix)) (add1 suffix))
          name)))
  ;; split : datum? -> (listof datum?)
  ;;   Keep unsupported shapes intact, without partially rewriting a function.
  (define (split function)
    (let/ec unchanged
      (define (keep) (unchanged (list function)))
      (match-define `(func ,name ,parts ...) function)
      (unless (set-member? roots name) (keep))
      (define-values (declarations instructions)
        (splitf-at parts (lambda (p) (and (pair? p) (memq (car p) '(export type param result local))))))
      (define locals (filter (lambda (d) (eq? (car d) 'local)) declarations))
      (define params (filter (lambda (d) (eq? (car d) 'param)) declarations))
      (define results (filter (lambda (d) (eq? (car d) 'result)) declarations))
      (define local-types (for/hasheq ([d (in-list locals)]) (values (cadr d) (caddr d))))
      (define parameter-names (list->seteq (map cadr params)))
      ;; Initializer parameters normally remain unchanged. A future lowering
      ;; that assigns one needs a different calling convention between stages.
      ;; writes-parameter? : datum? -> boolean?
      ;;   Decline functions that change their incoming arguments.
      (define (writes-parameter? form)
        (match form
          [`(,(or 'local.set 'local.tee) ,local ,rhs)
           (or (set-member? parameter-names local) (writes-parameter? rhs))]
          [(? list?) (ormap writes-parameter? form)]
          [_ #f]))
      (when (writes-parameter? instructions) (keep))
      (define costs (make-hasheq))
      ;; cost : datum? -> natural?
      ;;   Cache nested expression sizes so normalization remains linear.
      (define (cost form)
        (if (pair? form)
            (hash-ref! costs form (lambda () (add1 (for/sum ([p (in-list form)]) (cost p)))))
            0))
      (when (and (<= (cost instructions) max-expressions) (<= (length locals) max-locals)) (keep))
      (when (contains-op? instructions '(loop br br_if br_table br_on_null br_on_non_null br_on_cast
                                             br_on_cast_fail try try_table catch catch_ref catch_all
                                             catch_all_ref delegate rethrow))
        (keep))
      (define-values (prologue payload) (splitf-at instructions initializer-prologue?))
      ;; normalize : datum? -> (listof datum?)
      ;;   Peel only anonymous sequencing blocks and single-operand destinations.
      (define (normalize form)
        (cond
          [(and (<= (cost form) max-expressions)
                (<= (set-count (set-subtract (local-names form) parameter-names)) max-locals))
           (list form)]
          [else
           (match form
             [`(block (result ,_) ,body ...) (append-map normalize body)]
             [`(block ,body ...) #:when (andmap list? body) (append-map normalize body)]
             [`(,(and op (or 'local.set 'global.set)) ,target (block (result ,_) ,prefix ... ,tail))
              (append (append-map normalize prefix) (normalize `(,op ,target ,tail)))]
             [`(,(and op (or 'drop 'return)) (block (result ,_) ,prefix ... ,tail))
              (append (append-map normalize prefix) (normalize `(,op ,tail)))]
             [_ (list form)])]))
      (define statements (append-map normalize payload))
      (when (or (null? statements)
                (for/or ([statement (in-list (drop-right statements 1))])
                  (or (not (statement? statement))
                      (contains-op? statement '(return return_call return_call_ref return_call_indirect)))))
        (keep))
      (define batches '())
      (define batch '())
      (define batch-locals (seteq))
      (define batch-cost 0)
      ;; flush! : -> void?
      ;;   Finish an ordered stage without cutting through an expression.
      (define (flush!)
        (unless (null? batch)
          (set! batches (cons (reverse batch) batches)))
        (set! batch '())
        (set! batch-locals (seteq))
        (set! batch-cost 0))
      (for ([statement (in-list statements)])
        (define names (set-subtract (local-names statement) parameter-names))
        (when (and (pair? batch)
                   (or (> (+ batch-cost (cost statement)) max-expressions)
                       (> (set-count (set-union batch-locals names)) max-locals)))
          (flush!))
        (set! batch (cons statement batch))
        (set! batch-cost (+ batch-cost (cost statement)))
        (set! batch-locals (set-union batch-locals names)))
      (flush!)
      (set! batches (reverse batches))
      (when (< (length batches) 2) (keep))
      (define shared (seteq))
      (for/fold ([live (seteq)]) ([body (in-list (reverse batches))])
        (set! shared (set-union shared (set-subtract live parameter-names)))
        (define-values (reads writes) (local-effects body))
        (set-union reads (set-subtract live writes)))
      (unless (for/and ([local (in-set shared)])
                (frame-type? (hash-ref local-types local #f)))
        (keep))
      (define slots (for/hasheq ([local (in-list (sort (set->list shared) symbol<?))] [i (in-naturals)])
                      (values local i)))
      (define frame (fresh '$initializer-frame (set-union parameter-names (list->seteq (hash-keys local-types)))))
      ;; read-slot : symbol? -> datum?
      ;;   Recover the original local's type from invocation-private GC storage.
      (define (read-slot local)
        (define read `(array.get $Array (local.get ,frame) (i32.const ,(hash-ref slots local))))
        (define type (hash-ref local-types local))
        (if (equal? type '(ref eq)) read `(ref.cast ,type ,read)))
      ;; rewrite : datum? -> datum?
      ;;   Replace only live cross-stage locals, preserving operand evaluation order.
      (define (rewrite form)
        (match form
          [`(local.get ,local) #:when (hash-has-key? slots local) (read-slot local)]
          [`(,(and op (or 'local.set 'local.tee)) ,local ,rhs) #:when (hash-has-key? slots local)
           (define store `(array.set $Array (local.get ,frame) (i32.const ,(hash-ref slots local)) ,(rewrite rhs)))
           (if (eq? op 'local.set) store
               `(block (result ,(hash-ref local-types local)) ,store ,(read-slot local)))]
          [(? list?) (map rewrite form)]
          [_ form]))
      (define stage-names
        (for/list ([_ (in-list batches)] [i (in-naturals)])
          (define stage (fresh (string->symbol (format "$startup-stage:~a:~a" name i)) reserved))
          (set-add! reserved stage)
          stage))
      (define helpers
        (for/list ([body (in-list batches)] [stage (in-list stage-names)] [i (in-naturals)])
          (define used (local-names body))
          (define stage-params (filter (lambda (d) (set-member? used (cadr d))) params))
          (define stage-locals
            (filter (lambda (d) (and (set-member? used (cadr d)) (not (set-member? shared (cadr d))))) locals))
          (define eq-locals
            (for/seteq ([d (in-list stage-locals)] #:when (equal? (caddr d) '(ref eq))) (cadr d)))
          (define rewritten (map rewrite body))
          (define prefills
            (remove-redundant-initializer-prefills
             (for/list ([local (in-list (sort (set->list eq-locals) symbol<?))])
               `(local.set ,local ,(Undefined)))
             eq-locals rewritten))
          `(func ,stage
             ,@(if (set-empty? shared) '() `((param ,frame (ref $Array))))
             ,@stage-params ,@(if (= i (sub1 (length batches))) results '())
             ,@stage-locals ,@prefills ,@rewritten)))
      (define calls
        (for/list ([helper (in-list helpers)])
          `(call ,(cadr helper)
             ,@(for/list ([declaration (in-list (cddr helper))]
                          #:when (and (pair? declaration) (eq? (car declaration) 'param)))
                 `(local.get ,(cadr declaration))))))
      (cons
       `(func ,name
          ,@(filter (lambda (d) (not (eq? (car d) 'local))) declarations)
          ,@(if (set-empty? shared) '() `((local ,frame (ref $Array))))
          ,@prologue
          ,@(if (set-empty? shared) '()
                `((local.set ,frame (array.new $Array ,(Undefined) (i32.const ,(hash-count slots))))))
          ,@calls)
       helpers)))
  (append-map split functions))

(module+ test
  (require rackunit)
  (define sample
    '(func $initialize (export "initialize") (param $input (ref eq)) (result (ref eq))
       (local $saved (ref eq))
       (block (result (ref eq))
         (local.set $saved (local.get $input))
         (nop)
         (return (local.get $saved)))))
  (define roots (seteq '$initialize))
  (define (outline function)
    (split-startup-initializers (list function) roots #:max-expressions 2))
  (define split (outline sample))

  (test-case "small and unmarked functions stay byte-for-byte unchanged"
    (check-equal? (split-startup-initializers (list sample) roots) (list sample))
    (check-equal? (split-startup-initializers (list sample) (seteq) #:max-expressions 2) (list sample)))

  (test-case "private stages carry only live locals in an invocation-local frame"
    (check-equal? (length split) 4)
    (check-equal? (take (car split) 5) (take sample 5))
    (check-equal? (count (lambda (x) (and (pair? x) (eq? (car x) 'export)))
                        (append* (map cddr (cdr split)))) 0)
    (check-not-false (member '(local $initializer-frame (ref $Array)) (cddar split)))
    (check-not-false (member '(local.set $initializer-frame
                                       (array.new $Array (ref.i31 (i32.const 79)) (i32.const 1)))
                            (cddar split)))
    (check-false (ormap (lambda (f) (member '(local $saved (ref eq)) (cddr f))) split)))

  (test-case "scratch assigned afresh in each stage does not need a frame"
    (define scratch
      '(func $initialize (local $scratch (ref eq))
         (block (local.set $scratch (global.get $void)) (drop (local.get $scratch)))
         (block (local.set $scratch (global.get $void)) (drop (local.get $scratch)))))
    (define outlined (split-startup-initializers (list scratch) roots #:max-expressions 7))
    (check-equal? (length outlined) 3)
    (check-false (member '(local $initializer-frame (ref $Array)) (cddar outlined))))

  (test-case "local limit also splits a sequence below the expression limit"
    (define input
      '(func $initialize (local $a (ref eq)) (local $b (ref eq))
         (block (local.set $a (global.get $void)) (local.set $b (global.get $void)))))
    (check-equal? (length (split-startup-initializers (list input) roots #:max-locals 1)) 3))

  (test-case "unknown control transfers and scalar state keep the original function"
    (for ([barrier '((loop (nop)) (br 0) (try_table (nop)) (return (ref.i31 (i32.const 0))))])
      (define input `(func $initialize ,barrier ,@(make-list 4 '(nop))))
      (check-equal? (outline input) (list input)))
    (define scalar '(func $initialize (local $n i32) (local.set $n (i32.const 4))
                          (nop) (drop (local.get $n))))
    (check-equal? (outline scalar) (list scalar))
    (define changed-param '(func $initialize (param $p (ref eq))
                                 (local.set $p (global.get $void)) (drop (local.get $p))))
    (check-equal? (outline changed-param) (list changed-param)))

  (test-case "logical procedure probes remain once in the exported wrapper"
    (define prologue '((global.set $debug-current-procedure-name (global.get $void))
                       (call $debug-invoke-tick)))
    (define input `(func $initialize ,@prologue ,@(make-list 8 '(nop))))
    (define outlined (outline input))
    (check-equal? (take (cddar outlined) 2) prologue)
    (check-false (member '(call $debug-invoke-tick) (append* (map cddr (cdr outlined))))))

  (test-case "conditional writes are not mistaken for definite writes"
    (define-values (reads writes)
      (local-effects '((if (i32.const 1) (then (local.set $x (global.get $void))))
                       (drop (local.get $x)))))
    (check-equal? reads (seteq '$x))
    (check-equal? writes (seteq)))

  (test-case "a value carried on the Wasm operand stack prevents splitting"
    (define input '(func $initialize (result i32) (i32.const 5) (nop) (nop)))
    (check-equal? (outline input) (list input))))
