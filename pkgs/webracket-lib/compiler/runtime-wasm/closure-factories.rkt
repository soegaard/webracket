#lang racket/base

(require racket/list racket/match (only-in "../private/immediates.rkt" undefined-value))

(provide (struct-out closure-shape) inline-constructor for-each-factory-call)

;; A constructor initially carries operand expressions. Instantiating a factory
;; replaces them by the corresponding nested shapes (#f for unknown values).
(struct closure-shape (code layout fields) #:transparent)

;; inline-constructor : datum? hash? -> (or/c #f closure-shape?)
;;   Check the scalar entry, inline layout and ordinary fixed-arity metadata.
(define (inline-constructor d functions)
  (match d
    [`(struct.new ,layout (i32.const 0) (global.get ,_)
                  (struct.new $ProcedureInfo (ref.i31 (i32.const ,arity))
                              (global.get $the-racket-realm) (ref.func $invoke-closure))
                  (global.get $false) (ref.func ,code) ,caps ...)
     (define width (case layout [($Closure1) 1] [($Closure2) 2] [($Closure3) 3] [else #f]))
     (define signature (case arity [(2) '$UnaryClosureCode] [(6) '$TernaryClosureCode] [else #f]))
     (and width signature (= width (length caps))
          (match (hash-ref functions code #f)
            [`(func ,_ (type ,type) . ,_) (eq? type signature)]
            [_ #f])
          (closure-shape code layout caps))]
    [_ #f]))

;; factory : datum? hash? -> (or/c #f procedure?)
;;   Recognize a fresh return, including a named self-recursive procedure
;;   whose self references use $clos. Patched letrec slots are ineligible.
(define (factory f functions)
  (match f
    [`(func ,_ (param ,xs (ref eq)) ... (result (ref eq)) ,body ...)
     (define result
       (match body
         [`((return ,v)) v]
         [`((local ,t (ref eq)) (local.set ,t (ref.i31 (i32.const ,(== undefined-value))))
            (block (result (ref eq)) (local.set ,t (ref.i31 (i32.const ,(== undefined-value))))
                   (local.set ,t ,v) (return (local.get ,t)))) v]
         [_ #f]))
     (define shape (inline-constructor result functions))
     (and shape (<= (length xs) 3)
          (let ([indices (for/list ([cap (in-list (closure-shape-fields shape))])
                           (match cap [`(local.get ,id) (index-of xs id eq?)] [_ #f]))])
            (and (andmap number? indices)
                 (lambda (args)
                   (and (= (length args) (length xs))
                        (struct-copy closure-shape shape
                          [fields (for/list ([i (in-list indices)]) (list-ref args i))]))))))]
    [_ #f]))

;; shape-weight : (or/c #f closure-shape?) -> natural?
;;   Count repeated subtrees too, bounding structural hashing of shared captures.
(define (shape-weight shape)
  (if shape
      (add1 (for/sum ([s (in-list (closure-shape-fields shape))]) (shape-weight s)))
      0))

;; visit-loop : list? hash? hash? procedure? -> void?
;;   Check the entire loop for writes, including those after a candidate call.
(define (visit-loop loop env functions visit)
  (define calls '())
  (let/ec skip
    ;; inspect : datum? -> void?
    ;;   Collect direct ternary calls with a fresh final callback in source order.
    (define (inspect d)
      (match d
        [`(,(or 'local.set 'local.tee) ,id ,_) #:when (hash-ref env id #f) (skip (void))]
        [`(struct.set . ,_) (skip (void))]
        [`(,(or 'call 'return_call) ,target (ref.cast (ref $Closure) (local.get ,id))
                                    (local.get ,_) ,_ ,ctor)
         (define receiver (hash-ref env id #f))
         (when (and receiver (eq? target (closure-shape-code receiver))
                    (inline-constructor ctor functions))
           (set! calls (cons (cons d receiver) calls)))
         (for-each inspect d)]
        [(? pair?) (for-each inspect d)]
        [_ (void)]))
    (inspect loop)
    (for ([site (in-list (reverse calls))])
      (visit (car site) (cdr site)))))

;; for-each-factory-call : list? hash? procedure? -> void?
;;   Follow a straight-line prefix of factory calls into the first loop.
;;   Only the exact receiver local established on every entry is trusted.
(define (for-each-factory-call functions by-name visit)
  (define factories
    (for/hasheq ([(name f) (in-hash by-name)]
                 #:do [(define make (factory f by-name))] #:when make)
      (values name make)))
  (unless (hash-empty? factories)
    (for ([f (in-list functions)])
      (let/ec stop
        (define env (make-hasheq))
        ;; scan : datum? -> (or/c #f closure-shape?)
        ;;   Reject joins and calls with unknown effects before the loop.
        (define (scan d)
          (match d
            [`(block ,parts ...) (for/last ([part (in-list parts)]) (scan part))]
            [`(local.set ,x ,v) (define shape (scan v)) (hash-set! env x shape) #f]
            [`(local.get ,x) (hash-ref env x #f)]
            [`(call ,target ,args ...)
             (define make (hash-ref factories target #f))
             (unless make (stop (void)))
             (define shape (make (map scan args)))
             ;; Each child already passed this bound, so this traversal visits
             ;; at most 1 + 3 * 24 nodes even for exponentially shared trees.
             (when (> (shape-weight shape) 24) (stop (void)))
             shape]
            [`(loop . ,_)
             (when (for/or ([s (in-hash-values env)]) s)
               (visit-loop d env by-name (lambda (call receiver) (visit f call receiver))))
             (stop (void))]
            [`(,(or 'param 'result 'type 'local) . ,_) #f]
            [`(ref.i31 (i32.const ,_)) #f]
            [(? symbol?) #f]
            [_ (stop (void))]))
        (for-each scan (cddr f))))))

(module+ test
  (require rackunit)
  (define code '(func $run (type $TernaryClosureCode)))
  (define return-closure
    '(struct.new $Closure2 (i32.const 0) (global.get $false)
                 (struct.new $ProcedureInfo (ref.i31 (i32.const 6))
                             (global.get $the-racket-realm) (ref.func $invoke-closure))
                 (global.get $false) (ref.func $run) (local.get $b) (local.get $a)))
  (define make
    `(func $make (param $a (ref eq)) (param $b (ref eq)) (result (ref eq))
           (return ,return-closure)))
  (define first '(local.set $x (call $make (local.get $a) (local.get $b))))
  (define second '(local.set $y (call $make (local.get $x) (local.get $b))))
  (define call `(call $run (ref.cast (ref $Closure) (local.get $y))
                      (local.get $a) (local.get $b) ,return-closure))
  ;; receivers : list? list? -> list?
  ;;   Return only the shapes proven at a loop call.
  (define (receivers prefix suffix)
    (define fs (list code make `(func $main ,@prefix (loop $again ,call ,@suffix))))
    (define found '())
    (for-each-factory-call fs (for/hasheq ([f fs]) (values (cadr f) f))
                           (lambda (_f _call shape) (set! found (cons shape found))))
    found)
  (check-equal? (receivers (list first second) '())
                (list (closure-shape '$run '$Closure2
                                     (list #f (closure-shape '$run '$Closure2 '(#f #f))))))
  (check-equal? (receivers (list first second) '((local.tee $y (local.get $x)))) '())
  (check-equal? (receivers (list first second) '((struct.set $Closure2 $free0 $x $y))) '())
  (check-equal? (receivers (list first `(if (local.get $c) (then ,second))) '()) '())
  (check-false (inline-constructor return-closure
                                  (hasheq '$run '(func $run (type $UnaryClosureCode))))))
