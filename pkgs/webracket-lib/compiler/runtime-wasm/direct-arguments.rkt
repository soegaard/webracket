#lang racket/base

(require racket/list racket/match)

(provide make-direct-entries register-direct-entry! specialize-direct-calls)

;; Keep the checked entry for exports and calls with unknown counts.
;; Exact direct calls and unary or binary closures can share a scalar body.
(struct entry (name arity prefix closure-type split))

;; make-direct-entries : -> hash?
;;   Index eligible lifted functions by identity so rewritten startup functions
;;   cannot accidentally be replaced with their pre-optimization bodies.
(define (make-direct-entries) (make-hasheq))

;; register-direct-entry! : hash? list? list? list? list? list? list? list? -> void?
;;   Save the two entry conventions for one fixed-arity lifted function.
;;   The prologue starts with the arity check, followed by local initializers.
(define (register-direct-entry! entries function header environment params locals probes prologue)
  (define name (string->symbol (format "~a.scalar" (cadr function))))
  (define arity (length params))
  ;; Known helpers use a different environment convention. Only ordinary
  ;; fixed-arity closure code may advertise a scalar calling convention.
  (define closure-type
    (and (member '(type $ClosureCode) header)
         (case arity
           [(1) '$UnaryClosureCode]
           [(2) '$BinaryClosureCode]
           [else #f])))
  ;; split : datum? (datum? -> datum?) -> (listof datum?)
  ;;   Share one body. Successful entries run the probes there, while a failed
  ;;   arity check runs them immediately before raising the original error.
  (define (split body rewrite)
    (match-define `(if ,mismatch (then ,failure ...)) (car prologue))
    (define adapter
      `(,@header
        (if ,mismatch (then ,@probes ,@failure))
        (return_call ,name
                     ,@(for/list ([env (in-list environment)]) `(local.get ,(cadr env)))
                     ,@(for/list ([i (in-range arity)])
                         `(array.get $Args (local.get $args) (i32.const ,i))))))
    ;; Formals already have the names used by the body. They move from locals
    ;; initialized by array.get to parameters, including unused operands.
    (define names (map cadr params))
    (define scalar-locals
      (filter (lambda (local) (not (memq (cadr local) names))) locals))
    (define scalar
      `(func ,name ,@(if closure-type `((type ,closure-type)) '())
             ,@environment ,@params (result (ref eq))
             ,@scalar-locals ,@probes ,@(rewrite (cdr prologue)) ,body))
    (list adapter scalar))
  (hash-set! entries function (entry name arity (length environment) closure-type split)))

;; packed-operands : datum? -> (or/c #f list?)
;;   Remove only the compiler's exact array constructor and its optional probe.
(define (packed-operands form)
  (match form
    [`(block (result (ref $Args)) (call $debug-allocation-tick (i32.const 5)) ,array)
     (packed-operands array)]
    [`(array.new_fixed $Args ,n ,args ...) #:when (equal? n (length args)) args]
    [_ #f]))

;; specialize-direct-calls : (listof datum?) hash? -> (listof datum?)
;;   Resolve forward and recursive calls after startup bypasses and outlining.
;;   Never change the callee, argument order or tail position of a fallback.
(define (specialize-direct-calls functions entries)
  (define targets
    (for/hasheq ([f (in-list functions)] #:when (hash-has-key? entries f))
      (values (cadr f) (hash-ref entries f))))
  (define used (make-hasheq))
  ;; rewrite : datum? -> datum?
  ;;   Rewrite nested operands first, retaining untouched subtrees by identity.
  (define (rewrite form)
    (cond
      [(not (pair? form)) form]
      [else
       (define a (rewrite (car form)))
       (define d (rewrite (cdr form)))
       (define original (if (and (eq? a (car form)) (eq? d (cdr form))) form (cons a d)))
       (cond
         [(eq? a 'struct.new)
          (match original
            [`(struct.new ,(and type (or '$Closure '$ArrayClosure '$Closure1 '$Closure2 '$Closure3))
                          ,hash ,name ,info ,debug (ref.func ,label) ,captures ...)
             (define target (hash-ref targets label #f))
             (cond
               [(and target (entry-closure-type target))
                (hash-set! used label #t)
                `(struct.new ,type ,hash ,name ,info ,debug
                             (ref.func ,(entry-name target)) ,@captures)]
               [else original])]
            [_ original])]
         [(and (memq a '(call return_call)) (pair? d) (hash-ref targets (car d) #f))
          => (lambda (target)
               (define operands (cdr d))
               (define prefix (entry-prefix target))
               (define args (and (= (length operands) (add1 prefix))
                                 (packed-operands (last operands))))
               (cond
                 [(and args (= (length args) (entry-arity target)))
                  (hash-set! used (car d) #t)
                  `(,a ,(entry-name target) ,@(take operands prefix) ,@args)]
                 [else original]))]
         [else original])]))
  ;; Decide which adapters to emit only after visiting all call sites.
  (define rewritten (map rewrite functions))
  (append*
   (for/list ([f (in-list functions)] [f* (in-list rewritten)])
     (cond
       [(hash-ref used (cadr f) #f)
        ((entry-split (hash-ref entries f)) (last f*) rewrite)]
       [else (list f*)]))))

(module+ test
  (require rackunit)

  (define entries (make-direct-entries))
  (define env '((param $env0 (ref eq))))
  (define header
    `(func $f (export "f") (type $KnownCode1) ,@env (param $args (ref $Args)) (result (ref eq))))
  (define probes '((call $debug-invoke-tick)))
  (define mismatch '(i32.eqz (i32.eq (array.len (local.get $args)) (i32.const 1))))
  (define failure '((call $raise-arity-mismatch/proc (global.get $dummy-closure)
                          (array.len (local.get $args))) (unreachable)))
  (define prologue `((if ,mismatch (then ,@failure))))
  (define locals '((local $x (ref eq))))
  (define load '(array.get $Args (local.get $args) (i32.const 0)))
  (define body '(return_call $cons (local.get $env0) (local.get $x)))
  (define f `(,@header ,@locals ,@probes ,@prologue (local.set $x ,load) ,body))
  (register-direct-entry! entries f header env '((param $x (ref eq))) locals probes prologue)

  (define fallback
    '(func $fallback
       (ref.func $f)
       (call $f (local.get $env) (array.new_fixed $Args 0))
       (call $f (local.get $env) (local.get $args))
       (return_call $f (local.get $env)
                    (block (result (ref $Args)) (call $effect) (array.new_fixed $Args 1 (call $arg))))))
  (define caller
    '(func $caller
       (return_call $f (call $env)
                    (block (result (ref $Args)) (call $debug-allocation-tick (i32.const 5))
                           (array.new_fixed $Args 1 (call $arg))))))
  (check-equal? (specialize-direct-calls (list f fallback) entries) (list f fallback))
  (test-case "only the code field of a surviving unary closure changes"
    (define clos '((param $clos (ref $Closure))))
    (define h
      `(func $g (export "g") (type $ClosureCode) ,@clos (param $args (ref $Args)) (result (ref eq))))
    (define g `(,@h ,@locals ,@prologue (local.set $x ,load) (return (local.get $x))))
    (register-direct-entry! entries g h clos '((param $x (ref eq))) locals '() prologue)
    (define make
      '(func $make (ref.func $g)
             (struct.new $Closure1 (i32.const 0) (global.get $false) (call $info)
                         (global.get $false) (ref.func $g) (local.get $capture))))
    (match-define (list factory adapter scalar)
      (specialize-direct-calls (list make g) entries))
    (check-equal? factory
                  '(func $make (ref.func $g)
                         (struct.new $Closure1 (i32.const 0) (global.get $false) (call $info)
                                     (global.get $false) (ref.func $g.scalar) (local.get $capture))))
    (check-equal? (last adapter) `(return_call $g.scalar (local.get $clos) ,load))
    (check-equal? (third scalar) '(type $UnaryClosureCode))
    (define replaced (append (drop-right g 1) '((return (global.get $false)))))
    (check-equal? (specialize-direct-calls (list make replaced) entries) (list make replaced)))
  (check-equal? (specialize-direct-calls (list caller fallback f) entries)
                `((func $caller (return_call $f.scalar (call $env) (call $arg)))
                  ,fallback
                  (,@header (if ,mismatch (then ,@probes ,@failure))
                            (return_call $f.scalar (local.get $env0) ,load))
                  (func $f.scalar ,@env (param $x (ref eq)) (result (ref eq)) ,@probes ,body)))
  ;; A startup pass replaced the body, invalidating the saved prologue.
  (define changed (append (drop-right f 1) '((return (local.get $x)))))
  (check-equal? (specialize-direct-calls (list caller changed) entries) (list caller changed)))
