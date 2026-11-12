;;; Emit ordered batches of top-level definitions and expressions as private
;;; Wasm entry helpers. Smaller functions bound browser compilation work, and
;;; eligible boxed stores share one result temporary within each helper.
;;; For example, if the definition of b reads a, a's definition and boxed
;;; store still run first, even when a and b fall into different batches.

#lang racket

(provide (struct-out top-level-initializer)
         batch-top-level-initializers
         initializer-batch-function-forms
         entry-result-scratch)

(require "entry-support.rkt")

;; A complete generated top-level form and its private local bindings.
(struct top-level-initializer (body locals) #:transparent)

(define entry-result-scratch '$entry-result-scratch)

;; initializer-expression-count : datum? -> exact-nonnegative-integer?
;;   Count folded expressions as a cheap estimate of generated code size.
(define (initializer-expression-count form)
  (if (pair? form)
      (add1 (for/sum ([part (in-list form)])
              (initializer-expression-count part)))
      0))

;; batch-top-level-initializers : (listof top-level-initializer?)
;;   [#:max-forms positive-integer?] [#:max-locals positive-integer?]
;;   [#:max-expressions positive-integer?] -> (listof (listof top-level-initializer?))
;;   Group adjacent initializers without splitting or reordering any initializer.
;; Optional limits default to 128 forms, 256 locals and 8000 folded expressions.
;; A single initializer above a limit gets a batch of its own.
(define (batch-top-level-initializers initializers
                                      #:max-forms [max-forms 128]
                                      #:max-locals [max-locals 256]
                                      #:max-expressions [max-expressions 8000])
  (define batches '())
  (define batch '())
  (define form-count 0)
  (define local-count 0)
  (define expression-count 0)
  ;; flush! : -> void?
  ;;   Finish the current batch and reset its size counters.
  (define (flush!)
    (when (pair? batch)
      (set! batches (cons (reverse batch) batches)))
    (set! batch '())
    (set! form-count 0)
    (set! local-count 0)
    (set! expression-count 0))
  (for ([initializer (in-list initializers)])
    (define locals (length (top-level-initializer-locals initializer)))
    (define expressions
      (initializer-expression-count (top-level-initializer-body initializer)))
    (when (and (pair? batch)
               (or (>= form-count max-forms)
                   (> (+ local-count locals) max-locals)
                   (> (+ expression-count expressions) max-expressions)))
      (flush!))
    (set! batch (cons initializer batch))
    (set! form-count (add1 form-count))
    (set! local-count (+ local-count locals))
    (set! expression-count (+ expression-count expressions)))
  (flush!)
  (reverse batches))

;; mentions-name? : datum? symbol? -> boolean?
;;   Check whether a folded expression mentions the given name.
(define (mentions-name? form name)
  (or (eq? form name)
      (and (pair? form)
           (or (mentions-name? (car form) name)
               (mentions-name? (cdr form) name)))))

;; initializer-with-shared-result : datum? (set/c symbol?) -> (values (or/c symbol? #f) datum?)
;;   Share a definition's temporary when a direct write and its only read are siblings.
(define (initializer-with-shared-result body result-locals)
  (match body
    [`(block (local.set ,tmp ,rhs)
             (struct.set $Boxed $v (ref.cast (ref $Boxed) (global.get ,target)) ,value))
     #:when (and (set-member? result-locals tmp) (not (mentions-name? rhs tmp)))
     (define scratch-read `(local.get ,entry-result-scratch))
     (define value*
       (match value
         [`(local.get ,(== tmp)) scratch-read]
         [`(call $expect-one-value (local.get ,(== tmp))) `(call $expect-one-value ,scratch-read)]
         [_ #f]))
     (if value*
         (values tmp `(block (local.set ,entry-result-scratch ,rhs)
                             (struct.set $Boxed $v (ref.cast (ref $Boxed) (global.get ,target)) ,value*)))
         (values #f body))]
    [_ (values #f body)]))

;; initializer-batch-function-forms : (listof (listof top-level-initializer?))
;;   [#:result-locals (set/c symbol?)] -> (values (listof datum?) (listof datum?))
;;   Emit private, argument-free helpers and their ordered call sequence.
(define (initializer-batch-function-forms batches #:result-locals [result-locals (seteq)])
  (define names
    (for/list ([_ (in-list batches)] [i (in-naturals)])
      (string->symbol (format "$entry-initialize~a" i))))
  (values
   (for/list ([batch (in-list batches)] [name (in-list names)])
     (define scratch-declared? #f)
     (define-values (declarations prefills bodies)
       (for/lists (declarations prefills bodies) ([initializer (in-list batch)])
         (define locals (top-level-initializer-locals initializer))
         (define decls  (entry-local-declaration-forms locals))
         (define inits  (entry-local-initializer-forms locals))
         (define body   (top-level-initializer-body initializer))
         (define-values (tmp body*) (initializer-with-shared-result body result-locals))
         (define decl `(local ,tmp (ref eq)))
         (define init `(local.set ,tmp (global.get $undefined)))
         (cond
           [(and tmp (member decl decls) (member init inits))
            ;; Every shared use follows a write in its own block, so no prefill is needed.
            (define decls*
              (if scratch-declared?
                  (remove decl decls)
                  (for/list ([part (in-list decls)])
                    (if (equal? part decl)
                        `(local ,entry-result-scratch (ref eq))
                        part))))
            (set! scratch-declared? #t)
            (values decls* (remove init inits) body*)]
           [else (values decls inits body)])))
     `(func ,name ,@(append* declarations) ,@(append* prefills) ,@bodies))
   (for/list ([name (in-list names)]) `(call ,name))))

(module+ test
  (require rackunit)

  ;; sample : natural? natural? natural? -> top-level-initializer?
  ;;   Build distinct initializers with independently controlled size and locals.
  (define (sample id locals expressions)
    (top-level-initializer
     `(block ,@(make-list expressions `(call ,(string->symbol (format "$step~a" id)))))
     (for/list ([i (in-range locals)])
       (list (string->symbol (format "$local~a-~a" id i)) 'i32 '(i32.const 0)))))

  (define initializers (list (sample 0 1 1) (sample 1 2 2) (sample 2 1 1)))
  (check-equal? (batch-top-level-initializers '()) '())
  (check-equal? (batch-top-level-initializers initializers) (list initializers))
  (for ([batches (in-list
                  (list (batch-top-level-initializers initializers #:max-forms 2)
                        (batch-top-level-initializers initializers #:max-locals 3)
                        (batch-top-level-initializers initializers #:max-expressions 5)))])
    (check-equal? (map length batches) '(2 1))
    (check-equal? (append* batches) initializers))

  (define oversized (sample 1 300 9000))
  (define with-oversized (list (first initializers) oversized (last initializers)))
  (check-equal? (batch-top-level-initializers with-oversized)
                (map list with-oversized))

  (define-values (functions calls)
    (initializer-batch-function-forms
     (batch-top-level-initializers initializers #:max-forms 2)))
  (check-equal? calls '((call $entry-initialize0) (call $entry-initialize1)))
  (check-equal?
   (first functions)
   '(func $entry-initialize0
          (local $local0-0 i32) (local $local1-1 i32) (local $local1-0 i32)
          (local.set $local0-0 (i32.const 0))
          (local.set $local1-0 (i32.const 0))
          (local.set $local1-1 (i32.const 0))
          (block (call $step0))
          (block (call $step1) (call $step1))))
  (check-equal?
   (second functions)
   '(func $entry-initialize1
          (local $local2-0 i32)
          (local.set $local2-0 (i32.const 0))
          (block (call $step2)))))
