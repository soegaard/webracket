;;; Drop synthetic undefined writes in module initializer prologues.
;;; Non-null Wasm locals need a proven write before each read. Finding that
;;; write in the body lets the compiler omit the redundant prologue store.
;;; For example, a body that sets $tmp and then reads it in the same block
;;; can omit its prefill. A read before the set still requires the prefill.

#lang racket/base

(provide remove-redundant-initializer-prefills)

(require racket/match
         racket/set)

;; remove-redundant-initializer-prefills : (listof datum?) (set/c symbol?) datum? -> (listof datum?)
;;   Remove synthetic local prefills when every read has another definite write.
(define (remove-redundant-initializer-prefills prefills synthetic-locals body)
  (define required-prefills (mutable-seteq))

  ;; synthetic-prefill-local : datum? -> (or/c symbol? #f)
  ;;   Identify a compiler-marked prefill in the prologue only.
  (define (synthetic-prefill-local form)
    (match form
      [(list 'local.set name _) (and (set-member? synthetic-locals name) name)]
      [_ #f]))

  ;; walk-forms : list? (set/c symbol?) boolean? -> (set/c symbol?)
  ;;   Follow the evaluation order of a sequence of folded instructions or operands.
  (define (walk-forms forms assigned learn-writes?)
    (for/fold ([assigned assigned]) ([form (in-list forms)])
      (walk form assigned learn-writes?)))

  ;; walk : datum? (set/c symbol?) boolean? -> (set/c symbol?)
  ;;   Record reads without a proof and return the assignments visible to later operands.
  (define (walk form assigned learn-writes?)
    (match form
      [(list 'local.get name)
       (when (and (set-member? synthetic-locals name) (not (set-member? assigned name)))
         (set-add! required-prefills name))
       assigned]
      [(list* (or 'local.set 'local.tee) name operands)
       (define after-operands (walk-forms operands assigned learn-writes?))
       (if (and learn-writes? (set-member? synthetic-locals name))
           (set-add after-operands name)
           after-operands)]
      [(list* (or 'block 'loop 'if 'then 'else) forms)
       ;; Wasm's non-defaultable local validation scopes assignments to the
       ;; control frame. Fence the whole folded if, including its condition.
       (walk-forms forms assigned learn-writes?)
       assigned]
      [(list* (or 'try 'try_table 'do 'catch 'catch_ref 'catch_all 'catch_all_ref) forms)
       ;; A handler can run before a write in its protected region completes.
       (walk-forms forms assigned #f)
       assigned]
      [(? pair?) (walk-forms form assigned learn-writes?)]
      [_ assigned]))

  (cond
    [(set-empty? synthetic-locals) prefills]
    [else
     (define assigned
       (for/fold ([assigned (seteq)]) ([prefill (in-list prefills)]
                                       #:unless (synthetic-prefill-local prefill))
         (walk prefill assigned #t)))
     (walk body assigned #t)
     (for/list ([prefill (in-list prefills)]
                #:do [(define name (synthetic-prefill-local prefill))]
                #:unless (and name (not (set-member? required-prefills name))))
       prefill)]))

(module+ test
  (require rackunit)

  (define prefill '(local.set $x (global.get $undefined)))
  (define candidates (seteq '$x))

  (check-equal?
   (remove-redundant-initializer-prefills
    (list prefill) candidates
    '(block (local.set $x (global.get $false)) (block (drop (local.get $x)))))
   '())
  (check-equal?
   (remove-redundant-initializer-prefills
    (list prefill) candidates
    '(block (local.set $x (local.get $x))))
   (list prefill))
  (check-equal?
   (remove-redundant-initializer-prefills
    (list prefill) candidates
    '(block (if (i32.const 0)
                (then (local.set $x (global.get $false)))
                (else (local.set $x (global.get $false))))
            (drop (local.get $x))))
   (list prefill))
  (check-equal?
   (remove-redundant-initializer-prefills
    (list prefill) candidates
    '(block (try (do (local.set $x (global.get $false)))
                 (catch_all (drop (local.get $x))))))
   (list prefill))
  (check-equal?
   (remove-redundant-initializer-prefills
    (list prefill '(local.set $y (local.get $x))) candidates
    '(block (local.set $x (global.get $false))))
   (list prefill '(local.set $y (local.get $x))))
  ;; An explicit body placeholder can justify removing its synthetic prefill.
  (check-equal?
   (remove-redundant-initializer-prefills
    (list prefill) candidates
    `(block ,prefill (drop (local.get $x))))
   '()))
