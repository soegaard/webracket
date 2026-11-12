;;; Split the final program's bootstrap into ordered, zero-local helpers.
;;; Bounding each Wasm function reduces the browser's work on a single large
;;; body during startup, after the driver has combined the program fragments.
;;; For example, two global writes that exceed a batch budget become two
;;; helper calls. The second write can still read the first global.

#lang racket/base

(provide batch-program-bootstrap)

(require racket/list
         racket/match
         "../runtime-wasm/initializer-batches.rkt")

;; batch-program-bootstrap : list? [#:max-expressions positive-integer?] -> list?
;;   Bound the generated bootstrap helpers by folded instruction count.
;; Bootstrap forms are complete, stack-neutral instructions without function
;; locals. Batch the final program module after split-runtime ownership and
;; provider-fragment deduplication have been resolved at instruction granularity.
;; The optional limit defaults to 8000 folded expressions, as for application
;; initializers. An individual instruction is kept intact if it exceeds the limit.
(define (batch-program-bootstrap module #:max-expressions [max-expressions 8000])
  (match-define `(module ,forms ...) module)
  `(module
     ,@(append-map
        (lambda (form)
          (match form
            [`(func $entry-bootstrap ,body ...)
             (define batches
               (batch-top-level-initializers
                (for/list ([instruction (in-list body)])
                  (top-level-initializer instruction '()))
                #:max-forms max-expressions
                #:max-expressions max-expressions))
             (match batches
               [(list* _ _ _)
                (define names
                  (for/list ([_ (in-list batches)] [i (in-naturals)])
                    (string->symbol (format "$entry-bootstrap-chunk~a" i))))
                (cons `(func $entry-bootstrap
                             ,@(for/list ([name (in-list names)]) `(call ,name)))
                      (for/list ([batch (in-list batches)] [name (in-list names)])
                        `(func ,name ,@(map top-level-initializer-body batch))))]
               [_ (list form)])]
            [_ (list form)]))
        forms)))

(module+ test
  (require rackunit)

  (define initialize-global '(global.set $a (i32.const 1)))
  (define copy-global '(global.set $b (global.get $a)))
  (define fail '(throw $exn (global.get $b)))
  (define entry '(func $entry (export "entry") (call $entry-bootstrap)))
  (for ([body (in-list (list '()
                             (list initialize-global)
                             (list initialize-global copy-global)))])
    (define module `(module (func $entry-bootstrap ,@body) ,entry))
    (check-equal? (batch-program-bootstrap module #:max-expressions 4) module))
  (check-equal?
   (batch-program-bootstrap
    `(module (func $entry-bootstrap ,initialize-global ,copy-global ,fail (call $after))
             ,entry)
    #:max-expressions 3)
   `(module (func $entry-bootstrap
                  (call $entry-bootstrap-chunk0)
                  (call $entry-bootstrap-chunk1)
                  (call $entry-bootstrap-chunk2))
            (func $entry-bootstrap-chunk0 ,initialize-global)
            (func $entry-bootstrap-chunk1 ,copy-global)
            (func $entry-bootstrap-chunk2 ,fail (call $after))
            ,entry)))
