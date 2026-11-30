#lang racket
(provide probe)

(module state racket/base
  (provide next!)
  (define count 0)
  ;; next! : -> exact-positive-integer?
  ;;   Expose accidental sharing of an imported module's mutable state.
  (define (next!) (set! count (add1 count)) count))
(require (submod "." state))

;; probe : hash? -> hash?
;;   Exercise isolated state, shared identity, logs, failure, and child cleanup.
(define (probe job)
  (define index (hash-ref job 'index))
  (define barrier (hash-ref job 'barrier #f))
  (define count (hash-ref job 'count 1))
  (define call (next!))
  (when (hash-ref job 'child #f)
    (define-values (process out in err)
      (subprocess #f #f #f (find-system-path 'exec-file) "-e" "(sleep 300)"))
    (display-to-file (subprocess-pid process) (hash-ref job 'child) #:exists 'replace))
  (when (and barrier (< index count))
    (display-to-file "ready" (build-path barrier (number->string index)) #:exists 'replace)
    (let wait ()
      (unless (for/and ([i (in-range count)]) (file-exists? (build-path barrier (number->string i))))
        (sleep 0.01) (wait))))
  (case (hash-ref job 'mode 'ok)
    [(read) (file->bytes (hash-ref job 'forbidden))]
    [(fail) (error 'probe "intentional thread failure")]
    [(raise) (raise 'non-exception-failure)]
    [(exit) (exit 77)]
    [(die) (kill-thread (current-thread))]
    [(block) (sync never-evt)])
  (displayln index)
  (hasheq 'index index 'call call 'thread (current-thread) 'identity (hash-ref job 'identity)))
