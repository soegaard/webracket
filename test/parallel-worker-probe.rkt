#lang racket
(provide probe)

;; probe : hash? -> hash?
;;   Exercise real worker overlap, transfer identity, failure, and child cleanup.
(define (probe job)
  (define index (hash-ref job 'index))
  (define barrier (hash-ref job 'barrier #f))
  (define count (hash-ref job 'count 1))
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
    [(fail) (error 'probe "intentional worker failure")]
    [(crash) (exit 77)]
    [(block) (sync never-evt)])
  (define value (hash-ref job 'identity))
  (unless (and (eq? (car value) (cadr value)) (not (symbol-interned? (car value)))
               (eq? (hash-ref (caddr value) (car value)) (car value)))
    (error 'probe "generated binding identity changed"))
  (hasheq 'module (hash-ref job 'module) 'index index))
