;; hash-set : hashtable? any/c any/c -> hashtable?
;;   Preserve the old table. Hoot 0.10 provides mutable hashtables.
(define (hash-set ht k v)
  (let ((result (hashtable-copy ht)))
    (hashtable-set! result k v)
    result))

;; hash-remove : hashtable? any/c -> hashtable?
;;   Only delete from a private copy.
(define (hash-remove ht k)
  (let ((result (hashtable-copy ht)))
    (hashtable-delete! result k)
    result))

;; hash-for-each : hashtable? procedure? -> void?
;;   Match the argument order of the Racket traversal.
(define (hash-for-each ht proc) (hashtable-for-each proc ht))

(define-syntax for/hasheq
  (syntax-rules (in-range)
    ((_ ((i (in-range n))) body)
     (let ((result (hasheq)))
       (for ((i (in-range n)))
         (let-values (((k v) body)) (hashtable-set! result k v)))
       result))))
