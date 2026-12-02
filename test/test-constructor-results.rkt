;; Both repros use only bootstrap primitives.

;; observe : (-> any) -> any/c
;;   Distinguish constructor errors from successfully returned values.
(define (observe thunk)
  (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity)]
                  [exn:fail:contract? (lambda (e) 'contract)])
    (call-with-values thunk (lambda results (cons 'results results)))))

;; result : syntax -> syntax
;;   Observe one inline expression while leaving calls visible to the simplifier.
(define-syntax-rule (result label expression)
  (list 'label (observe (lambda () expression))))

;; with-trace : ((symbol? any/c -> any/c) -> any) -> list?
;;   Record operand and following effects in their original order.
(define (with-trace action)
  (define trace '())
  ;; mark : symbol? any/c -> any/c
  ;;   Record one effect and return the supplied value.
  (define (mark tag value)
    (set! trace (cons tag trace))
    value)
  (define outcome (observe (lambda () (action mark))))
  (list outcome (reverse trace)))

;; contract-from? : (-> any) string? -> boolean?
;;   Require a non-arity contract error naming the original constructor.
(define (contract-from? thunk prefix)
  (with-handlers ([exn:fail:contract:arity? (lambda (e) #f)]
                  [exn:fail:contract?
                   (lambda (e)
                     (define message (exn-message e))
                     (and (>= (string-length message) (string-length prefix))
                          (string=? (substring message 0 (string-length prefix)) prefix)))])
    (thunk)
    #f))

(displayln
 (list
  (list 'string-type (observe (lambda () (immutable? (string-copy 17)))))
  (list 'vector-size (observe (lambda () (immutable? (make-vector -1)))))
  (result vector-length-type (immutable? (make-vector 1.5)))
  (result bytes-range (immutable? (bytes 256)))
  (result bytes-type (immutable? (bytes #f)))
  (result bytes-size (immutable? (make-bytes -1)))
  (result bytes-fill (immutable? (make-bytes 1 256)))
  (result empty-bytes-fill (immutable? (make-bytes 0 256)))
  (result bytes-length-type (immutable? (make-bytes 1.5)))
  (result string-char (immutable? (string 17)))
  (result string-size (immutable? (make-string -1)))
  (result string-fill (immutable? (make-string 1 17)))
  (result empty-string-fill (immutable? (make-string 0 17)))
  (result string-length-type (immutable? (make-string 1.5)))
  (result vector-conversion (immutable? (vector->immutable-vector #f)))
  (result bytes-conversion (immutable? (bytes->immutable-bytes 17)))
  (result string-conversion (immutable? (string->immutable-string 17)))
  (result append-type (immutable? (string-append-immutable "ok" 17)))
  (result symbol-type (immutable? (symbol->immutable-string 17)))
  (result keyword-type (immutable? (keyword->immutable-string 17)))
  (result immutable-string-char (immutable-string? (string 17)))
  (result immutable-string-size (immutable-string? (make-string -1)))
  (result immutable-string-copy (immutable-string? (string-copy 17)))
  (result immutable-string-conversion (immutable-string? (string->immutable-string 17)))
  (result mutable-string-char (mutable-string? (string 17)))
  (result mutable-string-size (mutable-string? (make-string -1)))
  (result mutable-string-copy (mutable-string? (string-copy 17)))
  (result mutable-string-conversion (mutable-string? (string->immutable-string 17)))
  (result immutable-bytes-range (immutable-bytes? (bytes 256)))
  (result mutable-bytes-range (mutable-bytes? (bytes 256)))
  (result string-copy-arity (immutable? (string-copy)))
  (result zero-value-argument (immutable? (make-vector (values))))
  (result multiple-value-argument (immutable? (string-copy (values "a" "b"))))
  (result empty-vector (immutable? (make-vector 0)))
  (result small-vector (immutable? (make-vector 2 'a)))
  (result empty-bytes (immutable? (make-bytes 0)))
  (result small-bytes (immutable? (make-bytes 2 255)))
  (result empty-string (immutable? (make-string 0)))
  (result small-string (immutable? (make-string 2 #\x)))
  (result copy-valid (immutable? (string-copy "ok")))
  (result chars-valid (immutable? (string #\a #\b)))
  (result bytes-valid (immutable? (bytes 0 255)))
  (result vector-conversion-valid (immutable? (vector->immutable-vector (vector 1))))
  (result bytes-conversion-valid (immutable? (bytes->immutable-bytes (bytes 1))))
  (result string-conversion-valid (immutable? (string->immutable-string (string #\a))))
  (result append-valid (immutable? (string-append-immutable "a" "b")))
  (result symbol-valid (immutable? (symbol->immutable-string 'a)))
  (result keyword-valid (immutable? (keyword->immutable-string '#:a)))
  (result mutable-string-valid (mutable-string? (string-copy "a")))
  (result immutable-string-valid (immutable-string? (string->immutable-string (string #\a))))
  (result mutable-bytes-valid (mutable-bytes? (bytes 0 255)))
  (result immutable-bytes-valid (immutable-bytes? (bytes 0 255)))
  (result safe-box (immutable? (box 1)))
  (result safe-vector (immutable? (vector-immutable 1 2)))
  (list 'effects-bad-size
        (with-trace (lambda (mark)
                      (immutable? (make-vector (mark 'size -1) (mark 'fill 0)))
                      (mark 'after 'done))))
  (list 'effects-good
        (with-trace (lambda (mark)
                      (define answer (immutable? (make-string (mark 'size 2) (mark 'fill #\a))))
                      (mark 'after answer))))
  (list 'effects-argument-error
        (with-trace (lambda (mark)
                      (immutable? (make-vector (begin (mark 'size 0) (car #f)) (mark 'fill 0))))))
  (list 'effects-argument-values
        (with-trace (lambda (mark)
                      (immutable? (make-vector (begin (mark 'size 0) (values)) (mark 'fill 0))))))
  (list 'effects-copy
        (with-trace (lambda (mark)
                      (immutable? (string-copy (mark 'argument 17)))
                      (mark 'after 'done))))
  (result shadowed-copy
          (apply (lambda (string-copy) (immutable? (string-copy 17)))
                 (list (lambda (x) (vector-immutable x)))))
  (result shadowed-vector
          (apply (lambda (make-vector) (immutable? (make-vector -1)))
                 (list (lambda (x) (vector-immutable x)))))
  (list 'string-origin (contract-from? (lambda () (immutable? (string-copy 17))) "string-copy:"))
  (list 'vector-origin (contract-from? (lambda () (immutable? (make-vector -1))) "make-vector:"))))
