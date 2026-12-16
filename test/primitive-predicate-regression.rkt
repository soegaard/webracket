#lang racket/base

(require rackunit
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" variable)
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  primitive? core-primitives define-ffi-primitive reset-ffi-primitives
                  current-internal-treelist-debug-shape?
                  current-internal-immutable-hash-debug-shape?
                  internal-treelist-debug-shape-symbol
                  internal-immutable-hash-debug-shape-symbol
                  internal-immutable-hamt-packed-bits-symbol
                  internal-immutable-hash-root-metadata-symbol))

;; check-name : symbol? boolean? -> void?
;;   Check the three representations used by compiler passes.
(define (check-name name expected)
  (define id (datum->syntax #f name))
  (check-eq? (primitive? name)          expected)
  (check-eq? (primitive? id)            expected)
  (check-eq? (primitive? (variable id)) expected))

(module+ test
  (test-case "primitive names use symbol identity through syntax and variables"
    (for ([name (in-list core-primitives)])
      (check-true (symbol? name))
      (check-name name #t))
    (check-name (string->uninterned-symbol "add1") #f)
    (for ([value (in-list (list #f 0 "add1" '(add1 1) #'(add1 1) #'#f '#(add1)))])
      (check-false (primitive? value))))

  (test-case "private debug names follow their own parameter on every lookup"
    (for* ([treelist? '(#f #t)] [hash? '(#f #t)])
      (parameterize ([current-internal-treelist-debug-shape? treelist?]
                     [current-internal-immutable-hash-debug-shape? hash?])
        (check-name internal-treelist-debug-shape-symbol treelist?)
        (check-name internal-immutable-hash-debug-shape-symbol hash?)
        (check-name internal-immutable-hamt-packed-bits-symbol hash?)
        (check-name internal-immutable-hash-root-metadata-symbol hash?)
        (check-name 'unregistered-debug-name #f))))

  (test-case "a foreign primitive is visible only while registered"
    (define name (gensym 'foreign))
    (check-name name #f)
    (dynamic-wind
      (lambda () (define-ffi-primitive name))
      (lambda () (check-name name #t))
      reset-ffi-primitives)
    (check-name name #f)
    (check-name 'add1 #t)))
