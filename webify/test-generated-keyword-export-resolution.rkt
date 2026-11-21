#lang racket/base

(require rackunit "test-module-support.rkt")

(test-case "copied generated export names retain their exact provider bindings"
  (define report
    (webify-compile-module-report
     '(module keyword-provider racket/base
        (provide dispatch)
        (define (dispatch text #:left? [left? #t])
          (if left? text "")))))
  ;; Obtain the public procedure and optimized helper names from this host.
  ;; Separate report extraction/cache decoding can recreate their symbols.
  (define exports (webify-module-report-phase0-exports report))
  (check-true (> (length exports) 1))
  (for* ([ordered (in-list (list exports (reverse exports)))]
         [export (in-list exports)])
    (define imported (string->uninterned-symbol (symbol->string export)))
    (check-false (eq? imported export))
    (define linklet
      `(linklet (((,imported ,imported))) (answer)
         (define-values (answer) ,imported)))
    (define providers `((keyword-provider ,ordered)))
    (define expected `((,imported keyword-provider ,export)))
    (check-equal? (webify-resolve-module-linklet-imports linklet providers) expected)
    (check-equal?
     (webify-resolve-module-linklet-imports
      linklet providers #:dependencies `((,imported keyword-provider)))
     expected)
    (check-equal?
     (webify-resolve-module-linklet-imports
      linklet providers #:import-aliases `((,imported keyword-provider ,imported)))
     expected)))
