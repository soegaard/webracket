#lang racket/base

(require racket/file
         rackunit
         "test-module-support.rkt"
         "module-eval-test-support.rkt")

;; grouped-import-specs : (listof webify-lowered-slice-spec?)
;;   Exercise three imports in one group, renamed and repeated imports, and empty groups.
(define grouped-import-specs
  (list
   (webify-lowered-slice-spec
    'a
    '(lambda (instance-variable-reference x1 y1 z1)
       (define x 10)
       (define y 20)
       (define z 30)
       (module-variable-define! x1 x 'constant)
       (module-variable-define! y1 y 'constant)
       (module-variable-define! z1 z 'constant))
    '() '() '(x y z))
   (webify-lowered-slice-spec
    'c
    '(lambda (instance-variable-reference w1)
       (define w 40)
       (module-variable-define! w1 w 'constant))
    '() '() '(w))
   (webify-lowered-slice-spec
    'b
    '(lambda (instance-variable-reference imported-x imported-y imported-z
                                         imported-w imported-x-again result1)
       (define result
         (list (module-variable-ref/no-check imported-x)
               (module-variable-ref/no-check imported-y)
               (module-variable-ref/no-check imported-z)
               (module-variable-ref/no-check imported-w)
               (module-variable-ref/no-check imported-x-again)))
       (module-variable-define! result1 result 'constant))
    '(() (renamed-x renamed-y renamed-z) () (renamed-w) (again-x) ())
    '(() ((renamed-x a x) (renamed-y a y) (renamed-z a z))
         () ((renamed-w c w)) ((again-x a x)) ())
    '(result))))

(test-case "lowered composer resolves multiple import groups in order"
  (define-values (combined _fragments _instances)
    (webify-compose-lowered-first-slices grouped-import-specs))
  (check-equal? (eval-module-datum combined 'result) '(10 20 30 40 10)))

(test-case "lowered composer accepts only empty import groups"
  (define-values (combined _fragments _instances)
    (webify-compose-lowered-first-slices
     (list
      (webify-lowered-slice-spec
       'a
       '(lambda (instance-variable-reference x1)
          (define x 42)
          (module-variable-define! x1 x 'constant))
       '(() ()) '(() ()) '(x)))))
  (check-equal? (eval-module-datum combined 'x) 42))

(test-case "lowered composer resolves grouped primitive imports"
  (define-values (combined _fragments _instances)
    (webify-compose-lowered-first-slices
     (list
      (webify-lowered-slice-spec
       'a
       '(lambda (instance-variable-reference imported-plus x1)
          (define x ((module-variable-ref/no-check imported-plus) 20 22))
          (module-variable-define! x1 x 'constant))
       '((plus)) '(((plus #%kernel +))) '(x)))))
  (check-equal? (eval-module-datum combined 'x) 42))

(test-case "lowered composer preserves uninitialized same-module import checks"
  (define-values (combined _fragments _instances)
    (webify-compose-lowered-first-slices
     (list
      (webify-lowered-slice-spec
       'a
       '(lambda (instance-variable-reference imported-x x1)
          (define x (module-variable-ref/no-check imported-x))
          (module-variable-define! x1 x 'constant))
       '((again)) '(((again a x))) '(x)))))
  ;; The self import resolves to the export cell, whose value is not ready yet.
  (check-exn #rx"module variable is not initialized"
             (lambda () (eval-module-datum combined 'x))))

(for ([sources (in-list '(#f
                         (bad-group)
                         (((x a)))
                         (((x a 7)))
                         ((x a x))))])
  (test-case (format "lowered composer rejects malformed grouped imports: ~s" sources)
    (check-exn
     (lambda (exn)
       (and (exn:fail:contract? exn)
            (regexp-match? #rx"slice import sources must be grouped triples of symbols"
                           (exn-message exn))))
     (lambda ()
       (webify-compose-lowered-first-slices
        (list
         (webify-lowered-slice-spec
          'a
          '(lambda (instance-variable-reference imported-x y1) (void))
          '((x)) sources '(y))))))))

(test-case "lowered composer grouped imports execute in WebAssembly"
  (define-values (combined _fragments _instances)
    (webify-compose-lowered-first-slices
     grouped-import-specs
     #:tail '((js-log (equal? result '(10 20 30 40 10))))))
  (define dir (make-temporary-file "webracket-lowered-import-groups-~a" 'directory))
  (define source-path (build-path dir "grouped-imports.rkt"))
  (dynamic-wind
    void
    (lambda ()
      (write-datum-program! source-path combined)
      (define-values (status output)
        (run-webracket
         (list "-r" "--no-stdlib" "--no-io-format-provider"
               "--dest" (path->string (build-path dir "out"))
               (path->string source-path))
         dir
         #:timeout-seconds 120
         #:memory-mb 1024))
      (check-equal? status 0 output)
      (check-regexp-match #rx"(?m:^true$)" output))
    (lambda () (delete-directory/files dir))))

(module+ main
  (void))
