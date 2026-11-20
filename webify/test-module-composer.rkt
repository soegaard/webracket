#lang racket/base

(require racket/list
         racket/string
         racket/match
         racket/file
         racket/path
         rackunit
         "test-module-support.rkt"
         "module-eval-test-support.rkt")

(test-case "first-slice adapter composes sequential slices with reserved helpers"
  (define first-datum
    (first-slice->top-level-datum '(lambda (instance-variable-reference x1)
                                     (define x 10)
                                     (module-variable-define! x1 x 'consistent))
                                   '(x)))
  (define first-reserved
    (append '(x)
            (first-slice-top-level-helper-ids '(x))
            (hash-values (first-slice-top-level-export-value-ids '(x)))))
  (define second-datum
    (first-slice->top-level-datum '(lambda (instance-variable-reference y1)
                                     (define y 20)
                                     (module-variable-define! y1 y 'consistent))
                                   '(y)
                                   #:reserved first-reserved))
  (define combined
    `(begin
       ,@(begin-body first-datum)
       ,@(begin-body second-datum)
       (void)))
  (check-equal? (eval-module-datum combined '(list x y)) '(10 20))
  (check-false (check-duplicates (module-top-level-ids combined)))
  (define wat (wat-string (comp (datum->syntax #f combined))))
  (check-true (string-contains? wat "$module-variable-make"))
  (check-true (string-contains? wat "$module-variable-ref")))

(test-case "first-slice adapter composes explicit import cells"
  (define first-datum
    (first-slice->top-level-datum '(lambda (instance-variable-reference x1)
                                     (define x 10)
                                     (module-variable-define! x1 x 'consistent))
                                   '(x)))
  (define first-helper-ids
    (first-slice-top-level-helper-ids '(x)))
  (define first-export-cell-id
    (hash-ref (first-slice-top-level-export-cell-ids '(x)) 'x))
  (define second-datum
    (first-slice->top-level-datum/imports
     '(lambda (instance-variable-reference imported-x y1)
        (define effect
          (begin
            (module-variable-define!
             y1
             (module-variable-ref/no-check imported-x)
             'constant)
            (void)))
        (define y (module-variable-ref/no-check y1))
        (void))
     (list first-export-cell-id)
     '(y)
     #:reserved (append '(x) first-helper-ids
                        (hash-values (first-slice-top-level-export-value-ids '(x))))))
  (define combined
    `(begin
       ,@(begin-body first-datum)
       ,@(begin-body second-datum)
       (void)))
  (check-equal? (eval-module-datum combined '(list x y)) '(10 10))
  (check-false (check-duplicates (module-top-level-ids combined)))
  (define wat (wat-string (comp (datum->syntax #f combined))))
  (check-true (string-contains? wat "$module-variable-ref/no-check"))
  (check-true (string-contains? wat "$module-variable-define!")))

(test-case "linklet composer resolves same-module import cells"
  (define-values (combined _fragments _instances _exports-infos)
    (compose-linklet-first-slices
     (list
      (webify-linklet-slice-spec
       'a
       '(linklet (([again x])) (x)
          (define-values (x) (module-variable-ref/no-check again)))
       '(((again a x)))))
     #:tail '((void))))
  (check-not-false
   (member '(webify-linklet-proc$0 (#%variable-reference)
                                  webify-export-cell0$0 webify-export-cell0$0)
           (begin-body combined))))

(test-case "linklet composer wraps primitive imports as constant cells"
  (define-values (combined _fragments _instances _exports-infos)
    (compose-linklet-first-slices
     (list
      (webify-linklet-slice-spec
       'uses-cons
       '(linklet (((kons cons))) (x)
          (define-values (x) (kons 1 null)))
       '(((kons #%kernel cons)))))
     #:tail '((void))))
  (check-equal? (eval-module-datum combined 'x) '(1))
  (check-not-false
   (member '(webify-linklet-proc$0
             (#%variable-reference)
             (let ([cell (module-variable-make 'cons)])
               (module-variable-define! cell cons 'constant)
               cell)
             webify-export-cell0$0)
           (begin-body combined))))

(test-case "linklet composer adapts compiled directory-list.N primitive imports"
  (for* ([import-name (in-list '(directory-list.1 directory-list.12))]
         [export-name (in-list '(directory-list directory-list.1))])
    (define-values (combined _fragments _instances _exports-infos)
      (compose-linklet-first-slices
       (list
        (webify-linklet-slice-spec
         'uses-directory-list
         `(linklet (((,import-name directory-list))) (x)
            (define-values (x) ,import-name))
         `(((,import-name #%kernel ,export-name)))))
       #:tail '((void))))
    (check-true
     (eval-module-datum
      combined
      '(eq? x webracket-directory-list-build-first)
      #:before '((define webracket-directory-list-build-first
                   (lambda args 'directory-list-adapter)))))))

(test-case "linklet composer can override primitive import cells"
  (define-values (combined _fragments _instances _exports-infos)
    (parameterize ([current-composer-primitive-import-cell-overrides
                    (hasheq 'read 'webify-expander-read-export-cell$webify-expander-read)])
      (compose-linklet-first-slices
       (list
        (webify-linklet-slice-spec
         'uses-read
         '(linklet (((r read))) (x)
            (define-values (x) r))
         '(((r #%kernel read)))))
       #:tail '((void)))))
  (check-true
   (eval-module-datum
    combined
    '(eq? x test-read)
    #:before '((define test-read (lambda () 'provided-reader))
               (define webify-expander-read-export-cell$webify-expander-read
                 (module-variable-make 'read))
               (module-variable-define!
                webify-expander-read-export-cell$webify-expander-read
                test-read
                'constant)))))

(test-case "module composer splices adapted fragments"
  (define-values (first-datum first-instance)
    (first-slice->module-instance-datum
     'a
     '(lambda (instance-variable-reference x1)
        (define x 10)
        (module-variable-define! x1 x 'consistent))
     '(x)))
  (define-values (second-datum second-instance)
    (first-slice->module-instance-datum
     'b
     '(lambda (instance-variable-reference y1)
        (define y 20)
        (module-variable-define! y1 y 'consistent))
     '(y)
     #:reserved (webify-module-instance-reserved-ids first-instance)))
  (define combined
    (webify-compose-module-fragments
     (list (webify-module-fragment first-datum first-instance)
           (webify-module-fragment second-datum second-instance))))
  (check-equal? (eval-module-datum combined '(list x y)) '(10 20))
  (check-false (check-duplicates (module-top-level-ids combined)))
  (check-true (string-contains? (wat-string (comp (datum->syntax #f combined)))
                                "$module-variable-ref"))
  (check-true (string-contains?
               (wat-string
                (comp (webify-compose-module-fragments-syntax
                       (list (webify-module-fragment first-datum first-instance)
                             (webify-module-fragment second-datum second-instance)))))
               "$module-variable-ref")))

(test-case "module composer adapts lowered slices and resolves prior-instance imports"
  (define-values (combined fragments instances)
    (webify-compose-lowered-first-slices
     (list
      (webify-lowered-slice-spec
       'a
       '(lambda (instance-variable-reference x1)
          (define x 10)
          (module-variable-define! x1 x 'consistent))
       '()
       '()
       '(x))
      (webify-lowered-slice-spec
       'b
       '(lambda (instance-variable-reference imported-x y1)
          (define effect
            (begin
              (module-variable-define!
               y1
               (module-variable-ref/no-check imported-x)
               'constant)
              (void)))
          (define y (module-variable-ref/no-check y1))
          (void))
       '((x))
       '(((x a x)))
       '(y)))))
  (check-equal? (eval-module-datum combined '(list x y)) '(10 10))
  (check-false (check-duplicates (module-top-level-ids combined)))
  (check-equal? (length fragments) 2)
  (check-equal? (sort (hash-keys instances) symbol<?) '(a b))
  (check-equal? (webify-module-instance-export-cell-id (hash-ref instances 'b) 'y)
                'webify-export-cell0$1)
  (define wat (wat-string (comp (datum->syntax #f combined))))
  (check-true (string-contains? wat "$module-variable-ref/no-check"))
  (check-true (string-contains? wat "$module-variable-define!")))

(test-case "module composer adapts linklet slices and resolves prior-instance imports"
  (define-values (combined fragments instances exports-infos)
    (compose-linklet-first-slices
     (list
      (webify-linklet-slice-spec
       'a
       '(linklet () (x)
          (define-values (x) 10))
       '())
      (webify-linklet-slice-spec
       'b
       '(linklet (([x ext-x])) (y)
          (define-values (y) x))
       '(((x a x)))))))
  (check-equal? (eval-module-datum combined '(list x y)) '(10 10))
  (check-false (check-duplicates (module-top-level-ids combined)))
  (check-equal? (length fragments) 2)
  (check-equal? (sort (hash-keys instances) symbol<?) '(a b))
  (check-true (known-constant? (hash-ref (hash-ref exports-infos 'b) 'y)))
  (define wat (wat-string (comp (datum->syntax #f combined))))
  (check-true (string-contains? wat "$module-variable-ref/no-check"))
  (check-true (string-contains? wat "$module-variable-define!")))

(test-case "module composer rejects unknown import source instances"
  (check-exn
   #rx"import source references an unknown instance"
   (lambda ()
     (webify-compose-lowered-first-slices
      (list
       (webify-lowered-slice-spec
        'b
        '(lambda (instance-variable-reference imported-x y1)
           (void))
        '((x))
        '(((x missing x)))
        '(y)))))))

(test-case "module composer rejects duplicate instance names"
  (check-exn
   #rx"duplicate module instance names are not supported"
   (lambda ()
     (webify-compose-lowered-first-slices
      (list
       (webify-lowered-slice-spec
        'a
        '(lambda (instance-variable-reference x1)
           (void))
        '()
        '()
        '(x))
       (webify-lowered-slice-spec
        'a
        '(lambda (instance-variable-reference y1)
           (void))
        '()
        '()
        '(y)))))))

(test-case "module composer rejects import sources on import-free slices"
  (check-exn
   #rx"import-free slices cannot have import sources"
   (lambda ()
     (webify-compose-lowered-first-slices
      (list
       (webify-lowered-slice-spec
        'a
        '(lambda (instance-variable-reference x1)
           (void))
        '()
        '(((x a x)))
        '(x)))))))

(test-case "module composer rejects import sources on import-free linklets"
  (check-exn
   #rx"import-free linklets cannot have import sources"
   (lambda ()
     (compose-linklet-first-slices
      (list
       (webify-linklet-slice-spec
        'a
        '(linklet () (x)
           (define-values (x) 1))
        '(((x a x)))))))))

(test-case "module composer rejects linklet import source group mismatches"
  (check-exn
   #rx"import source group count does not match linklet imports"
   (lambda ()
     (compose-linklet-first-slices
      (list
       (webify-linklet-slice-spec
        'a
        '(linklet () (x)
           (define-values (x) 1))
        '())
       (webify-linklet-slice-spec
        'b
        '(linklet (([x ext-x])) (y)
           (define-values (y) x))
        '()))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "first-slice adapter imported composition runs and exposes final export value"
    (define source-dir (make-temporary-file "webracket-first-slice-import-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-first-slice-import-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "first-slice-import-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (first-stx first-exports _first-exports-info)
          (run-first-slice-top-level '(linklet () (x)
                                        (define-values (x) 10))))
        (define first-helper-ids
          (first-slice-top-level-helper-ids first-exports))
        (define first-export-cell-id
          (hash-ref (first-slice-top-level-export-cell-ids first-exports) 'x))
        (define import-args
          (first-slice-import-cell-args '((x))
                                        (list (hasheq 'x first-export-cell-id))))
        (define-values (second-stx _importss _exports _exports-info)
          (run-first-slice-top-level/imports
           '(linklet (([x ext-x])) (y)
              (define-values (y) x))
           import-args
           #:reserved (append first-exports first-helper-ids
                        (hash-values (first-slice-top-level-export-value-ids first-exports)))))
        (define combined
          (webify-compose-module-fragments
           (list
            (webify-module-fragment
             (syntax->datum first-stx)
             (make-webify-module-instance 'a first-exports))
            (webify-module-fragment
             (syntax->datum second-stx)
             (make-webify-module-instance
              'b
              '(y)
              #:reserved (append first-exports first-helper-ids
                        (hash-values (first-slice-top-level-export-value-ids first-exports))))))
           #:tail '((js-log y))))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-equal? status 0 output)
        (check-regexp-match #rx"(?m:^10$)" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer output runs and exposes imported export value"
    (define source-dir (make-temporary-file "webracket-linklet-composer-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-linklet-composer-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "linklet-composer-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'a
             '(linklet () (x)
                (define-values (x) 10))
             '())
            (webify-linklet-slice-spec
             'b
             '(linklet (([x ext-x])) (y)
                (define-values (y) x))
             '(((x a x)))))
           #:tail '((js-log y))))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-equal? status 0 output)
        (check-regexp-match #rx"(?m:^10$)" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer output runs imported export mutation"
    (define source-dir (make-temporary-file "webracket-linklet-composer-mutate-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-linklet-composer-mutate-dest-~a" 'directory))
    (define source-path (build-path source-dir "linklet-composer-mutate.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'a
             '(linklet () (x)
                (define-values (x) 10))
             '())
            (webify-linklet-slice-spec
             'b
             '(linklet (([x ext-x])) (y)
                (set! x (+ x 1))
                (define-values (y) x))
             '(((x a x)))))
           #:tail '((js-log y))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$module-variable-set!"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-equal? status 0 output)
        (check-regexp-match #rx"(?m:^11$)" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer output runs preserved struct primitives"
    (define source-dir (make-temporary-file "webracket-struct-composer-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-struct-composer-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "struct-composer-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'struct-demo
             '(linklet () (out)
                (define-values (struct:posn make-posn posn? posn-ref posn-set!)
                  (make-struct-type 'posn #f 2 0 #f))
                (define-values (posn-x)
                  (make-struct-field-accessor posn-ref 0 'x))
                (define-values (posn-y)
                  (make-struct-field-accessor posn-ref 1 'y))
                (define-values (set-posn-y!)
                  (make-struct-field-mutator posn-set! 1 'y))
                (define-values (p)
                  (make-posn 10 20))
                (define-values (effect)
                  (begin
                    (set-posn-y! p 30)
                    (void)))
                (define-values (out)
                  (posn-y p)))
             '()))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$make-struct-type"))
        (check-true (string-contains? wat "$make-struct-field-accessor"))
        (check-true (string-contains? wat "$make-struct-field-mutator"))
        (check-false (string-contains? wat "make-record-type-descriptor"))
        (check-true (string-contains? wat "unsafe-struct*"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-equal? status 0 output)
        (check-regexp-match #rx"(?m:^30$)" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer carries struct exports across slices"
    (define source-dir (make-temporary-file "webracket-struct-import-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-struct-import-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "struct-import-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'struct-provider
             '(linklet () (make-posn posn-y set-posn-y!)
                (define-values (struct:posn make-posn posn? posn-ref posn-set!)
                  (make-struct-type 'posn #f 2 0 #f))
                (define-values (posn-y)
                  (make-struct-field-accessor posn-ref 1 'y))
                (define-values (set-posn-y!)
                  (make-struct-field-mutator posn-set! 1 'y)))
             '())
            (webify-linklet-slice-spec
             'struct-user
             '(linklet (([make-posn make-posn]
                         [posn-y posn-y]
                         [set-posn-y! set-posn-y!])) (out)
                (define-values (p)
                  (make-posn 10 20))
                (define-values (effect)
                  (begin
                    (set-posn-y! p 30)
                    (void)))
                (define-values (out)
                  (posn-y p)))
             '((make-posn struct-provider make-posn)
               (posn-y struct-provider posn-y)
               (set-posn-y! struct-provider set-posn-y!))))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$make-struct-type"))
        (check-true (string-contains? wat "$make-struct-field-accessor"))
        (check-true (string-contains? wat "$make-struct-field-mutator"))
        (check-true (string-contains? wat "$module-variable-ref/no-check"))
        (check-false (string-contains? wat "make-record-type-descriptor"))
        (check-true (string-contains? wat "unsafe-struct*"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-equal? status 0 output)
        (check-regexp-match #rx"(?m:^30$)" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer carries sealed struct property across slices"
    (define source-dir (make-temporary-file "webracket-sealed-struct-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-sealed-struct-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "sealed-struct-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'sealed-provider
             '(linklet () (make-base base?)
                (define-values (struct:base make-base base? base-ref base-set!)
                  (make-struct-type 'base #f 1 0 #f (list (cons prop:sealed #t)))))
             '())
            (webify-linklet-slice-spec
             'sealed-user
             '(linklet (([make-base make-base]
                         [base? base?])) (out)
                (define-values (b)
                  (make-base 41))
                (define-values (out)
                  (if (and (struct-type-property? prop:sealed)
                           (base? b))
                      42
                      0)))
             '((make-base sealed-provider make-base)
               (base? sealed-provider base?))))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$prop:sealed"))
        (check-true (string-contains? wat "$make-struct-type"))
        (check-true (string-contains? wat "$struct-type-property?"))
        (check-false (string-contains? wat "make-record-type-descriptor"))
        (check-true (string-contains? wat "unsafe-struct*"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-equal? status 0 output)
        (check-regexp-match #rx"(?m:^42$)" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer creates child struct from imported parent type"
    (define source-dir (make-temporary-file "webracket-child-struct-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-child-struct-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "child-struct-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'parent-provider
             '(linklet () (struct:parent make-parent)
                (define-values (struct:parent make-parent parent? parent-ref parent-set!)
                  (make-struct-type 'parent #f 1 0 #f)))
             '())
            (webify-linklet-slice-spec
             'child-user
             '(linklet (([struct:parent struct:parent])) (out)
                (define-values (struct:child make-child child? child-ref child-set!)
                  (make-struct-type 'child struct:parent 1 0 #f))
                (define-values (c)
                  (make-child 10 32))
                (define-values (out)
                  (if (child? c) 42 0)))
             '((struct:parent parent-provider struct:parent))))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$make-struct-type"))
        (check-true (string-contains? wat "$module-variable-ref/no-check"))
        (check-false (string-contains? wat "make-record-type-descriptor"))
        (check-true (string-contains? wat "unsafe-struct*"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-equal? status 0 output)
        (check-regexp-match #rx"(?m:^42$)" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer rejects child struct from imported sealed parent type"
    (define source-dir (make-temporary-file "webracket-sealed-child-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-sealed-child-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "sealed-child-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'sealed-parent-provider
             '(linklet () (struct:sealed-parent)
                (define-values (struct:sealed-parent make-sealed-parent sealed-parent?
                                                     sealed-parent-ref sealed-parent-set!)
                  (make-struct-type 'sealed-parent #f 1 0 #f
                                    (list (cons prop:sealed #t)))))
             '())
            (webify-linklet-slice-spec
             'sealed-child-user
             '(linklet (([struct:sealed-parent struct:sealed-parent])) (out)
                (define-values (struct:bad-child make-bad-child bad-child?
                                                 bad-child-ref bad-child-set!)
                  (make-struct-type 'bad-child struct:sealed-parent 1 0 #f))
                (define-values (out) 0))
             '((struct:sealed-parent sealed-parent-provider struct:sealed-parent))))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$prop:sealed"))
        (check-true (string-contains? wat "$make-struct-type"))
        (check-false (string-contains? wat "make-record-type-descriptor"))
        (check-true (string-contains? wat "unsafe-struct*"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-not-equal? status 0 output)
        (check-regexp-match #rx"sealed structure type cannot be used as a supertype" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer inherits custom struct property across slices"
    (define source-dir (make-temporary-file "webracket-struct-prop-inherit-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-struct-prop-inherit-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "struct-prop-inherit-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'property-provider
             '(linklet () (prop:tag tag? tag-ref)
                (define-values (prop:tag tag? tag-ref)
                  (make-struct-type-property 'tag)))
             '())
            (webify-linklet-slice-spec
             'tagged-parent-provider
             '(linklet (([prop:tag prop:tag])) (struct:tagged-parent)
                (define-values (struct:tagged-parent make-tagged-parent tagged-parent?
                                                     tagged-parent-ref tagged-parent-set!)
                  (make-struct-type 'tagged-parent #f 1 0 #f
                                    (list (cons prop:tag 42)))))
             '((prop:tag property-provider prop:tag)))
            (webify-linklet-slice-spec
             'tagged-child-provider
             '(linklet (([struct:tagged-parent struct:tagged-parent])) (make-tagged-child tagged-child?)
                (define-values (struct:tagged-child make-tagged-child tagged-child?
                                                    tagged-child-ref tagged-child-set!)
                  (make-struct-type 'tagged-child struct:tagged-parent 1 0 #f)))
             '((struct:tagged-parent tagged-parent-provider struct:tagged-parent)))
            (webify-linklet-slice-spec
             'property-user
             '(linklet (([make-tagged-child make-tagged-child]
                         [tagged-child? tagged-child?]
                         [tag? tag?]
                         [tag-ref tag-ref])) (out)
                (define-values (child)
                  (make-tagged-child 10 32))
                (define-values (out)
                  (if (and (tagged-child? child)
                           (tag? child))
                      (tag-ref child)
                      0)))
             '((make-tagged-child tagged-child-provider make-tagged-child)
               (tagged-child? tagged-child-provider tagged-child?)
               (tag? property-provider tag?)
               (tag-ref property-provider tag-ref))))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$make-struct-type-property"))
        (check-true (string-contains? wat "$make-struct-type"))
        (check-true (string-contains? wat "$module-variable-ref/no-check"))
        (check-false (string-contains? wat "make-record-type-descriptor"))
        (check-true (string-contains? wat "unsafe-struct*"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-equal? status 0 output)
        (check-regexp-match #rx"(?m:^42$)" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer runs struct constructor guard across slices"
    (define source-dir (make-temporary-file "webracket-struct-guard-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-struct-guard-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "struct-guard-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'guarded-point-provider
             '(linklet () (make-guarded-point guarded-point-ref)
                (define-values (struct:guarded-point make-guarded-point guarded-point?
                                                     guarded-point-ref guarded-point-set!)
                  (make-struct-type 'guarded-point #f 2 0 #f null #f #f null
                                    (lambda (x y name)
                                      (values (+ x 1) (+ y 2))))))
             '())
            (webify-linklet-slice-spec
             'guarded-point-user
             '(linklet (([make-guarded-point make-guarded-point]
                         [guarded-point-ref guarded-point-ref])) (out)
                (define-values (p)
                  (make-guarded-point 3 8))
                (define-values (out)
                  (+ (guarded-point-ref p 0)
                     (guarded-point-ref p 1))))
             '((make-guarded-point guarded-point-provider make-guarded-point)
               (guarded-point-ref guarded-point-provider guarded-point-ref))))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$struct-constructor/with-guard"))
        (check-true (string-contains? wat "$make-struct-type"))
        (check-false (string-contains? wat "make-record-type-descriptor"))
        (check-true (string-contains? wat "unsafe-struct*"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-equal? status 0 output)
        (check-regexp-match #rx"(?m:^14$)" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer rejects wrong arity struct guard results"
    (define source-dir (make-temporary-file "webracket-struct-guard-bad-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-struct-guard-bad-dest-~a" 'directory))
    (define source-path (build-path source-dir "struct-guard-bad.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'bad-guard-provider
             '(linklet () (make-bad-guarded)
                (define-values (struct:bad-guarded make-bad-guarded bad-guarded?
                                                   bad-guarded-ref bad-guarded-set!)
                  (make-struct-type 'bad-guarded #f 2 0 #f null #f #f null
                                    (lambda (x y name)
                                      (values x)))))
             '())
            (webify-linklet-slice-spec
             'bad-guard-user
             '(linklet (([make-bad-guarded make-bad-guarded])) (out)
                (define-values (out)
                  (make-bad-guarded 1 2)))
             '((make-bad-guarded bad-guard-provider make-bad-guarded))))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$struct-constructor/with-guard"))
        (check-false (string-contains? wat "make-record-type-descriptor"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-not-equal? status 0 output)
        (check-regexp-match #rx"result arity mismatch" output)
        (check-regexp-match #rx"expected: 2" output)
        (check-regexp-match #rx"received: 1" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer interns simple prefab struct type across slices"
    (define source-dir (make-temporary-file "webracket-prefab-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-prefab-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "prefab-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'prefab-maker-a
             '(linklet () (a-point auto-point auto-zero auto-one auto-list auto-vector
                         mutable-cell mutable-triple child-point child-point/alias
                         child-point/alias-count grandchild-point
                         grandchild-point/count deep-grandchild-point
                         deep-grandchild-point/alias one-point-value)
                (define-values (struct:prefab-point/one make-prefab-point/one prefab-point/one?
                                                        prefab-point/one-ref prefab-point/one-set!)
                  (make-struct-type 'prefab-point #f 1 0 #f #f 'prefab))
                (define-values (struct:prefab-point make-prefab-point prefab-point?
                                                    prefab-point-ref prefab-point-set!)
                  (make-struct-type 'prefab-point #f 2 0 #f #f 'prefab))
                (define-values (one-point)
                  (make-prefab-point/one 5))
                (define-values (one-point-value)
                  (prefab-point/one-ref one-point 0))
                (define-values (a-point)
                  (make-prefab-struct '(prefab-point 2 (0 #f) #()) 11 31))
                (define-values (auto-point)
                  (make-prefab-struct '(prefab-auto 1 (1 #f) #()) 42))
                (define-values (auto-zero)
                  (make-prefab-struct '(prefab-auto-value 1 (1 0) #()) 42))
                (define-values (auto-one)
                  (make-prefab-struct '(prefab-auto-value 1 (1 1) #()) 42))
                (define-values (auto-list)
                  (make-prefab-struct '(prefab-auto-list 1 (1 (0 marker)) #()) 42))
                (define-values (auto-vector)
                  (make-prefab-struct '(prefab-auto-vector 1 (1 #(0 marker)) #()) 42))
                (define-values (mutable-cell)
                  (make-prefab-struct '(prefab-cell 2 (0 #f) #(1)) 10 20))
                (define-values (mutable-triple)
                  (make-prefab-struct '(prefab-triple 3 (0 #f) #(0 2)) 1 2 3))
                (define-values (child-point)
                  (make-prefab-struct
                   '(prefab-child 1 (0 #f) #() prefab-parent 2 (0 #f) #())
                   10 20 30))
                (define-values (child-point/alias)
                  (make-prefab-struct '(prefab-child prefab-parent 2) 10 20 30))
                (define-values (child-point/alias-count)
                  (make-prefab-struct '(prefab-child 1 prefab-parent 2) 10 20 30))
                (define-values (grandchild-point)
                  (make-prefab-struct '(prefab-grandchild prefab-child 1 prefab-parent 2)
                                      10 20 30 40))
                (define-values (grandchild-point/count)
                  (make-prefab-struct '(prefab-grandchild 1 prefab-child 1 prefab-parent 2)
                                      10 20 30 40))
                (define-values (deep-grandchild-point)
                  (make-prefab-struct
                   '(prefab-deep-grandchild 1 (0 #f) #()
                     prefab-grandchild 1 (0 #f) #()
                     prefab-child 1 (0 #f) #()
                     prefab-parent 2 (0 #f) #())
                   10 20 30 40 50))
                (define-values (deep-grandchild-point/alias)
                  (make-prefab-struct
                   '(prefab-deep-grandchild prefab-grandchild 1 prefab-child 1 prefab-parent 2)
                   10 20 30 40 50)))
             '())
            (webify-linklet-slice-spec
             'prefab-maker-b
             '(linklet (([a-point a-point]
                         [auto-point auto-point]
                         [auto-zero auto-zero]
                         [auto-one auto-one]
                         [auto-list auto-list]
                         [auto-vector auto-vector]
                         [mutable-cell mutable-cell]
                         [mutable-triple mutable-triple]
                         [child-point child-point]
                         [child-point/alias child-point/alias]
                         [child-point/alias-count child-point/alias-count]
                         [grandchild-point grandchild-point]
                         [grandchild-point/count grandchild-point/count]
                         [deep-grandchild-point deep-grandchild-point]
                         [deep-grandchild-point/alias deep-grandchild-point/alias])) (out)
                (define-values (struct:prefab-point make-prefab-point prefab-point?
                                                    prefab-point-ref prefab-point-set!)
                  (make-struct-type 'prefab-point #f 2 0 #f #f 'prefab))
                (define-values (struct:prefab-auto make-prefab-auto prefab-auto?
                                                   prefab-auto-ref prefab-auto-set!)
                  (make-struct-type 'prefab-auto #f 1 1 #f #f 'prefab))
                (define-values (struct:prefab-auto-value/zero make-prefab-auto-value/zero prefab-auto-value/zero?
                                                              prefab-auto-value/zero-ref prefab-auto-value/zero-set!)
                  (make-struct-type 'prefab-auto-value #f 1 1 0 #f 'prefab))
                (define-values (struct:prefab-auto-value/one make-prefab-auto-value/one prefab-auto-value/one?
                                                             prefab-auto-value/one-ref prefab-auto-value/one-set!)
                  (make-struct-type 'prefab-auto-value #f 1 1 1 #f 'prefab))
                (define-values (struct:prefab-auto-list make-prefab-auto-list prefab-auto-list?
                                                        prefab-auto-list-ref prefab-auto-list-set!)
                  (make-struct-type 'prefab-auto-list #f 1 1 '(0 marker) #f 'prefab))
                (define-values (struct:prefab-auto-vector make-prefab-auto-vector prefab-auto-vector?
                                                          prefab-auto-vector-ref prefab-auto-vector-set!)
                  (make-struct-type 'prefab-auto-vector #f 1 1 '#(0 marker) #f 'prefab))
                (define-values (struct:prefab-cell make-prefab-cell prefab-cell?
                                                   prefab-cell-ref prefab-cell-set!)
                  (make-struct-type 'prefab-cell #f 2 0 #f #f 'prefab #f '(0)))
                (define-values (struct:prefab-triple make-prefab-triple prefab-triple?
                                                     prefab-triple-ref prefab-triple-set!)
                  (make-struct-type 'prefab-triple #f 3 0 #f #f 'prefab #f '(1)))
                (define-values (struct:prefab-parent make-prefab-parent prefab-parent?
                                                     prefab-parent-ref prefab-parent-set!)
                  (make-struct-type 'prefab-parent #f 2 0 #f #f 'prefab))
                (define-values (struct:prefab-child make-prefab-child prefab-child?
                                                    prefab-child-ref prefab-child-set!)
                  (make-struct-type 'prefab-child struct:prefab-parent 1 0 #f #f 'prefab))
                (define-values (struct:prefab-grandchild make-prefab-grandchild prefab-grandchild?
                                                         prefab-grandchild-ref prefab-grandchild-set!)
                  (make-struct-type 'prefab-grandchild struct:prefab-child 1 0 #f #f 'prefab))
                (define-values (struct:prefab-deep-grandchild make-prefab-deep-grandchild prefab-deep-grandchild?
                                                              prefab-deep-grandchild-ref prefab-deep-grandchild-set!)
                  (make-struct-type 'prefab-deep-grandchild struct:prefab-grandchild 1 0 #f #f 'prefab))
                (define-values (type-info)
                  (prefab-struct-type-key+field-count struct:prefab-point))
                (define-values (auto-type-info)
                  (prefab-struct-type-key+field-count struct:prefab-auto))
                (define-values (made-here)
                  (make-prefab-struct '(prefab-point) 6 7))
                (define-values (mutated)
                  (begin
                    (prefab-cell-set! mutable-cell 1 42)
                    (prefab-triple-set! mutable-triple 0 10)
                    (prefab-triple-set! mutable-triple 2 30)
                    (void)))
                (define-values (out)
                  (if (and (prefab-key? 'prefab-point)
                           (prefab-key? '(prefab-point))
                           (prefab-key? '(prefab-point 2))
                           (prefab-key? '(prefab-point 2 (0 #f) #()))
                           (prefab-key? '(prefab-auto 1 (1 #f) #()))
                           (prefab-key? '(prefab-auto-value 1 (1 0) #()))
                           (prefab-key? '(prefab-auto-value 1 (1 1) #()))
                           (prefab-key? '(prefab-auto-list 1 (1 (0 marker)) #()))
                           (prefab-key? '(prefab-auto-vector 1 (1 #(0 marker)) #()))
                           (prefab-key? '(prefab-cell 2 (0 #f) #(1)))
                           (prefab-key? '(prefab-triple 3 (0 #f) #(0 2)))
                           (prefab-key? '(prefab-child 1 (0 #f) #() prefab-parent 2 (0 #f) #()))
                           (prefab-key? '(prefab-child prefab-parent 2))
                           (prefab-key? '(prefab-child 1 prefab-parent 2))
                           (prefab-key? '(prefab-child #(0) prefab-parent 2 #(0 1)))
                           (prefab-key? '(prefab-child 1 #(0) prefab-parent 2 #(0 1)))
                           (prefab-key? '(prefab-grandchild prefab-child 1 prefab-parent 2))
                           (prefab-key? '(prefab-grandchild 1 prefab-child 1 prefab-parent 2))
                           (prefab-key? '(prefab-deep-grandchild 1 (0 #f) #()
                                          prefab-grandchild 1 (0 #f) #()
                                          prefab-child 1 (0 #f) #()
                                          prefab-parent 2 (0 #f) #()))
                           (prefab-key? '(prefab-deep-grandchild prefab-grandchild 1 prefab-child 1 prefab-parent 2))
                           (not (prefab-key? '(prefab-triple 3 (0 #f) #(0 0))))
                           (not (prefab-key? '(prefab-deep-grandchild #(0)
                                              prefab-grandchild 1 prefab-child 1 prefab-parent 2)))
                           (not (prefab-key? '(prefab-deep-grandchild 1 #(0)
                                              prefab-grandchild 1 prefab-child 1 prefab-parent 2)))
                           (not (prefab-key? '(prefab-deep-grandchild
                                              prefab-grandchild 1 #(0) prefab-child 1 prefab-parent 2)))
                           (eq? (prefab-struct-key a-point) 'prefab-point)
                           (eq? (prefab-struct-key made-here) 'prefab-point)
                           (equal? (prefab-struct-key auto-point)
                                   '(prefab-auto 1 (1 #f) #()))
                           (equal? (prefab-struct-key auto-zero)
                                   '(prefab-auto-value 1 (1 0) #()))
                           (equal? (prefab-struct-key auto-one)
                                   '(prefab-auto-value 1 (1 1) #()))
                           (equal? (prefab-struct-key auto-list)
                                   '(prefab-auto-list 1 (1 (0 marker)) #()))
                           (equal? (prefab-struct-key auto-vector)
                                   '(prefab-auto-vector 1 (1 #(0 marker)) #()))
                           (equal? (prefab-struct-key mutable-cell)
                                   '(prefab-cell 2 (0 #f) #(1)))
                           (equal? (prefab-struct-key mutable-triple)
                                   '(prefab-triple 3 (0 #f) #(0 2)))
                           (equal? (prefab-struct-key child-point)
                                   '(prefab-child 1 (0 #f) #() prefab-parent 2 (0 #f) #()))
                           (equal? (prefab-struct-key child-point/alias)
                                   '(prefab-child 1 (0 #f) #() prefab-parent 2 (0 #f) #()))
                           (equal? (prefab-struct-key child-point/alias-count)
                                   '(prefab-child 1 (0 #f) #() prefab-parent 2 (0 #f) #()))
                           (equal? (prefab-struct-key child-point/alias)
                                   (prefab-struct-key child-point))
                           (equal? (prefab-struct-key grandchild-point)
                                   (prefab-struct-key grandchild-point/count))
                           (equal? (prefab-struct-key deep-grandchild-point)
                                   (prefab-struct-key deep-grandchild-point/alias))
                           (eq? (car type-info) 'prefab-point)
                           (= (cdr type-info) 2)
                           (equal? (car auto-type-info)
                                   '(prefab-auto 1 (1 #f) #()))
                           (= (cdr auto-type-info) 2)
                           (eq? (prefab-auto-ref auto-point 1) #f)
                           (= (prefab-auto-value/zero-ref auto-zero 1) 0)
                           (= (prefab-auto-value/one-ref auto-one 1) 1)
                           (equal? (prefab-auto-list-ref auto-list 1) '(0 marker))
                           (equal? (prefab-auto-vector-ref auto-vector 1) '#(0 marker))
                           (= (prefab-cell-ref mutable-cell 0) 10)
                           (= (prefab-cell-ref mutable-cell 1) 42)
                           (= (prefab-triple-ref mutable-triple 0) 10)
                           (= (prefab-triple-ref mutable-triple 1) 2)
                           (= (prefab-triple-ref mutable-triple 2) 30)
                           (= (prefab-parent-ref child-point 0) 10)
                           (= (prefab-parent-ref child-point 1) 20)
                           (= (prefab-child-ref child-point 0) 30)
                           (= (prefab-parent-ref child-point/alias 0) 10)
                           (= (prefab-parent-ref child-point/alias 1) 20)
                           (= (prefab-child-ref child-point/alias 0) 30)
                           (= (prefab-parent-ref grandchild-point 0) 10)
                           (= (prefab-parent-ref grandchild-point 1) 20)
                           (= (prefab-child-ref grandchild-point 0) 30)
                           (= (prefab-grandchild-ref grandchild-point 0) 40)
                           (= (prefab-parent-ref grandchild-point/count 0) 10)
                           (= (prefab-parent-ref grandchild-point/count 1) 20)
                           (= (prefab-child-ref grandchild-point/count 0) 30)
                           (= (prefab-grandchild-ref grandchild-point/count 0) 40)
                           (= (prefab-parent-ref deep-grandchild-point 0) 10)
                           (= (prefab-parent-ref deep-grandchild-point 1) 20)
                           (= (prefab-child-ref deep-grandchild-point 0) 30)
                           (= (prefab-grandchild-ref deep-grandchild-point 0) 40)
                           (= (prefab-deep-grandchild-ref deep-grandchild-point 0) 50)
                           (= (prefab-parent-ref deep-grandchild-point/alias 0) 10)
                           (= (prefab-parent-ref deep-grandchild-point/alias 1) 20)
                           (= (prefab-child-ref deep-grandchild-point/alias 0) 30)
                           (= (prefab-grandchild-ref deep-grandchild-point/alias 0) 40)
                           (= (prefab-deep-grandchild-ref deep-grandchild-point/alias 0) 50))
                      (prefab-auto-ref auto-point 0)
                      0)))
             '((a-point prefab-maker-a a-point)
               (auto-point prefab-maker-a auto-point)
               (auto-zero prefab-maker-a auto-zero)
               (auto-one prefab-maker-a auto-one)
               (auto-list prefab-maker-a auto-list)
               (auto-vector prefab-maker-a auto-vector)
               (mutable-cell prefab-maker-a mutable-cell)
               (mutable-triple prefab-maker-a mutable-triple)
               (child-point prefab-maker-a child-point)
               (child-point/alias prefab-maker-a child-point/alias)
               (child-point/alias-count prefab-maker-a child-point/alias-count)
               (grandchild-point prefab-maker-a grandchild-point)
               (grandchild-point/count prefab-maker-a grandchild-point/count)
               (deep-grandchild-point prefab-maker-a deep-grandchild-point)
               (deep-grandchild-point/alias prefab-maker-a deep-grandchild-point/alias))))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$prefab-struct-type-registry"))
        (check-true (string-contains? wat "$simple-prefab-registry-key"))
        (check-true (string-contains? wat "$simple-prefab-type-metadata"))
        (check-true (string-contains? wat "$make-prefab-struct"))
        (check-true (string-contains? wat "$prefab-struct-key"))
        (check-true (string-contains? wat "$make-struct-type"))
        (check-false (string-contains? wat "make-record-type-descriptor"))
        (check-false (string-contains? wat "structure-type-lookup-prefab-uid"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-equal? status 0 output)
        (check-regexp-match #rx"(?m:^42$)" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer rejects unsupported prefab struct shape"
    (define source-dir (make-temporary-file "webracket-prefab-bad-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-prefab-bad-dest-~a" 'directory))
    (define source-path (build-path source-dir "prefab-bad.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'bad-prefab
             '(linklet () (out)
                (define-values (struct:bad-prefab make-bad-prefab bad-prefab?
                                                  bad-prefab-ref bad-prefab-set!)
                  (make-struct-type 'bad-prefab #f 1 1 (box 0) #f 'prefab))
                (define-values (out)
                  (make-bad-prefab 1)))
             '()))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$prefab-struct-type-registry"))
        (check-false (string-contains? wat "make-record-type-descriptor"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-not-equal? status 0 output)
        (check-regexp-match #rx"unsupported simple prefab auto value" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer rejects deeper mutable prefab alias"
    (define source-dir (make-temporary-file "webracket-prefab-mutable-alias-bad-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-prefab-mutable-alias-bad-dest-~a" 'directory))
    (define source-path (build-path source-dir "prefab-mutable-alias-bad.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'bad-prefab-mutable-alias
             '(linklet () (out)
                (define-values (out)
                  (make-prefab-struct
                   '(prefab-deep-grandchild #(0)
                     prefab-grandchild 1 prefab-child 1 prefab-parent 2)
                   10 20 30 40 50)))
             '()))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$make-prefab-struct"))
        (check-false (string-contains? wat "make-record-type-descriptor"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-not-equal? status 0 output)
        (check-regexp-match #rx"contract violation|raise-argument-error|RuntimeError" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "linklet composer rejects immutable prefab field mutation"
    (define source-dir (make-temporary-file "webracket-prefab-immutable-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-prefab-immutable-dest-~a" 'directory))
    (define source-path (build-path source-dir "prefab-immutable.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define-values (combined _fragments _instances _exports-infos)
          (compose-linklet-first-slices
           (list
            (webify-linklet-slice-spec
             'prefab-immutable
             '(linklet () (out)
                (define-values (struct:prefab-cell make-prefab-cell prefab-cell?
                                                   prefab-cell-ref prefab-cell-set!)
                  (make-struct-type 'prefab-cell #f 3 0 #f #f 'prefab #f '(1)))
                (define-values (cell)
                  (make-prefab-struct '(prefab-cell 3 (0 #f) #(0 2)) 10 20 30))
                (define-values (out)
                  (begin
                    (prefab-cell-set! cell 1 99)
                    (prefab-cell-ref cell 1))))
             '()))
           #:tail '((js-log out))))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$prefab-struct-field-mutable?/i32"))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-not-equal? status 0 output)
        (check-regexp-match #rx"cannot modify value of immutable field" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))


(module+ main
  (void))
