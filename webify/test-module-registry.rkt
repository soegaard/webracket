#lang racket/base

(require racket/list
         racket/string
         racket/match
         racket/file
         racket/path
         rackunit
         "test-module-support.rkt"
         "module-eval-test-support.rkt")

(test-case "module registry stores named linklets"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'a
   '(linklet () (x)
      (define-values (x) 10)))
  (webify-module-registry-add!
   registry
   'b
   '(linklet (([x ext-x])) (y)
      (define-values (y) x))
   #:imports '((x a x)))
  (check-equal? (webify-module-registry-names registry) '(a b))
  (define b-entry (webify-module-registry-ref registry 'b))
  (check-equal? (webify-module-registry-entry-name b-entry) 'b)
  (check-equal? (webify-module-registry-entry-importss b-entry)
                '(((x ext-x))))
  (check-equal? (webify-module-registry-entry-imports b-entry)
                '((x a x)))
  (check-equal? (webify-module-registry-entry-exports b-entry)
                '(y)))

(test-case "module registry accepts paired linklet exports"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'pico
   '(linklet () ((1/reverse reverse))
      (define-values (1/reverse) 'reverse-proc)))
  (define entry (webify-module-registry-ref registry 'pico))
  (check-equal? (webify-module-registry-entry-exports entry) '(reverse)))

(test-case "module registry composes named linklets"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'a
   '(linklet () (x)
      (define-values (x) 10)))
  (webify-module-registry-add!
   registry
   'b
   '(linklet (([x ext-x])) (y)
      (define-values (y) x))
   #:imports '((x a x)))
  (define-values (combined fragments instances exports-infos)
    (compose-module-registry registry '(a b)))
  (check-equal? (eval-module-datum combined '(list x y)) '(10 10))
  (check-false (check-duplicates (module-top-level-ids combined)))
  (check-equal? (length fragments) 2)
  (check-equal? (sort (hash-keys instances) symbol<?) '(a b))
  (check-true (known-constant? (hash-ref (hash-ref exports-infos 'b) 'y)))
  (define wat (wat-string (comp (datum->syntax #f combined))))
  (check-true (string-contains? wat "$module-variable-ref/no-check"))
  (check-true (string-contains? wat "$module-variable-define!")))

(test-case "module registry plans transitive dependencies"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'a
   '(linklet () (x)
      (define-values (x) 10)))
  (webify-module-registry-add!
   registry
   'b
   '(linklet (([x ext-x])) (y)
      (define-values (y) x))
   #:imports '((x a x)))
  (webify-module-registry-add!
   registry
   'c
   '(linklet (([y ext-y])) (z)
      (define-values (z) y))
   #:imports '((y b y)))
  (check-equal? (webify-module-registry-plan registry '(c))
                '(a b c))
  (check-equal? (webify-module-registry-plan registry '(b c))
                '(a b c)))

(test-case "module registry composes planned roots"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'a
   '(linklet () (x)
      (define-values (x) 10)))
  (webify-module-registry-add!
   registry
   'b
   '(linklet (([x ext-x])) (y)
      (define-values (y) x))
   #:imports '((x a x)))
  (define-values (combined fragments instances exports-infos)
    (compose-module-registry/roots registry '(b)))
  (check-equal? (eval-module-datum combined '(list x y)) '(10 10))
  (check-false (check-duplicates (module-top-level-ids combined)))
  (check-equal? (length fragments) 2)
  (check-equal? (sort (hash-keys instances) symbol<?) '(a b))
  (check-true (known-constant? (hash-ref (hash-ref exports-infos 'b) 'y)))
  (define wat (wat-string (comp (datum->syntax #f combined))))
  (check-true (string-contains? wat "$module-variable-ref/no-check"))
  (check-true (string-contains? wat "$module-variable-define!")))

(test-case "module registry roots+observations reads root and dependency cells"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'a
   '(linklet () (x)
      (define-values (x) 10)))
  (webify-module-registry-add!
   registry
   'b
   '(linklet (([x ext-x])) (y)
      (define-values (y) x))
   #:imports '((x a x)))
  (webify-module-registry-add!
   registry
   'c
   '(linklet (([y ext-y])) (z)
      (define-values (z) y))
   #:imports '((y b y)))
  (define-values (combined fragments instances exports-infos)
    (compose-module-registry/roots+observations registry '(c) '((c z) (a x))))
  (define normalized (normalize-symbols combined))
  (check-equal? (length fragments) 3)
  (check-equal? (sort (hash-keys instances) symbol<?) '(a b c))
  (check-true (known-constant? (hash-ref (hash-ref exports-infos 'c) 'z)))
  (check-not-false
   (member '("js-log" ("module-variable-ref" "webify-export-cell0$2"))
           normalized))
  (check-not-false
   (member '("js-log" ("module-variable-ref" "webify-export-cell0$0"))
           normalized)))

(test-case "module registry composition payload rebuilds different tails"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'a
   '(linklet () (x)
      (define-values (x) 10)))
  (webify-module-registry-add!
   registry
   'b
   '(linklet (([x ext-x])) (y)
      (define-values (y) x))
   #:imports '((x a x)))
  (define composition (compose-module-registry/roots/composition registry '(b)))
  (check-true (webify-module-composition? composition))
  (check-equal? (length (webify-module-composition-fragments composition)) 2)
  (check-equal? (sort (hash-keys (webify-module-composition-instances composition)) symbol<?)
                '(a b))
  (check-true (known-constant? (hash-ref (hash-ref (webify-module-composition-exports-infos composition) 'b) 'y)))
  (define y-cell (webify-module-composition-export-cell-id composition 'b 'y))
  (define x-cell (webify-module-composition-export-cell-id composition 'a 'x))
  (check-equal? y-cell 'webify-export-cell0$1)
  (check-equal? x-cell 'webify-export-cell0$0)
  (define log-y
    (webify-module-composition-with-tail
     composition
     `((js-log (module-variable-ref ,y-cell)))))
  (define log-x
    (webify-module-composition-with-tail
     composition
     `((js-log (module-variable-ref ,x-cell)))))
  (check-not-false
   (member '("js-log" ("module-variable-ref" "webify-export-cell0$1"))
           (normalize-symbols log-y)))
  (check-not-false
   (member '("js-log" ("module-variable-ref" "webify-export-cell0$0"))
           (normalize-symbols log-x)))
  (check-true (string-contains? (wat-string (comp (datum->syntax #f log-y)))
                                "$module-variable-ref"))
  (check-true (string-contains? (wat-string (comp (datum->syntax #f log-x)))
                                "$module-variable-ref")))

(test-case "module registry rejects duplicate entries"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'a
   '(linklet () (x)
      (define-values (x) 1)))
  (check-exn
   #rx"duplicate module registry entries are not supported"
   (lambda ()
     (webify-module-registry-add!
      registry
      'a
      '(linklet () (y)
         (define-values (y) 2))))))

(test-case "module registry rejects unknown entries"
  (define registry (make-webify-module-registry))
  (check-exn
   #rx"unknown module registry entry"
   (lambda ()
     (webify-module-registry-ref registry 'missing))))

(test-case "module registry rejects dependencies not earlier in composition order"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'a
   '(linklet () (x)
      (define-values (x) 1)))
  (webify-module-registry-add!
   registry
   'b
   '(linklet (([x ext-x])) (y)
      (define-values (y) x))
   #:imports '((x a x)))
  (check-exn
   #rx"registry import dependency must appear earlier in the composition order"
   (lambda ()
     (compose-module-registry registry '(b))))
  (check-exn
   #rx"registry import dependency must appear earlier in the composition order"
   (lambda ()
     (compose-module-registry registry '(b a)))))

(test-case "module registry rejects duplicate flat import names"
  (define registry (make-webify-module-registry))
  (check-exn
   #rx"duplicate registry import names are not supported"
   (lambda ()
     (webify-module-registry-add!
      registry
      'b
      '(linklet (([x ext-x])) (y)
         (define-values (y) x))
      #:imports '((x a x) (x c x))))))

(test-case "module registry rejects import metadata that mismatches linklet imports"
  (define registry (make-webify-module-registry))
  (check-exn
   #rx"registry imports are missing linklet imports"
   (lambda ()
     (webify-module-registry-add!
      registry
      'b
      '(linklet (([x ext-x])) (y)
         (define-values (y) x)))))
  (check-exn
   #rx"registry imports reference names not imported by the linklet"
   (lambda ()
     (webify-module-registry-add!
      registry
      'c
      '(linklet () (y)
         (define-values (y) 1))
      #:imports '((x a x))))))

(test-case "module registry rejects malformed linklet metadata"
  (define registry (make-webify-module-registry))
  (check-exn
   #rx"expected a linklet datum"
   (lambda ()
     (webify-module-registry-add!
      registry
      'not-a-linklet
      '(lambda () 1))))
  (check-exn
   #rx"duplicate linklet import names are not supported"
   (lambda ()
     (webify-module-registry-add!
      registry
      'duplicate-imports
      '(linklet (([ext-x x] [ext-x y])) (out)
         (define-values (out) x))
      #:imports '((ext-x a x))))))

(test-case "module registry planner rejects duplicate roots"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'a
   '(linklet () (x)
      (define-values (x) 1)))
  (check-exn
   #rx"duplicate module roots are not supported"
   (lambda ()
     (webify-module-registry-plan registry '(a a)))))

(test-case "module registry planner rejects unknown dependencies"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'b
   '(linklet (([x ext-x])) (y)
      (define-values (y) x))
   #:imports '((x missing x)))
  (check-exn
   #rx"unknown module registry entry"
   (lambda ()
     (webify-module-registry-plan registry '(b)))))

(test-case "module registry planner rejects dependency cycles"
  (define registry (make-webify-module-registry))
  (webify-module-registry-add!
   registry
   'a
   '(linklet (([y ext-y])) (x)
      (define-values (x) y))
   #:imports '((y b y)))
  (webify-module-registry-add!
   registry
   'b
   '(linklet (([x ext-x])) (y)
      (define-values (y) x))
   #:imports '((x a x)))
  (check-exn
   #rx"cyclic module registry dependencies are not supported"
   (lambda ()
     (webify-module-registry-plan registry '(a)))))

(test-case "module registry roots+observations rejects malformed observations"
  (define registry (make-webify-module-registry))
  (check-exn
   #rx"list/c symbol\\? symbol\\?"
   (lambda ()
     (compose-module-registry/roots+observations registry '(a) '(bad)))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "module registry output runs and exposes imported export value"
    (define source-dir (make-temporary-file "webracket-registry-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-registry-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "registry-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define registry (make-webify-module-registry))
        (webify-module-registry-add!
         registry
         'a
         '(linklet () (x)
            (define-values (x) 10)))
        (webify-module-registry-add!
         registry
         'b
         '(linklet (([x ext-x])) (y)
            (define-values (y) x))
         #:imports '((x a x)))
        (define-values (combined _fragments _instances _exports-infos)
          (compose-module-registry registry '(a b) #:tail '((js-log y))))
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
  (test-case "module registry planned roots output runs"
    (define source-dir (make-temporary-file "webracket-registry-roots-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-registry-roots-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "registry-roots-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define registry (make-webify-module-registry))
        (webify-module-registry-add!
         registry
         'a
         '(linklet () (x)
            (define-values (x) 10)))
        (webify-module-registry-add!
         registry
         'b
         '(linklet (([x ext-x])) (y)
            (define-values (y) x))
         #:imports '((x a x)))
        (define-values (combined _fragments _instances _exports-infos)
          (compose-module-registry/roots+observations registry '(b) '((b y))))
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
  (test-case "module registry composition payload output runs rebuilt tails"
    (define source-dir (make-temporary-file "webracket-registry-payload-run-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-registry-payload-run-dest-~a" 'directory))
    (define source-path (build-path source-dir "registry-payload-run.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define registry (make-webify-module-registry))
        (webify-module-registry-add!
         registry
         'a
         '(linklet () (x)
            (define-values (x) 10)))
        (webify-module-registry-add!
         registry
         'b
         '(linklet (([x ext-x])) (y)
            (define-values (y) (+ x 1)))
         #:imports '((x a x)))
        (define composition
          (compose-module-registry/roots/composition registry '(b)))
        (define x-cell (webify-module-composition-export-cell-id composition 'a 'x))
        (define y-cell (webify-module-composition-export-cell-id composition 'b 'y))
        (define combined
          (webify-module-composition-with-tail
           composition
           `((js-log (module-variable-ref ,x-cell))
             (js-log (module-variable-ref ,y-cell)))))
        (write-datum-program! source-path combined)
        (define-values (status output)
          (run-webracket (list "--no-stdlib"
                               "-r"
                               "--dest" (path->string dest-dir)
                               (path->string source-path))
                         source-dir))
        (check-equal? status 0 output)
        (check-regexp-match #rx"(?m:^10$)" output)
        (check-regexp-match #rx"(?m:^11$)" output))
      (lambda ()
        (for ([dir (in-list (list source-dir dest-dir))])
          (with-handlers ([exn:fail:filesystem? void])
            (delete-directory/files dir)))))))

(unless (or (getenv "WEBIFY_SKIP_CLI_SMOKE")
            (getenv "WEBIFY_SKIP_RUNTIME_SMOKE"))
  (test-case "module registry planned roots output runs imported export mutation"
    (define source-dir (make-temporary-file "webracket-registry-roots-mutate-src-~a" 'directory))
    (define dest-dir   (make-temporary-file "webracket-registry-roots-mutate-dest-~a" 'directory))
    (define source-path (build-path source-dir "registry-roots-mutate.rkt"))
    (dynamic-wind
      void
      (lambda ()
        (define registry (make-webify-module-registry))
        (webify-module-registry-add!
         registry
         'a
         '(linklet () (x)
            (define-values (x) 10)))
        (webify-module-registry-add!
         registry
         'b
         '(linklet (([x ext-x])) (y)
            (set! x (+ x 1))
            (define-values (y) x))
         #:imports '((x a x)))
        (check-equal? (webify-module-registry-plan registry '(b)) '(a b))
        (define-values (combined fragments instances _exports-infos)
          (compose-module-registry/roots+observations registry '(b) '((b y))))
        (check-equal? (length fragments) 2)
        (check-equal? (sort (hash-keys instances) symbol<?) '(a b))
        (define wat (wat-string (comp (datum->syntax #f combined))))
        (check-true (string-contains? wat "$module-variable-set!"))
        (check-true (string-contains? wat "$module-variable-ref"))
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


(module+ main
  (void))
