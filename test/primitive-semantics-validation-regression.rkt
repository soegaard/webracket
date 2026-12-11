#lang racket

;; Validate all pilot claims and the restricted compiler consumers.
;; Run with tools/verify-separate.py tests and an explicit --racket.
(require json rackunit racket/runtime-path
         (only-in racket/bool boolean=? symbol=?)
         (only-in racket/treelist treelist?)
         "support/primitive-semantics-validation.rkt"
         "support/primitive-boolean-result-cases.rkt"
         "support/primitive-fold-cases.rkt"
         "support/primitive-discard-cases.rkt"
         "support/primitive-result-count-cases.rkt"
         "support/primitive-values-identity-cases.rkt"
         "support/primitive-repeatability-cases.rkt"
         "support/fixnum-repeatability-cases.rkt"
         "support/primitive-result-mutability-cases.rkt"
         "support/make-vector-predicate-cases.rkt"
         "support/box-predicate-cases.rkt"
         "support/box-mutability-cases.rkt"
         "support/box-kind-predicate-cases.rkt"
         "support/box-immutable-predicate-cases.rkt"
         "support/vector-predicate-cases.rkt"
         "support/constructor-predicate-cases.rkt"
         "support/constructor-call-cases.rkt"
         "support/unary-predicate-cases.rkt"
         "support/unary-comparison-cases.rkt"
         "support/typed-comparison-cases.rkt"
         "support/typed-count-cases.rkt"
         "support/primitive-arithmetic-cases.rkt"
         "support/primitive-arithmetic-fold-cases.rkt"
         "support/primitive-pair-list-cases.rkt"
         "support/primitive-accessor-cases.rkt"
         "support/primitive-list-call-cases.rkt"
         "support/primitive-comparison-call-cases.rkt"
         "support/primitive-collection-cases.rkt"
         "support/primitive-pair-selector-cases.rkt"
         "support/primitive-mutability-predicate-cases.rkt"
         "support/primitive-hash-cases.rkt"
         "support/primitive-unicode-cases.rkt"
         "support/primitive-numeric-predicate-cases.rkt"
         "support/primitive-numeric-operation-cases.rkt"
         "support/primitive-elementary-math-cases.rkt"
         "support/primitive-fixnum-cases.rkt"
         "support/primitive-flonum-cases.rkt"
         "support/primitive-text-cases.rkt"
         "support/primitive-port-cases.rkt"
         "support/primitive-bulk-port-cases.rkt"
         "support/primitive-path-cases.rkt"
         "support/primitive-treelist-cases.rkt"
         "support/primitive-vector-operation-cases.rkt"
         "support/primitive-hash-traversal-cases.rkt"
         "support/primitive-exception-cases.rkt"
         "support/primitive-source-location-cases.rkt"
         "support/primitive-structure-cases.rkt"
         "support/primitive-procedure-cases.rkt"
         "support/primitive-date-time-cases.rkt"
         "support/primitive-boolean-parameter-cases.rkt"
         "support/primitive-dynamic-parameter-cases.rkt"
         "support/primitive-runtime-resource-cases.rkt"
         "support/primitive-synchronization-cases.rkt"
         "support/primitive-reviewed-single-result-cases.rkt"
         "support/primitive-positional-predicate-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" wr-signed-fixnum?))

(define-runtime-path repo "..")
(define work (make-temporary-file "primitive-semantics-validation-~a" 'directory (build-path repo "local")))
(define runtime-cache (build-path work "runtime-cache"))
(define frozen-clock (build-path work "frozen-clock.cjs"))
(display-to-file (format "Date.now = () => ~a;\n" date-time-clock-milliseconds) frozen-clock)
(define arity-only-names (list->seteq primitive-arity-only-names))
(define reviewed-catalog-probe-names
  '(unbox* set-box*! mcons mpair? mcar mcdr set-mcar! set-mcdr!
    make-placeholder placeholder? placeholder-get placeholder-set! void raise
    box-cas! flvector make-flvector flvector-length flvector-ref flvector-set!))
;; Exercise catalog entries with independent input pools alongside the previously
;; reviewed primitives. The evidence suite audits the entire catalog's call shapes.
(define value-probe-entries
  (filter (lambda (entry)
            (define name (primitive-semantics-name entry))
            (or (memq name reviewed-catalog-probe-names) (not (set-member? arity-only-names name))))
          primitive-semantics-entries))
(define probes (make-semantic-probes value-probe-entries))
(define operations '())
(define validations '())
(define native-observations #f)
(define native-witnesses #f)

;; observe-primitive? : symbol? boolean? -> boolean?
;;   Scope the generic metadata probes to bindings supplied by the core runtime.
(define (observe-primitive? name ordinary-module?)
  (and (numeric-predicate-available? name ordinary-module?)
       (not (and ordinary-module? (memq name boolean-parameter-reader-provider-names)))
       (not (and ordinary-module? (memq name dynamic-parameter-reader-provider-names)))
       ;; The ordinary module graph can substitute the function provider for
       ;; Racket's composition exports. The named module cases exercise those
       ;; imports, while the bootstrap matrix checks the core contracts.
       (not (and ordinary-module? (memq name '(compose compose1))))))

;; dynamic-parameter-contexts-for : boolean? boolean? -> (listof list?)
;;   Add renamed bindings and the ordinary module binding-list checks.
(define (dynamic-parameter-contexts-for native? module?)
  (append (dynamic-parameter-cases-for (and module? (not native?)))
          (if module? dynamic-parameter-module-cases '())))

;; runtime-resource-contexts-for : boolean? boolean? -> list?
;;   Add module binding checks and exercise the target's custodian contract.
(define (runtime-resource-contexts-for native? module?)
  (append runtime-resource-cases
          (if module? runtime-resource-module-cases '())
          (if native? '() runtime-resource-target-cases)))

;; synchronization-contexts-for : boolean? boolean? -> list?
;;   Add binding and single-threaded polling checks for the relevant modes.
(define (synchronization-contexts-for native? module?)
  (append synchronization-cases
          (if module? synchronization-module-cases '())
          (if native? '() synchronization-target-cases)))

(define arity-catalog-cases
  '((fixed-arity-direct-and-first-class-calls
     (let ([cell (mcons 'head 'tail)])
       (list (procedure-arity current-thread)
             (thread? (current-thread))
             (thread? (apply current-thread '()))
             (mcar cell) (apply mcar (list cell))
             (mcdr (mcons 'a 'b)) (mcdr (apply mcons '(c d)))
             (dynamic-wind void (lambda () 'direct) void)
             (apply dynamic-wind (list void (lambda () 'indirect) void))))
     (returned (0 #t #t head head b d direct indirect)))
    (optional-and-variadic-direct-and-first-class-calls
     (list (procedure-arity make-continuation-mark-key)
           (continuation-mark-key? (make-continuation-mark-key))
           (continuation-mark-key? (apply make-continuation-mark-key '(name)))
           (string->number "111" 2)
           (apply string->number '("111" 2))
           (arity-at-least-value (procedure-arity max))
           (max -3 8 2) (apply max '(5 -1 9))
           (map + '(1 2) '(3 4)) (apply map (list + '(1 2) '(3 4))))
     (returned ((0 1) #t #t 7 7 1 8 9 (4 6) (4 6))))
    (fresh-mutable-pairs-and-placeholders
     (let ([p (mcons 7 8)] [q (mcons 7 8)]
           [a (make-placeholder 7)] [b (make-placeholder 7)])
       (set-mcar! p 9)
       (placeholder-set! a 10)
       (list (eq? p q) (mcar p) (mcar q) (eq? a b) (placeholder-get a) (placeholder-get b)))
     (returned (#f 9 7 #f 10 7)))))

;; arity-catalog-cases-for : boolean? boolean? -> list?
;;   Check the runtime entry points and the known first-class dispatch boundary.
(define (arity-catalog-cases-for native? module?)
  ;; Ordinary modules can use the list provider's callback checks.
  ;; The native and module-free cases exercise the core callback results.
  (append arity-catalog-cases
          (if (and module? (not native?))
              '((module-path-index-split-dispatch-gap
                 (with-handlers ([exn:fail:contract?
                                  (lambda (error)
                                    (string=? (exn-message error)
                                              "primitive procedure code does not match its arity shape"))])
                   (call-with-values
                    (lambda () (module-path-index-split (module-path-index-join 'sample #f))) list))
                 (returned #t)))
              '((module-path-index-split-two-values
                 (call-with-values
                  (lambda () (module-path-index-split (module-path-index-join 'sample #f))) list)
                 (returned (sample #f)))
                (andmap-and-ormap-forward-callback-values
                 (list (call-with-values (lambda () (andmap (lambda (_) (values 'a 'b)) '(1))) list)
                       (call-with-values (lambda () (ormap (lambda (_) (values)) '(1))) list))
                 (returned ((a b) ())))))
          (if module?
              '()
              '((direct-only-fixed-and-optional-calls
                 (list (list (inclusive-range 3 6) (inclusive-range 6 2 -2))
                       (equal? (list (string-take "abcd" 2) (string-take-right "abcd" 2)
                                     (string-drop "abcd" 2) (string-drop-right "abcd" 2))
                               '("ab" "cd" "cd" "ab"))
                       (fasl->s-exp (s-exp->fasl '(one . 2)))
                       (fasl->s-exp (s-exp->fasl '(three . 4) #f)))
                 (returned (((3 4 5 6) (6 4 2)) #t (one . 2) (three . 4))))
                (direct-module-variable-cells
                 (let ([cell (module-variable-make 'sample)])
                   (list (module-variable-name cell) (module-variable-initialized? cell)
                         (void? (module-variable-set! cell 7))
                         (module-variable-initialized? cell) (module-variable-ref/no-check cell)))
                 (returned (sample #f #t #t 7)))
                (direct-module-variable-undefined
                 (module-variable-ref/no-check (module-variable-make 'sample))
                 contract)
                (direct-stencil-truncation-keeps-slots
                 (let ([v ($system-stencil-vector 3 'first 'second)])
                   ($system-stencil-vector-truncate! v 1)
                   (list ($stencil-vector-length v) ($stencil-vector-ref v 1)))
                 (returned (1 second)))
                (direct-list-prefix-and-tail
                 (list (second '(a b)) (take '(a b . c) 2)
                       (call-with-values (lambda () (split-at '(a b . c) 2)) list)
                       (call-with-values (lambda () (split-at-right '(a b . c) 1)) list))
                 (returned (b (a b) ((a b) c) ((a) (b . c)))))
                (direct-list-ordinal-check
                 (fifteenth '(a b))
                 contract)
                (direct-partition-callback-and-results
                 (let ([seen '()])
                   (define parts
                     (call-with-values
                      (lambda ()
                        (partition (lambda (item)
                                     (set! seen (cons item seen))
                                     (odd? item))
                                   '(1 2 3)))
                      list))
                   (list parts (reverse seen)))
                 (returned (((1 3) (2)) (1 2 3))))
                (direct-vector-sort!-returns-its-input
                 (let ([v (vector 3 1 2)])
                   (list (eq? (vector-sort! v <) v) (vector->list v)))
                 (returned (#t (1 2 3))))
                (direct-byte-converter-result-counts-and-destination
                 (let ([converter (bytes-open-converter "UTF-8" "UTF-8")]
                       [dest (bytes 0 0 0)])
                   (define converted
                     (call-with-values (lambda () (bytes-convert converter (bytes 65 66 67) 1 3))
                       (lambda (data count status) (list (bytes->list data) count status))))
                   (define copied
                     (call-with-values (lambda () (bytes-convert converter (bytes 65 66 67) 1 3 dest 1))
                       list))
                   (list converted copied (bytes->list dest)
                         (call-with-values (lambda () (bytes-convert-end converter dest)) list)))
                 (returned (((66 67) 2 complete) (2 2 complete) (0 66 67) (0 complete))))
                (direct-closed-byte-converter-raises
                 (let ([converter (bytes-open-converter "UTF-8" "UTF-8")])
                   (bytes-close-converter converter)
                   (bytes-convert converter (bytes 65)))
                 contract)
                (direct-compatibility-table-and-property
                 (let ([ht (make-weak-hasheq '((sample . 7)))])
                   (call-with-values
                    (lambda () (make-impersonator-property 'sample))
                    (lambda (property predicate accessor)
                      (list (hash-weak? ht) (hash-ref ht 'sample)
                            (impersonator-property? property) (predicate 7)
                            (call-with-values (lambda () (accessor 7 (lambda () (values 'a 'b)))) list)))))
                 (returned (#f 7 #t #f (a b))))
                (direct-virtual-file-results
                 (begin
                   (webracket-vfs-write-file "/app/primitive-facts.txt" #"ok")
                   (list (immutable? (file->bytes "/app/primitive-facts.txt"))
                         (immutable? (file->string "/app/primitive-facts.txt"))
                         (file-or-directory-type "/app/primitive-facts.txt")
                         (file-size "/app/primitive-facts.txt")))
                 (returned (#t #t file 2)))
                (direct-text-bounds-and-matching
                 (list (string=? (string-take "abc" 3) "abc")
                       (string=? (string-drop "abc" 3) "")
                       (string-ci>? "Β" "α")
                       (string-contains? "abc" "a")
                       (string-find "abc" "a")
                       (regexp-match? (byte-regexp #"x") #"ax"))
                 (returned (#t #t #t #t 0 #t)))
                (direct-text-count-too-large
                 (string-drop-right "abc" 4)
                 contract)
                (direct-hash-cursor-result-counts
                 (let* ([mutable (make-hasheq '((sample . 7)))]
                        [immutable (hasheq 'sample 8)]
                        [mc (mutable-hash-iterate-first mutable)]
                        [ic (unsafe-immutable-hash-iterate-first immutable)])
                   (list
                    (call-with-values (lambda () (mutable-hash-iterate-key+value mutable mc)) list)
                    (call-with-values (lambda () (unsafe-immutable-hash-iterate-key+value immutable ic)) list)
                    (call-with-values (lambda () (mutable-hash-iterate-key+value mutable 999 'absent)) list)))
                 (returned ((sample 7) (sample 8) (absent absent))))
                (direct-struct-cas-and-read
                 (let ()
                   (struct cell (value) #:mutable)
                   (define c (cell 'old))
                   (list (unsafe-struct*-cas! c 0 'someone-else 'new)
                         (unsafe-struct*-ref c 0)
                         (unsafe-struct*-cas! c 0 'old 'new)
                         (unsafe-struct-ref c 0)))
                 (returned (#f old #t new)))
                (direct-reader-is-unsupported
                 (with-handlers ([exn:fail:unsupported? (lambda (_) #t)])
                   (read (open-input-string "sample")))
                 (returned #t))))))

(define evaluators
  ;; Compare scalar equality independently. The identity-sensitive literal
  ;; cases are in primitive-remaining-fold-regression.rkt.
  (hash-set* unary-fold-evaluators 'host-not not 'wr-signed-fixnum? wr-signed-fixnum?
             'host-add + 'host-subtract - 'host-multiply * 'host-divide /
             'host-boolean=? boolean=? 'host-string=? string=? 'host-symbol=? symbol=? 'host-zero? zero?
             'host-string<? string<? 'host-string<=? string<=? 'host-string>? string>? 'host-string>=? string>=?
             'host-= = 'host-< < 'host-<= <= 'host-> > 'host->= >=
             'wr-eq? eq? 'wr-eqv? eqv? 'wr-equal? equal?
             'host-procedure? procedure? 'host-date? date? 'host-date*? date*? 'host-treelist? treelist?
             'host-complex? complex? 'host-flonum? flonum? 'host-positive? positive?
             'host-negative? negative? 'host-exact? exact? 'host-inexact? inexact?
             'host-thread-group? thread-group? 'host-custodian? custodian? 'host-custodian-box? custodian-box?
             'host-security-guard? security-guard? 'host-will-executor? will-executor?))

;; boolean-cases-for : boolean? -> list?
;;   Include the renamed and foreign comparison cases for module programs.
(define (boolean-cases-for module?)
  (append boolean-result-cases unary-comparison-cases positional-predicate-cases
          (if module? module-unary-comparison-cases '())))

;; single-result-cases-for : boolean? -> list?
;;   Exercise typed result counts in trivial lets and with renamed bindings.
(define (single-result-cases-for module?)
  (append single-result-cases typed-count-cases arithmetic-cases pair-list-cases accessor-cases list-call-cases
          reviewed-single-result-cases
          (if module?
              (append module-typed-count-cases module-arithmetic-cases module-pair-list-cases module-accessor-cases
                      module-list-call-cases)
              '())))

;; recursive-count-cases-for : boolean? -> list?
;;   Exercise rest-derived and fixed result counts in recursive bindings.
(define (recursive-count-cases-for module?)
  (append result-count-cases predicate-result-count-cases
          (if module? (append module-result-count-cases module-predicate-result-count-cases) '())))

;; fold-cases-for : boolean? boolean? -> list?
;;   Add renamed and foreign predicate calls for module programs.
(define (fold-cases-for native? module?)
  (append (make-fold-cases native?) arithmetic-fold-cases comparison-call-cases
          (if module? (append module-unary-fold-cases module-comparison-call-cases) '())))

;; repeatability-cases-for : boolean? -> list?
;;   Exercise the comparison consumers on the same core and module calls.
(define (repeatability-cases-for module?)
  (append repeatability-cases unary-repeatability-cases typed-comparison-cases
          (if module?
              (append module-repeatability-cases module-unary-repeatability-cases module-typed-comparison-cases)
              '())))

;; invoke! : string? path? list? -> string?
;;   Retain complete transcripts, not just subprocess status, for each operation.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define start (current-inexact-monotonic-milliseconds))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (putenv "TZ" "America/New_York")
      (apply system*/exit-code executable (map ~a args))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (display-to-file stdout (build-path work (string-append label ".stdout.log")))
  (display-to-file stderr (build-path work (string-append label ".stderr.log")))
  (set! operations (cons (hasheq 'case label 'status status
                               'milliseconds (- (current-inexact-monotonic-milliseconds) start)) operations))
  (unless (zero? status) (error 'primitive-semantics-validation "~a: ~a~a" label stdout stderr))
  (check-equal? stderr "" label)
  stdout)

(define module-imports
  '((require (only-in racket/base [not renamed-not] [fixnum? renamed-fixnum?] [values renamed-values]
                     [vector-ref renamed-vector-ref] [vector renamed-vector] [make-vector renamed-make-vector] [vector? renamed-vector?]
                     [box renamed-box] [box-immutable renamed-box-immutable]
                     [box? renamed-box?] [immutable? renamed-immutable?]
                     [make-thread-cell renamed-resource-cell])
             (only-in racket/flonum flvector? flvector make-flvector flvector-length flvector-ref flvector-set!)
             (prefix-in foreign: "provider.rkt")
             (prefix-in discard-provider: "discard-provider.rkt")
             (prefix-in count-provider: "count-provider.rkt")
             (prefix-in repeat-provider: "repeat-provider.rkt")
             (prefix-in mutability-provider: "mutability-provider.rkt")
             (prefix-in predicate-provider: "predicate-provider.rkt")
             (prefix-in box-provider: "box-provider.rkt")
             (prefix-in box-mutability-provider: "box-mutability-provider.rkt")
             (prefix-in box-kind-provider: "box-kind-provider.rkt")
             (prefix-in immutable-box-provider: "immutable-box-provider.rkt")
             (prefix-in vector-provider: "vector-provider.rkt"))))

(define unary-predicate-imports
  `((require (only-in racket/base
                      ,@(for/list ([name (in-list unary-predicate-names)])
                          (list name (unary-predicate-alias name))))
             (prefix-in unary-provider: "unary-predicate-provider.rkt"))))

(define typed-comparison-imports
  `((require (only-in racket/base
                      ,@(for/list ([example (in-list typed-comparison-examples)])
                          (define name (car example))
                          (list name (typed-comparison-alias name)))))))

(define arithmetic-imports
  `((require (only-in racket/base
                      ,@(for/list ([name (in-list arithmetic-primitives)])
                          (list name (arithmetic-alias name))))
             (prefix-in arithmetic-provider: "arithmetic-provider.rkt"))))

(define pair-list-imports
  `((require (only-in racket/base
                      [pair? renamed-pair?]
                      ,@(for/list ([name (in-list pair-list-primitives)])
                          (list name (pair-list-alias name))))
             (only-in racket/list rest empty? [rest provider-rest] ,@accessor-ordinals)
             (only-in racket/vector vector-empty?)
             (prefix-in pair-list-provider: "pair-list-provider.rkt"))))

;; list-call-imports : boolean? -> list?
;;   Select the native comparators or their WebRacket list-provider counterparts.
(define (list-call-imports native?)
  `((require (only-in racket/base [append renamed-append] [member renamed-member])
             (only-in ,(if native? 'racket/base 'webracket/list)
                      [member provider-member] [assoc provider-assoc] [remove provider-remove]))))

;; collection-cases-for : boolean? -> list?
;;   Add the renamed core calls to module programs.
(define (collection-cases-for module?)
  (append collection-call-cases mutability-predicate-cases
          (if module? (append module-collection-call-cases module-mutability-predicate-cases) '())))

;; pair-selector-cases-for : boolean? -> list?
;;   Add the renamed selector examples to module programs.
(define (pair-selector-cases-for module?)
  (append pair-selector-context-cases (if module? module-pair-selector-cases '())))

;; hash-cases-for : boolean? -> list?
;;   Add renamed hash operations to the runtime cases shared with the cache suite.
(define (hash-cases-for module?)
  (append hash-operation-cases (if module? module-hash-operation-cases '())))

;; date-time-cases-for : boolean? -> list?
;;   Share the calendar probe with native Racket and check the fixed Wasm clock.
(define (date-time-cases-for native?)
  (append date-time-cases (list (cadddr date-time-repros))
          (if native?
              '()
              (list (cadr date-time-repros)
                    '(current-date-retains-the-clock-fraction
                      (date*-nanosecond (current-date))
                      (returned 750000000))))))

;; boolean-parameter-contexts-for : boolean? boolean? -> list?
;;   Add the import and actual printing probes to module programs.
(define (boolean-parameter-contexts-for native? module?)
  (append (boolean-parameter-cases-for (and module? (not native?)))
          (if module? boolean-parameter-module-cases '())))

;; write-source! : path? boolean? boolean? -> void?
;;   Emit identical observations; only native fixnum classification uses an oracle.
(define (write-source! path native? module?)
  (define ordinary-module? (and module? (not native?)))
  (call-with-output-file path
    (lambda (out)
      (cond [native? (displayln "#lang racket/base" out)]
            [module? (displayln "#lang webracket/base" out)])
      ;; Keep the full set of observations within Wasm engine function-size limits.
      (define probe-chunks
        (for/list ([chunk (in-slice 128 (in-list probes))] [index (in-naturals)])
          (cons (string->symbol (format "observe-primitives-~a" index))
                (for/list ([probe (in-list chunk)]
                           #:when (observe-primitive? (semantic-probe-name probe) ordinary-module?))
                  (probe-expression probe native?)))))
      (define single-results-expression
        `(list ,@(for/list ([row (in-list (single-result-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define boolean-results-expression
        `(list ,@(for/list ([row (in-list (boolean-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define fold-results-expression
        `(list ,@(for/list ([row (in-list (fold-cases-for native? module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define discard-results-expression
        `(list ,@(for/list ([row (in-list (append discard-cases (if module? module-discard-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define count-results-expression
        `(list ,@(for/list ([row (in-list (recursive-count-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define identity-results-expression
        `(list ,@(for/list ([row (in-list (append values-identity-cases (if module? module-values-identity-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define repeatability-results-expression
        `(list ,@(for/list ([row (in-list (repeatability-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define fixnum-repeatability-results-expression
        `(list ,@(for/list ([row (in-list (append fixnum-repeatability-cases (if module? module-fixnum-repeatability-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define mutability-results-expression
        `(list ,@(for/list ([row (in-list (append result-mutability-cases (if module? module-result-mutability-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define predicate-results-expression
        `(list ,@(for/list ([row (in-list (append make-vector-predicate-cases (if module? module-make-vector-predicate-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define box-predicate-results-expression
        `(list ,@(for/list ([row (in-list (append box-predicate-cases (if module? module-box-predicate-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define box-mutability-results-expression
        `(list ,@(for/list ([row (in-list (append box-mutability-cases (if module? module-box-mutability-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define box-kind-results-expression
        `(list ,@(for/list ([row (in-list (append box-kind-predicate-cases (if module? module-box-kind-predicate-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define immutable-box-results-expression
        `(list ,@(for/list ([row (in-list (append box-immutable-predicate-cases (if module? module-box-immutable-predicate-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define vector-results-expression
        `(list ,@(for/list ([row (in-list (append vector-predicate-cases (if module? module-vector-predicate-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define constructor-results-expression
        `(list ,@(for/list ([row (in-list (append constructor-predicate-cases
                                                  (if module? module-constructor-predicate-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define constructor-calls-expression
        `(list ,@(for/list ([row (in-list (append constructor-single-result-cases
                                                  (if module? module-constructor-single-result-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define unary-predicate-expression
        `(list ,@(for/list ([row (in-list (append unary-predicate-cases
                                                  (if module? module-unary-predicate-cases '())))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define collection-results-expression
        `(list ,@(for/list ([row (in-list (collection-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define pair-selector-results-expression
        `(list ,@(for/list ([row (in-list (pair-selector-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define hash-results-expression
        `(list ,@(for/list ([row (in-list (hash-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define unicode-results-expression
        `(list ,@(for/list ([row (in-list (unicode-cases-for native? module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define numeric-results-expression
        `(list ,@(for/list ([row (in-list (numeric-predicate-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define numeric-operation-results-expression
        `(list ,@(for/list ([row (in-list (numeric-operation-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define elementary-math-results-expression
        `(list ,@(for/list ([row (in-list (elementary-math-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define fixnum-results-expression
        `(list ,@(for/list ([row (in-list (fixnum-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define flonum-results-expression
        `(list ,@(for/list ([row (in-list (flonum-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define text-results-expression
        `(list ,@(for/list ([row (in-list (text-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define port-results-expression
        `(list ,@(for/list ([row (in-list (port-cases-for native? module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define bulk-port-results-expression
        `(list ,@(for/list ([row (in-list (bulk-port-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define path-results-expression
        `(list ,@(for/list ([row (in-list (path-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define treelist-results-expression
        `(list ,@(for/list ([row (in-list (treelist-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define vector-operation-results-expression
        `(list ,@(for/list ([row (in-list (vector-operation-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define hash-traversal-results-expression
        `(list ,@(for/list ([row (in-list (hash-traversal-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define exception-results-expression
        `(list ,@(for/list ([row (in-list (exception-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define source-location-results-expression
        `(list ,@(for/list ([row (in-list (source-location-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define structure-results-expression
        `(list ,@(for/list ([row (in-list (structure-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define procedure-results-expression
        `(list ,@(for/list ([row (in-list (procedure-cases-for module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define date-time-results-expression
        `(list ,@(for/list ([row (in-list (date-time-cases-for native?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define boolean-parameter-results-expression
        `(list ,@(for/list ([row (in-list (boolean-parameter-contexts-for native? module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define dynamic-parameter-results-expression
        `(list ,@(for/list ([row (in-list (dynamic-parameter-contexts-for native? module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define runtime-resource-results-expression
        `(list ,@(for/list ([row (in-list (runtime-resource-contexts-for native? module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define synchronization-results-expression
        `(list ,@(for/list ([row (in-list (synchronization-contexts-for native? module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define arity-catalog-results-expression
        `(list ,@(for/list ([row (in-list (arity-catalog-cases-for native? module?))])
                   `(list ',(car row) (observe-single-result (lambda () ,(cadr row)))))))
      (define forms
        (append
         (if module? module-imports '())
         (if module? reviewed-single-result-imports '())
         (if module? positional-predicate-imports '())
         (if module? unary-predicate-imports '())
         (if module? typed-comparison-imports '())
         (if module? arithmetic-imports '())
         (if module? pair-list-imports '())
         (if module? (list-call-imports native?) '())
         (if module? comparison-call-imports '())
         (if module? pair-selector-imports '())
         (if module? hash-operation-imports '())
         (if module? unicode-imports '())
         (if module? (numeric-predicate-imports native?) '())
         (if module? numeric-operation-imports '())
         (if module? elementary-math-imports '())
         (if module? fixnum-imports '())
         (if module? flonum-imports '())
         (if module? text-imports '())
         (if module? port-imports '())
         (if module? bulk-port-imports '())
         (if module? path-imports '())
         (cond [native? treelist-native-imports] [module? treelist-imports] [else '()])
         (cond [native? native-vector-operation-imports] [module? vector-operation-imports] [else '()])
         (cond [native? native-hash-traversal-imports] [module? hash-traversal-imports] [else '()])
         (cond [native? native-exception-imports] [module? exception-imports] [else '()])
         (cond [native? native-source-location-imports] [module? source-location-imports] [else '()])
         (if module? structure-imports '())
         (cond [native? native-procedure-imports] [module? procedure-imports]
               [else '((define core-apply apply) (define core-compose compose) (define core-compose1 compose1))])
         (cond [native? native-date-time-imports] [module? date-time-imports] [else '()])
         (if module? boolean-parameter-module-imports '())
         (if module? dynamic-parameter-module-imports '())
         (cond [native? runtime-resource-native-imports] [module? runtime-resource-imports] [else '()])
         (if module? '((require (only-in racket/base [sync/timeout renamed-sync-timeout]))) '())
         (if module? (mutability-predicate-imports native?) '())
         (if module?
             `((require (only-in ,(if native? 'racket/vector 'webracket/primitives) vector-copy)
                        (only-in racket/base [unbox renamed-unbox] [bytes-ref renamed-bytes-ref]
                                 [vector-copy! renamed-vector-copy!])))
             '())
         (if module? (constructor-case-imports native?) '())
         (if module?
             `((require (only-in ,(if native? 'racket/mutability 'webracket/primitives)
                                mutable-vector? immutable-vector? mutable-box? immutable-box?
                                mutable-hash? immutable-hash?
                                [mutable-box? renamed-mutable-box?] [immutable-box? renamed-immutable-box?]
                                [mutable-vector? renamed-mutable-vector?] [immutable-vector? renamed-immutable-vector?])))
             '())
         (if module? '((require (only-in racket/bool boolean=? symbol=?))) '())
         (list (if native?
                   '(define (target-fixnum-under-test n)
                      (and (exact-integer? n) (<= (- (expt 2 29)) n (sub1 (expt 2 29)))))
                   '(define target-fixnum-under-test fixnum?)))
         observation-definitions
         (for/list ([chunk (in-list probe-chunks)])
           `(define (,(car chunk)) (list ,@(cdr chunk))))
         (list `(displayln
                 (list (append ,@(for/list ([chunk (in-list probe-chunks)]) `(,(car chunk))))
                       ,witness-expression ,bootstrap-binding-expression
                       ,(if module? module-binding-expression ''module-free) ,(arity-expression ordinary-module?)
                       ,single-results-expression ,boolean-results-expression ,fold-results-expression
                       ,discard-results-expression ,count-results-expression ,identity-results-expression
                       ,repeatability-results-expression ,fixnum-repeatability-results-expression
                       ,mutability-results-expression ,predicate-results-expression ,box-predicate-results-expression
                       ,box-mutability-results-expression ,box-kind-results-expression ,immutable-box-results-expression
                       ,vector-results-expression ,constructor-results-expression ,constructor-calls-expression
                       ,unary-predicate-expression ,collection-results-expression ,pair-selector-results-expression
                       ,hash-results-expression ,unicode-results-expression ,numeric-results-expression
                       ,numeric-operation-results-expression ,elementary-math-results-expression
                       ,fixnum-results-expression ,flonum-results-expression ,text-results-expression
                       ,port-results-expression ,bulk-port-results-expression ,path-results-expression
                       ,treelist-results-expression ,vector-operation-results-expression
                       ,hash-traversal-results-expression ,exception-results-expression
                       ,source-location-results-expression ,structure-results-expression
                       ,procedure-results-expression ,date-time-results-expression
                       ,boolean-parameter-results-expression ,dynamic-parameter-results-expression
                       ,runtime-resource-results-expression ,synchronization-results-expression
                       ,arity-catalog-results-expression)))))
      (for ([form (in-list forms)]) (write form out) (newline out)))))

;; expected-wasm-observation : datum? -> datum?
;;   Preserve the native oracle with the documented target-specific results.
(define (expected-wasm-observation native)
  (match native
    [`(observation ,id string-append ,style () () #t () ,result)
     (check-equal? result '(returned (((any string mutable-string) (string))) (())) (~a id))
     `(observation ,id string-append ,style () () #t ()
                   (returned (((any string immutable-string) (string))) (())))]
    [`(observation ,(and id (or 'equal-always?-4-direct 'equal-always?-4-indirect))
                   equal-always? ,style ,before ,after #t () ,result)
     ;; The target's structural equal-always? currently omits immutable hashes.
     ;; Record the known truth-value difference while checking the boolean proof.
     (check-equal? result '(returned (((any boolean) #t)) ((#f #f))) (~a id))
     `(observation ,id equal-always? ,style ,before ,after #t ()
                   (returned (((any boolean false) #f)) ((#f #f))))]
    [_ (bulk-port-wasm-observation
        (port-wasm-observation (text-wasm-observation (numeric-operation-wasm-observation native))))]))

;; validate-output! : string? string? boolean? boolean? -> void?
;;   Check coverage, native agreement, metadata claims, bindings, and extra output.
(define (validate-output! label output native? module?)
  (define in (open-input-string output))
  (define ordinary-module? (and module? (not native?)))
  (match-define
    (list observations witnesses lexical imports arities single-results boolean-results fold-results discard-results
          count-results identity-results repeatability-results fixnum-repeatability-results mutability-results
          predicate-results box-predicate-results box-mutability-results box-kind-results immutable-box-results
          vector-results constructor-results constructor-calls unary-predicate-results collection-results pair-selector-results
          hash-results unicode-results numeric-results numeric-operation-results elementary-math-results
          fixnum-results flonum-results text-results port-results bulk-port-results path-results
          treelist-results vector-operation-results hash-traversal-results exception-results source-location-results
          structure-results procedure-results date-time-results boolean-parameter-results dynamic-parameter-results
          runtime-resource-results synchronization-results arity-catalog-results)
    (read in))
  ;; Both CLI forms use the bootstrap top-level printer with these flags.
  (check-equal? (port->string in) (if native? "\n" "\n#<void>\n") label)
  (check-equal? (map cadr observations)
                (for/list ([probe (in-list probes)]
                           #:when (observe-primitive? (semantic-probe-name probe) ordinary-module?))
                  (semantic-probe-id probe)) label)
  (check-equal? (sort (remove-duplicates (map caddr observations)) symbol<?)
                (sort (for/list ([entry (in-list value-probe-entries)]
                                 #:when (observe-primitive? (primitive-semantics-name entry) ordinary-module?))
                        (primitive-semantics-name entry)) symbol<?))
  (check-equal? (map car witnesses) '(vector-read box-fresh port-read port-setter-scope))
  (check-equal? lexical '(local-not local-fixnum (7 7) (#t shadow)))
  (check-equal? imports (if module? '(#t #t (1 2) foreign-not foreign-fixnum (7 7) arity (returned 17) arity
                                     (returned #t) (returned #t) contract contract) 'module-free))
  (check-equal? single-results (map (lambda (row) (list (car row) (caddr row))) (single-result-cases-for module?)) label)
  (printf "~a single-result contexts: ~s\n" label single-results)
  (check-equal? boolean-results (map (lambda (row) (list (car row) (caddr row))) (boolean-cases-for module?)) label)
  (printf "~a boolean-result contexts: ~s\n" label boolean-results)
  (check-equal? fold-results (map (lambda (row) (list (car row) (caddr row))) (fold-cases-for native? module?)) label)
  (printf "~a constant-fold contexts: ~s\n" label fold-results)
  (check-equal? discard-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (append discard-cases (if module? module-discard-cases '()))) label)
  (printf "~a unused-predicate contexts: ~s\n" label discard-results)
  (check-equal? count-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (recursive-count-cases-for module?)) label)
  (printf "~a recursive result-count contexts: ~s\n" label count-results)
  (check-equal? identity-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (append values-identity-cases (if module? module-values-identity-cases '()))) label)
  (printf "~a unary-values-identity contexts: ~s\n" label identity-results)
  (check-equal? repeatability-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (repeatability-cases-for module?)) label)
  (printf "~a comparison-repeatability contexts: ~s\n" label repeatability-results)
  (check-equal? fixnum-repeatability-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (append fixnum-repeatability-cases (if module? module-fixnum-repeatability-cases '()))) label)
  (printf "~a fixnum-repeatability contexts: ~s\n" label fixnum-repeatability-results)
  (check-equal? mutability-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (append result-mutability-cases (if module? module-result-mutability-cases '()))) label)
  (printf "~a make-vector result-mutability contexts: ~s\n" label mutability-results)
  (check-equal? predicate-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (append make-vector-predicate-cases (if module? module-make-vector-predicate-cases '()))) label)
  (printf "~a make-vector predicate contexts: ~s\n" label predicate-results)
  (check-equal? box-predicate-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (append box-predicate-cases (if module? module-box-predicate-cases '()))) label)
  (printf "~a box predicate contexts: ~s\n" label box-predicate-results)
  (check-equal? box-mutability-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (append box-mutability-cases (if module? module-box-mutability-cases '()))) label)
  (printf "~a box mutability contexts: ~s\n" label box-mutability-results)
  (check-equal? box-kind-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (append box-kind-predicate-cases (if module? module-box-kind-predicate-cases '()))) label)
  (printf "~a box kind predicate contexts: ~s\n" label box-kind-results)
  (check-equal? immutable-box-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (append box-immutable-predicate-cases (if module? module-box-immutable-predicate-cases '()))) label)
  (printf "~a box-immutable predicate contexts: ~s\n" label immutable-box-results)
  (check-equal? vector-results
                (map (lambda (row) (list (car row) (caddr row)))
                     (append vector-predicate-cases (if module? module-vector-predicate-cases '()))) label)
  (printf "~a vector predicate contexts: ~s\n" label vector-results)
  (define constructor-cases
    (append constructor-predicate-cases (if module? module-constructor-predicate-cases '())))
  (check-equal? (map car constructor-results) (map car constructor-cases) label)
  (for ([actual (in-list constructor-results)] [row (in-list constructor-cases)])
    (check-equal? actual (list (car row) (caddr row)) (format "~a ~a" label (car row))))
  (printf "~a remaining constructor predicate contexts: ~a\n" label (length constructor-results))
  (define call-cases
    (append constructor-single-result-cases (if module? module-constructor-single-result-cases '())))
  (check-equal? (map car constructor-calls) (map car call-cases) label)
  (for ([actual (in-list constructor-calls)] [row (in-list call-cases)])
    (check-equal? actual (list (car row) (caddr row)) (format "~a ~a" label (car row))))
  (printf "~a constructor call contexts: ~a\n" label (length constructor-calls))
  (define unary-cases
    (append unary-predicate-cases (if module? module-unary-predicate-cases '())))
  (check-equal? (map car unary-predicate-results) (map car unary-cases) label)
  (for ([actual (in-list unary-predicate-results)] [row (in-list unary-cases)])
    (check-equal? actual (list (car row) (caddr row)) (format "~a ~a" label (car row))))
  (printf "~a unary predicate contexts: ~a\n" label (length unary-predicate-results))
  (define collection-cases (collection-cases-for module?))
  (check-equal? (map car collection-results) (map car collection-cases) label)
  (for ([actual (in-list collection-results)] [row (in-list collection-cases)])
    (check-equal? actual (list (car row) (caddr row)) (format "~a ~a" label (car row))))
  (printf "~a collection contexts: ~s\n" label collection-results)
  (define pair-selector-cases (pair-selector-cases-for module?))
  (check-equal? (map car pair-selector-results) (map car pair-selector-cases) label)
  (for ([actual (in-list pair-selector-results)] [row (in-list pair-selector-cases)])
    (check-equal? actual (list (car row) (caddr row)) (format "~a ~a" label (car row))))
  (printf "~a pair selector contexts: ~s\n" label pair-selector-results)
  (define hash-cases (hash-cases-for module?))
  (check-equal? (map car hash-results) (map car hash-cases) label)
  (for ([actual (in-list hash-results)] [row (in-list hash-cases)])
    (check-equal? actual (list (car row) (caddr row)) (format "~a ~a" label (car row))))
  (printf "~a hash operation contexts: ~s\n" label hash-results)
  (check-equal? unicode-results
                (map (lambda (row) (list (car row) (caddr row))) (unicode-cases-for native? module?)) label)
  (printf "~a Unicode contexts: ~s\n" label unicode-results)
  (check-equal? numeric-results
                (map (lambda (row) (list (car row) (caddr row))) (numeric-predicate-cases-for module?)) label)
  (printf "~a numeric predicate contexts: ~s\n" label numeric-results)
  (check-equal? numeric-operation-results
                (map (lambda (row) (list (car row) (caddr row))) (numeric-operation-cases-for module?)) label)
  (printf "~a numeric operation contexts: ~s\n" label numeric-operation-results)
  (check-equal? elementary-math-results
                (map (lambda (row) (list (car row) (caddr row))) (elementary-math-cases-for module?)) label)
  (printf "~a elementary math contexts: ~s\n" label elementary-math-results)
  (check-equal? fixnum-results
                (map (lambda (row) (list (car row) (caddr row))) (fixnum-cases-for module?)) label)
  (printf "~a fixnum contexts: ~s\n" label fixnum-results)
  (check-equal? flonum-results
                (map (lambda (row) (list (car row) (caddr row))) (flonum-cases-for module?)) label)
  (printf "~a flonum contexts: ~s\n" label flonum-results)
  (check-equal? text-results
                (map (lambda (row) (list (car row) (caddr row))) (text-cases-for module?)) label)
  (printf "~a text contexts: ~s\n" label text-results)
  (check-equal? port-results
                (map (lambda (row) (list (car row) (caddr row))) (port-cases-for native? module?)) label)
  (printf "~a port contexts: ~s\n" label port-results)
  (check-equal? bulk-port-results
                (map (lambda (row) (list (car row) (caddr row))) (bulk-port-cases-for module?)) label)
  (printf "~a bulk port contexts: ~s\n" label bulk-port-results)
  (check-equal? path-results
                (map (lambda (row) (list (car row) (caddr row))) (path-cases-for module?)) label)
  (printf "~a path contexts: ~s\n" label path-results)
  (check-equal? treelist-results
                (map (lambda (row) (list (car row) (caddr row))) (treelist-cases-for module?)) label)
  (printf "~a treelist contexts: ~s\n" label treelist-results)
  (check-equal? vector-operation-results
                (map (lambda (row) (list (car row) (caddr row))) (vector-operation-cases-for module?)) label)
  (printf "~a vector operation contexts: ~s\n" label vector-operation-results)
  (check-equal? hash-traversal-results
                (map (lambda (row) (list (car row) (caddr row))) (hash-traversal-cases-for module?)) label)
  (printf "~a hash traversal contexts: ~s\n" label hash-traversal-results)
  (check-equal? exception-results
                (map (lambda (row) (list (car row) (caddr row))) (exception-cases-for module?)) label)
  (printf "~a exception contexts: ~s\n" label exception-results)
  (check-equal? source-location-results
                (map (lambda (row) (list (car row) (caddr row))) (source-location-cases-for module?)) label)
  (printf "~a source location and syntax contexts: ~s\n" label source-location-results)
  (check-equal? structure-results
                (map (lambda (row) (list (car row) (caddr row))) (structure-cases-for module?)) label)
  (printf "~a structure contexts: ~s\n" label structure-results)
  (check-equal? procedure-results
                (map (lambda (row) (list (car row) (caddr row))) (procedure-cases-for module?)) label)
  (printf "~a procedure and arity contexts: ~s\n" label procedure-results)
  (check-equal? date-time-results
                (map (lambda (row) (list (car row) (caddr row))) (date-time-cases-for native?)) label)
  (printf "~a date and time contexts: ~s\n" label date-time-results)
  (check-equal? boolean-parameter-results
                (map (lambda (row) (list (car row) (caddr row))) (boolean-parameter-contexts-for native? module?)) label)
  (printf "~a boolean policy contexts: ~s\n" label boolean-parameter-results)
  (check-equal? dynamic-parameter-results
                (map (lambda (row) (list (car row) (caddr row))) (dynamic-parameter-contexts-for native? module?)) label)
  (printf "~a dynamic parameter contexts: ~s\n" label dynamic-parameter-results)
  (check-equal? runtime-resource-results
                (map (lambda (row) (list (car row) (caddr row))) (runtime-resource-contexts-for native? module?)) label)
  (printf "~a runtime resource contexts: ~s\n" label runtime-resource-results)
  (check-equal? synchronization-results
                (map (lambda (row) (list (car row) (caddr row))) (synchronization-contexts-for native? module?)) label)
  (printf "~a synchronization contexts: ~s\n" label synchronization-results)
  (check-equal? arity-catalog-results
                (map (lambda (row) (list (car row) (caddr row))) (arity-catalog-cases-for native? module?)) label)
  (printf "~a arity catalog contexts: ~s\n" label arity-catalog-results)
  (cond
    [native? (set! native-observations observations) (set! native-witnesses witnesses)]
    [else
     (check-not-false native-observations)
     ;; Report individual counterexamples instead of obscuring one mismatch in
     ;; hundreds of otherwise equal records.
     (define expected-observations
       (filter (lambda (row) (observe-primitive? (caddr row) ordinary-module?)) native-observations))
     (for ([actual (in-list observations)] [expected (in-list expected-observations)])
       (check-equal? (unicode-comparable-observation actual)
                     (unicode-comparable-observation (expected-wasm-observation expected))
                     (format "~a ~a" label (cadr actual))))
     (check-equal? witnesses native-witnesses label)])
  (check-equal? arities
                (append '((#f #t #f #f #f) (#f #t #f #f #f) (#f #f #t #f #f)
                          (#f #t #t #f #f) (#f #t #f #f #f) (#t #t #t #t #t)
                          (#f #f #t #f #f) (#t #t #f #f #f) (#f #t #f #f #f) (#t #t #t #t #t)
                          (#t #t #t #t #t) (#f #t #f #f #f)
                          (#t #t #t #t #t) (#f #t #t #f #f) (#f #t #f #f #f) (#f #t #f #f #f)
                          (#t #t #t #t #t) (#f #t #f #f #f) (#f #t #f #f #f)
                          (#t #t #t #t #t) (#f #t #t #f #f) (#f #t #f #f #f))
                        (make-list (length unary-predicate-names) '(#f #t #f #f #f))
                        typed-count-arity-checks arithmetic-arity-checks pair-list-arity-checks
                        list-call-arity-checks comparison-arity-checks collection-arity-checks pair-selector-arity-checks
                        mutability-predicate-arity-checks hash-operation-arity-checks unicode-arity-checks
                        (numeric-predicate-arity-checks ordinary-module?) numeric-operation-arity-checks
                        elementary-math-arity-checks fixnum-arity-checks flonum-arity-checks
                        text-arity-checks port-arity-checks bulk-port-arity-checks path-arity-checks treelist-arity-checks
                        vector-operation-arity-checks hash-traversal-arity-checks exception-arity-checks
                        source-location-arity-checks structure-arity-checks procedure-arity-checks
                        date-time-arity-checks (boolean-parameter-arity-checks ordinary-module?)
                        (dynamic-parameter-arity-checks ordinary-module?)
                        runtime-resource-arity-checks synchronization-arity-checks) label)
  (define failures (validate-semantic-observations primitive-semantics-entries observations witnesses evaluators))
  (check-equal? failures '() label)
  (define returned (count (lambda (row) (eq? (car (last row)) 'returned)) observations))
  (define raised (- (length observations) returned))
  (set! validations (cons (hasheq 'case label 'observations (length observations)
                                'returned returned 'raised raised 'witnesses (length witnesses)
                                'firstClassArityChecks (* 5 (length arities))
                                'singleResultChecks (length single-results)
                                'booleanResultChecks (length boolean-results)
                                'constantFoldChecks (length fold-results)
                                'discardChecks (length discard-results)
                                'resultCountChecks (length count-results)
                                'valuesIdentityChecks (length identity-results)
                                'repeatabilityChecks (length repeatability-results)
                                'fixnumRepeatabilityChecks (length fixnum-repeatability-results)
                                'resultMutabilityChecks (length mutability-results)
                                'resultPredicateChecks (length predicate-results)
                                'boxPredicateChecks (length box-predicate-results)
                                'boxMutabilityChecks (length box-mutability-results)
                                'boxKindPredicateChecks (length box-kind-results)
                                'boxImmutablePredicateChecks (length immutable-box-results)
                                'vectorPredicateChecks (length vector-results)
                                'constructorPredicateChecks (length constructor-results)
                                'constructorCallChecks (length constructor-calls)
                                'unaryPredicateChecks (length unary-predicate-results)
                                'collectionChecks (length collection-results)
                                'pairSelectorChecks (length pair-selector-results)
                                'hashOperationChecks (length hash-results)
                                'unicodeChecks (length unicode-results)
                                'numericPredicateChecks (length numeric-results)
                                'numericOperationChecks (length numeric-operation-results)
                                'elementaryMathChecks (length elementary-math-results)
                                'fixnumChecks (length fixnum-results)
                                'flonumChecks (length flonum-results)
                                'textChecks (length text-results)
                                'portChecks (length port-results)
                                'bulkPortChecks (length bulk-port-results)
                                'pathChecks (length path-results)
                                'treelistChecks (length treelist-results)
                                'vectorOperationChecks (length vector-operation-results)
                                'hashTraversalChecks (length hash-traversal-results)
                                'exceptionChecks (length exception-results)
                                'sourceLocationChecks (length source-location-results)
                                'structureChecks (length structure-results)
                                'procedureChecks (length procedure-results)
                                'dateTimeChecks (length date-time-results)
                                'booleanParameterChecks (length boolean-parameter-results)
                                'dynamicParameterChecks (length dynamic-parameter-results)
                                'runtimeResourceChecks (length runtime-resource-results)
                                'synchronizationChecks (length synchronization-results)
                                'arityCatalogChecks (length arity-catalog-results)
                                'metadataFailures (length failures)) validations))
  (printf "~a: ~a observations (~a returned, ~a raised), ~a state/identity witnesses, ~a first-class arity checks; metadata failures ~a\n"
          label (length observations) returned raised (length witnesses) (* 5 (length arities)) (length failures)))

;; reparse : primitive-semantics? -> primitive-semantics?
;;   Pass every negative control through the real schema parser before validation.
(define (reparse entry)
  (define clauses
    `([binding ,(primitive-semantics-binding entry)]
      [signatures
       ,@(for/list ([signature (in-list (primitive-semantics-signatures entry))])
           (define rest (primitive-signature-rest signature))
           (define final (primitive-signature-last signature))
           (define behavior (primitive-signature-behavior signature))
           (define effects (primitive-behavior-effects behavior))
           `(,(append (for/list ([arg (in-list (primitive-signature-arguments signature))])
                        (list (primitive-argument-name arg) (primitive-argument-type arg)))
                      (if rest (list '#:rest (list (primitive-argument-name rest) (primitive-argument-type rest))) '())
                      (if final (list '#:last (list (primitive-argument-name final) (primitive-argument-type final))) '()))
             -> ,(primitive-signature-results signature)
             [requires ,@(primitive-signature-requirements signature)]
             [effects ,@(if (list? effects) effects (list effects))]
             [allocation ,(primitive-behavior-allocation behavior)]
             [raises ,(primitive-behavior-raises behavior)]
             [termination ,(primitive-behavior-termination behavior)]
             [fold ,(primitive-behavior-fold behavior)]))]
      ,@(if (eq? (primitive-semantics-predicate entry) 'unknown) '()
            `([predicate ,(primitive-semantics-predicate entry)]))
      [rewrites ,@(primitive-semantics-rewrites entry)]
      [approvals ,@(primitive-semantics-approvals entry)]
      [lowering ,(primitive-semantics-lowering entry)]
      [notes ,@(primitive-semantics-notes entry)]))
  (parse-primitive-semantics (primitive-semantics-name entry) clauses))

;; check-false-claim : symbol? symbol? procedure? -> void?
;;   Require a counterexample to a structurally valid but semantically false entry.
(define (check-false-claim name property transform)
  (define entries
    (for/list ([entry (in-list primitive-semantics-entries)])
      (reparse (if (eq? name (primitive-semantics-name entry)) (transform entry) entry))))
  (define failures (validate-semantic-observations entries native-observations native-witnesses evaluators))
  (check-true (ormap (lambda (failure) (and (eq? name (semantic-failure-name failure))
                                         (eq? property (semantic-failure-property failure)))) failures)
              (format "mutant ~s ~s should fail: ~s" name property failures))
  (printf "rejected false ~a ~a claim: ~s\n" name property (and (pair? failures) (car failures))))

;; change-signatures : primitive-semantics? procedure? -> primitive-semantics?
;;   Change only test-local signature records without touching the live table.
(define (change-signatures entry transform)
  (struct-copy primitive-semantics entry
               [signatures (map transform (primitive-semantics-signatures entry))]))

;; change-behavior : primitive-semantics? procedure? -> primitive-semantics?
;;   Build a test-local behavior mutation for all signatures of one entry.
(define (change-behavior entry transform)
  (change-signatures entry
    (lambda (signature) (struct-copy primitive-signature signature
                                    [behavior (transform (primitive-signature-behavior signature))]))))

(display-to-file
 "#lang racket/base\n(require (only-in racket/base [values core-values]))\n(provide not fixnum? values box vector-ref make-string)\n(define (not x y) 'foreign-not)\n(define (fixnum? x) 'foreign-fixnum)\n(define (values x) (list x x))\n(define (box x) (core-values x x))\n(define (vector-ref v i) (core-values 7 8))\n(define (make-string n fill) (core-values n fill))\n"
 (build-path work "provider.rkt"))
(display-to-file
 "#lang racket/base\n(provide not fixnum? calls)\n(define calls 0)\n(define (not value) (set! calls (add1 calls)) (values value value))\n(define (fixnum? value) (set! calls (add1 calls)) (values value value))\n"
 (build-path work "discard-provider.rkt"))
(display-to-file
 "#lang racket/base\n(require (only-in racket/base [values core-values]))\n(provide values calls)\n(define calls 0)\n(define (values . args) (set! calls (add1 calls)) (core-values 'left 'right))\n"
 (build-path work "count-provider.rkt"))
(define native (build-path work "native.rkt"))
(display-to-file
 "#lang racket/base\n(provide not calls fixnum? fixnum-calls boolean? boolean-calls)\n(define calls 0)\n(define fixnum-calls 0)\n(define boolean-calls 0)\n(define (not value) (set! calls (add1 calls)) (= (modulo calls 2) 0))\n(define (fixnum? value) (set! fixnum-calls (add1 fixnum-calls)) (= (modulo fixnum-calls 2) 0))\n(define (boolean? value) (set! boolean-calls (add1 boolean-calls)) (= (modulo boolean-calls 2) 1))\n"
 (build-path work "repeat-provider.rkt"))
(define bootstrap (build-path work "bootstrap.rkt"))
(display-to-file
 "#lang racket/base\n(provide vector? mutable-vector? immutable-vector? calls)\n(define calls 0)\n(define (vector? value) (set! calls (add1 calls)) 'foreign-predicate)\n(define mutable-vector? vector?)\n(define immutable-vector? vector?)\n"
 (build-path work "predicate-provider.rkt"))
(display-to-file
 "#lang racket/base\n(provide box box? calls)\n(define calls 0)\n(define (box value) (set! calls (add1 calls)) (vector value))\n(define (box? value) (set! calls (add1 calls)) 'foreign-predicate)\n"
 (build-path work "box-provider.rkt"))
(display-to-file
 "#lang racket/base\n(provide box immutable? calls)\n(define calls 0)\n(define (box value) (set! calls (add1 calls)) (box-immutable value))\n(define (immutable? value) (set! calls (add1 calls)) 'foreign-predicate)\n"
 (build-path work "box-mutability-provider.rkt"))
(display-to-file
 "#lang racket/base\n(provide box mutable-box? immutable-box? calls)\n(define calls 0)\n(define (box value) (set! calls (add1 calls)) (box-immutable value))\n(define (mutable-box? value) (set! calls (add1 calls)) 'foreign-predicate)\n(define (immutable-box? value) (set! calls (add1 calls)) 'foreign-predicate)\n"
 (build-path work "box-kind-provider.rkt"))
(display-to-file
 "#lang racket/base\n(provide make-vector calls)\n(define calls 0)\n(define (make-vector n) (set! calls (add1 calls)) (vector-immutable n))\n"
 (build-path work "mutability-provider.rkt"))
(define module-source (build-path work "module.rkt"))
(display-to-file
 "#lang racket/base\n(provide add1)\n(define (add1 value) 5.0)\n"
 (build-path work "arithmetic-provider.rkt"))
(display-to-file
 "#lang racket/base\n(provide cons pair?)\n(define (cons a d) 'foreign)\n(define (pair? v) 'foreign)\n"
 (build-path work "pair-list-provider.rkt"))
(display-to-file
 "#lang racket/base\n(provide box-immutable box? immutable? mutable-box? immutable-box? calls)\n(define calls 0)\n(define (box-immutable value) (set! calls (add1 calls)) (box value))\n(define (foreign-predicate value) (set! calls (add1 calls)) 'foreign-predicate)\n(define box? foreign-predicate)\n(define immutable? foreign-predicate)\n(define mutable-box? foreign-predicate)\n(define immutable-box? foreign-predicate)\n"
 (build-path work "immutable-box-provider.rkt"))
(display-to-file
 "#lang racket/base\n(provide vector vector? immutable? mutable-vector? immutable-vector? calls)\n(define calls 0)\n(define (vector . elements) (set! calls (add1 calls)) (apply vector-immutable elements))\n(define (foreign-predicate value) (set! calls (add1 calls)) 'foreign-predicate)\n(define vector? foreign-predicate)\n(define immutable? foreign-predicate)\n(define mutable-vector? foreign-predicate)\n(define immutable-vector? foreign-predicate)\n"
 (build-path work "vector-provider.rkt"))
(display-to-file constructor-provider-source (build-path work "constructor-provider.rkt"))
(display-to-file
 "#lang racket/base\n(require (only-in racket/base [pair? core-pair?]))\n(provide pair? core-pair? calls)\n(define calls 0)\n(define (pair? value) (set! calls (add1 calls)) (values value value))\n"
 (build-path work "unary-predicate-provider.rkt"))
(write-source! native #t #t)
(write-source! bootstrap #f #f)
(write-source! module-source #f #t)

(test-case "native observations and the independent target-range oracle"
  (validate-output! "native" (invoke! "native" (find-system-path 'exec-file) (list "-y" native)) #t #t))

(test-case "structurally valid false metadata is rejected"
  (check-false-claim 'bytes->string/utf-8 'result-type
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values immutable-string)])))))
  (check-false-claim 'keyword<? 'result-type
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values keyword)])))))
  (check-false-claim 'flbit-field 'result-type
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values fixnum)])))))
  (check-false-claim 'fl>= 'result-type
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values flonum)])))))
  (check-false-claim 'fl->fx 'result-type
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values boolean)])))))
  (check-false-claim 'fx+ 'arity
    (lambda (entry)
      (struct-copy primitive-semantics
        (change-signatures entry
          (lambda (signature)
            (struct-copy primitive-signature signature [rest #f])))
        [lowering 'unknown])))
  (check-false-claim 'atan 'inputs
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (match (primitive-signature-arguments signature)
            [(list y x)
             (struct-copy primitive-signature signature
                          [arguments (list y (struct-copy primitive-argument x [type 'exact-integer]))])]
            [_ signature])))))
  (check-false-claim 'inexact-real? 'result-type
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values integer)])))))
  (for ([name (in-list numeric-operation-multiple-results)])
    (check-false-claim name 'results
      (lambda (entry)
        (change-signatures entry
          (lambda (signature)
            (struct-copy primitive-signature signature [results '(values number)]))))))
  (check-false-claim 'integer-sqrt 'result-type
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values real)])))))
  (check-false-claim 'bitwise-bit-set? 'result-type
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values exact-integer)])))))
  (check-false-claim 'even? 'inputs
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (match-define (list arg) (primitive-signature-arguments signature))
          (struct-copy primitive-signature signature
            [arguments (list (struct-copy primitive-argument arg [type 'exact-integer]))])))))
  (check-false-claim 'odd? 'result-type
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values integer)])))))
  (check-false-claim 'char-grapheme-step 'results
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values boolean)])))))
  (check-false-claim 'bytes-utf-8-length 'result-type
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values exact-nonnegative-integer)])))))
  (for ([name (in-list hash-lookup-primitives)])
    (check-false-claim name 'results
      (lambda (entry)
        (change-signatures entry
          (lambda (signature)
            (if (eq? (primitive-signature-results signature) 'unknown)
                (struct-copy primitive-signature signature [results '(values any)])
                signature))))))
  (check-false-claim 'hash-copy 'result-type
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (struct-copy primitive-signature signature [results '(values immutable-hash)])))))
  (check-false-claim 'hash-eq? 'inputs
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (match-define (list arg) (primitive-signature-arguments signature))
          (struct-copy primitive-signature signature
            [arguments (list (struct-copy primitive-argument arg [type 'box]))])))))
  (check-false-claim 'append 'inputs
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (define final (primitive-signature-last signature))
          (if final
              (struct-copy primitive-signature signature
                [last (struct-copy primitive-argument final [type 'list])])
              signature)))))
  (for ([entry (in-list primitive-semantics-entries)]) (check-equal? (reparse entry) entry))
  (check-false-claim 'values 'results
    (lambda (entry) (change-signatures entry
                     (lambda (signature) (struct-copy primitive-signature signature [results '(values any)])))))
  (check-false-claim 'not 'result-type
    (lambda (entry) (change-signatures entry
                     (lambda (signature) (struct-copy primitive-signature signature [results '(values number)])))))
  (check-false-claim 'not 'result-type
    (lambda (entry) (change-signatures entry
                     (lambda (signature) (struct-copy primitive-signature signature [results '(values mutable-box)])))))
  (check-false-claim 'box-immutable 'result-type
    (lambda (entry) (change-signatures entry
                     (lambda (signature) (struct-copy primitive-signature signature [results '(values mutable-box)])))))
  (check-false-claim 'vector 'result-type
    (lambda (entry) (change-signatures entry
                     (lambda (signature) (struct-copy primitive-signature signature [results '(values mutable-box)])))))
  (for ([row '((vector-immutable mutable-vector) (vector->immutable-vector mutable-vector)
               (string immutable-string) (make-string immutable-string) (string-copy immutable-string)
               (string->immutable-string mutable-string) (string-append-immutable mutable-string)
               (symbol->immutable-string mutable-string) (keyword->immutable-string mutable-string)
               (bytes immutable-bytes) (make-bytes immutable-bytes) (bytes->immutable-bytes mutable-bytes))])
    (check-false-claim (car row) 'result-type
      (lambda (entry) (change-signatures entry
                       (lambda (signature) (struct-copy primitive-signature signature [results (cons 'values (cdr row))]))))))
  (check-false-claim 'fixnum? 'fold
    (lambda (entry) (change-behavior entry
                     (lambda (behavior) (struct-copy primitive-behavior behavior [fold '(portable host-not)])))))
  (check-false-claim 'char? 'fold
    (lambda (entry) (change-behavior entry
                     (lambda (behavior) (struct-copy primitive-behavior behavior [fold '(portable host-boolean?)])))))
  (check-false-claim 'vector-ref 'effects
    (lambda (entry) (change-behavior entry
                     (lambda (behavior) (struct-copy primitive-behavior behavior [effects 'none])))))
  (check-false-claim 'box 'allocation
    (lambda (entry) (change-behavior entry
                     (lambda (behavior) (struct-copy primitive-behavior behavior [allocation '(fresh immutable)])))))
  (check-false-claim 'call-with-values 'effects
    (lambda (entry) (change-behavior entry
                     (lambda (behavior) (struct-copy primitive-behavior behavior [effects '((invoke producer))])))))
  (check-false-claim 'call-with-values 'raises
    (lambda (entry) (change-behavior entry
                     (lambda (behavior) (struct-copy primitive-behavior behavior [raises 'checks-only])))))
  (check-false-claim 'current-output-port 'effects
    (lambda (entry) (change-behavior entry
                     (lambda (behavior) (struct-copy primitive-behavior behavior [effects '((write parameters))])))))
  ;; Preserve the getter: independently reject the setter's original omission.
  (check-false-claim 'current-output-port 'effects
    (lambda (entry)
      (change-signatures entry
        (lambda (signature)
          (cond [(null? (primitive-signature-arguments signature)) signature]
                [else
                 (struct-copy primitive-signature signature
                   [behavior (struct-copy primitive-behavior (primitive-signature-behavior signature)
                               [effects '((write parameters))])])]))))))

(for* ([module? '(#f #t)] [runtime '("--split-runtime" "--no-split-runtime")] [simplify? '(#f #t)])
  (define label (format "~a-~a-simplify-~a" (if module? "module" "bootstrap") (substring runtime 2) simplify?))
  (define dest (build-path work label))
  (define source (if module? module-source bootstrap))
  (test-case label
    (dynamic-wind
      void
      (lambda ()
        (invoke! (string-append label "-compile") (find-system-path 'exec-file)
                 (append (list "-y" (build-path repo "webracket.rkt") "--node" "--no-stdlib"
                               "--no-io-format-provider" runtime "--runtime-provider-cache-dir" runtime-cache
                               "--dest" dest)
                         (if simplify? '("--enable-simplify") '()) (list source)))
        (define output (invoke! label (find-executable-path "node")
                                (list "--require" frozen-clock
                                      (build-path dest (if module? "module.js" "bootstrap.js")))))
        (validate-output! label output #f module?))
      (lambda () (when (directory-exists? dest) (delete-directory/files dest))))))

(test-case "host-backed flonum primitives use the current JavaScript method"
  (define source (build-path work "host-math.rkt"))
  (define hook (build-path work "host-math.cjs"))
  (display-to-file "(displayln (flasinh 1.0))\n" source)
  (display-to-file "Math.asinh = x => { console.log('host asinh received', x); return 42.25; };\n" hook)
  (for ([runtime '("--no-split-runtime" "--split-runtime")])
    (define label (string-append "host-math-" (substring runtime 2)))
    (define dest (build-path work label))
    (define driver (build-path dest "host-math.js"))
    (dynamic-wind
      void
      (lambda ()
        (invoke! (string-append label "-compile") (find-system-path 'exec-file)
                 (list "-y" (build-path repo "webracket.rkt") "--node" "--no-stdlib"
                       "--no-io-format-provider" runtime "--runtime-provider-cache-dir" runtime-cache
                       "--dest" dest source))
        (define node (find-executable-path "node"))
        (define baseline (invoke! label node (list driver)))
        (check-= (read (open-input-string baseline)) 0.881373587019543 1e-14)
        (define replacement (invoke! (string-append label "-replacement") node
                                     (list "--require" hook driver)))
        (check-equal? replacement "host asinh received 1\n42.25\n#<void>\n" label)
        (printf "~a before ~s after ~s\n" label baseline replacement))
      (lambda () (when (directory-exists? dest) (delete-directory/files dest))))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations (reverse operations) 'validations (reverse validations)
                                  'cases (length probes) 'browsers '()) out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
