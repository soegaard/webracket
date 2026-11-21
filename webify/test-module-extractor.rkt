#lang racket/base

(require rackunit
         racket/list
         racket/match
         racket/promise
         racket/string
         "../pkgs/webracket-lib/compiler/webify/module-analysis-cache.rkt"
         "../pkgs/webracket-lib/compiler/webify/provider-trials.rkt"
         "test-module-support.rkt")

;; demand-member? : symbol? (listof symbol?) demands [#:exact? boolean?] -> boolean?
;;   Check a demand by provider and export set, ignoring compiled export order.
(define (demand-member? module exports demands #:exact? [exact? #f]) ; Default allows compiled suffixes.
  (define (same-export? expected actual)
    (define expected-string (symbol->string expected))
    (define actual-string (symbol->string actual))
    (or (string=? expected-string actual-string)
        (and (not exact?)
             (or (regexp-match? (regexp (format "^~a[0-9]+[.][0-9]+$"
                                               (regexp-quote expected-string)))
                                actual-string)
                 (regexp-match? (regexp (format "^~a[.][0-9]+$"
                                               (regexp-quote expected-string)))
                                actual-string)))))
  (define (exports-match? actuals)
    (and (= (length exports) (length actuals))
         (andmap (lambda (expected)
                   (for/or ([actual (in-list actuals)])
                     (same-export? expected actual)))
                 exports)))
  (for/or ([demand (in-list demands)])
    (and (eq? module (webify-module-export-demand-module demand))
         (exports-match? (webify-module-export-demand-exports demand)))))

;; vector-direct-primitives : (listof symbol?)
;;   Kernel re-exports appear directly in the compiled body without linklet imports.
(define vector-direct-primitives
  '(vector*-append vector*-copy vector*-extend vector*-set/copy
    vector-append vector-copy vector-extend vector-set/copy))

;; expanded-value-provider-exports : symbol? (listof symbol?) [#:bindings-per-export exact-positive-integer?] -> (listof symbol?)
;;   Derive each value's provider bindings from host expansion, independently of extraction.
(define (expanded-value-provider-exports module exports
                                         #:bindings-per-export [binding-count 1]) ; Default: one binding per value.
  (parameterize ([current-namespace (make-base-namespace)])
    (namespace-require `(only ,module ,@exports))
    (define provider (module-path-index-resolve (module-path-index-join module #f)))
    ;; provider-bindings : any/c -> (listof symbol?)
    ;;   Read definition-site names, including macro-generated contract helpers.
    (define (provider-bindings form)
      (cond
        [(identifier? form)
         (define binding (identifier-binding form))
         (if (and (list? binding)
                  (equal? (module-path-index-resolve (car binding)) provider))
             (list (cadr binding))
             '())]
        [(syntax? form)
         (syntax-case form (quote quote-syntax)
           [(quote . _) '()]
           [(quote-syntax . _) '()]
           [_ (provider-bindings (syntax-e form))])]
        [(pair? form) (append (provider-bindings (car form))
                              (provider-bindings (cdr form)))]
        [else '()]))
    (append*
     (for/list ([name (in-list exports)])
       (define bindings (remove-duplicates (provider-bindings (expand name))))
       (unless (= (length bindings) binding-count)
         (error 'expanded-value-provider-exports
                "expected ~a provider bindings for ~a from ~a, got ~s"
                binding-count name module bindings))
       bindings))))

;; trial-provider-reports : symbol? -> (listof webify-module-report?)
;;   Supply the trial provider and the contract support imported by its expansion.
(define (trial-provider-reports module)
  (define providers
    (if (memq module '(racket/dict racket/format))
        (list module 'racket/contract/private/guts)
        (list module)))
  (map webify-module-path->report providers))

;; trial-expected-demands : symbol? (listof symbol?) -> (listof webify-module-export-demand?)
;;   Describe compiled dependencies separately from the trial's public imports.
(define (trial-expected-demands module exports)
  (cond
    [(eq? module 'racket/list)
     (define primitive-exports
       (for/list ([name (in-list exports)] #:when (memq name '(cons? empty?)))
         name))
     (define provider-exports
       (for/list ([name (in-list exports)] #:unless (memq name '(cons? empty?)))
         ;; Sequence syntax expands to these procedures in a value position.
         (case name
           [(range)           'range-proc]
           [(inclusive-range) 'inclusive-range-proc]
           [else              name])))
     (append
      (if (null? primitive-exports)
          '()
          (list (webify-module-export-demand '#%kernel primitive-exports)))
      (if (null? provider-exports)
          '()
          (list (webify-module-export-demand module provider-exports))))]
    [(eq? module 'racket/vector)
     (define provider-exports
       (for/list ([name (in-list exports)] #:unless (memq name vector-direct-primitives))
         name))
     (if (null? provider-exports)
         '()
         (list (webify-module-export-demand module provider-exports)))]
    [(eq? module 'racket/hash)
     ;; provide/contract expands public values to generated wrapper factories.
     (list (webify-module-export-demand
            module (expanded-value-provider-exports module exports)))]
    [(eq? module 'racket/dict)
     ;; Each value uses both a wrapper factory and its blame record.
     (list (webify-module-export-demand
            module (expanded-value-provider-exports module exports #:bindings-per-export 2))
           (webify-module-export-demand
            'racket/contract/private/guts '(contract-continuation-mark-key)))]
    [(eq? module 'racket/format)
     ;; Shared format/c values use a factory and blame record; ~r's inline
     ;; function contract imports only its factory.
     (define-values (numeric-exports marked-exports)
       (partition (lambda (name) (eq? name '~r)) exports))
     (define provider-exports
       (append (expanded-value-provider-exports module marked-exports #:bindings-per-export 2)
               (expanded-value-provider-exports module numeric-exports)))
     (append
      (list (webify-module-export-demand module provider-exports))
      (if (null? marked-exports)
          '()
          (list (webify-module-export-demand
                 'racket/contract/private/guts '(contract-continuation-mark-key)))))]
    [(eq? module 'data/queue)
     ;; The provider mixes direct exports with generated contract wrapper factories.
     (list (webify-module-export-demand
            module (expanded-value-provider-exports module exports)))]
    [else (list (webify-module-export-demand module exports))]))

;; answer-list-direct-references? : linklet-datum? (listof symbol?) -> boolean?
;;   Require unbound primitive identifiers in the fixture's answer list, not quoted names.
(define (answer-list-direct-references? linklet names)
  (match linklet
    [`(linklet ,_imports ,_exports . ,body)
     (define arguments
       (for/or ([form (in-list body)])
         (match form
           [`(define-values (answer) (list ,arguments ...)) arguments]
           [_ #f])))
     (define bound
       (append
        (map car (webify-linklet-import-bindings linklet))
        (for*/list ([form (in-list body)]
                    [id (in-list (match form
                                   [`(define-values ,ids ,_rhs) ids]
                                   [_ '()]))])
          id)))
     (and arguments
          (for/and ([name (in-list names)])
            (and (memq name arguments) (not (memq name bound)))))]
    [_ #f]))

;; trial-demands-match? : (listof webify-module-export-demand?) (listof webify-module-export-demand?) [#:exact? boolean?] -> boolean?
;;   Check each expected provider once and require its complete export set.
(define (trial-demands-match? expected demands #:exact? [exact? #f]) ; Default allows compiled suffixes.
  (for/and ([expectation (in-list expected)])
    (define module (webify-module-export-demand-module expectation))
    (define matching-demands
      (filter (lambda (demand) (eq? (webify-module-export-demand-module demand) module))
              demands))
    (and (= (length matching-demands) 1)
         (demand-member? module
                         (webify-module-export-demand-exports expectation)
                         matching-demands
                         #:exact? exact?))))

;; synthetic-report : symbol? (listof symbol?) -> webify-module-report?
;;   Build a small manifest-ready report with decoded phase-0 provider metadata.
(define (synthetic-report name requires)
  (define phase0-linklet
    `(linklet () (,name)
       (define-values (,name) ',name)))
  (define mpi-vector (list->vector (map (lambda (require)
                                          (list->vector (map string->symbol
                                                             (string-split
                                                              (symbol->string require)
                                                              "/"))))
                                        requires)))
  (define data-linklet
    `(linklet () (.mpi-vector)
       (define-values (.mpi-vector)
         (deserialize-module-path-indexes ',mpi-vector '#(0)))))
  (define decl-linklet
    `(linklet ((.mpi-vector)) (phase-to-link-modules)
       (define-values (phase-to-link-modules)
         (hasheqv 0 (list ,@(for/list ([i (in-range (length requires))])
                              `(module-use (unsafe-vector*-ref .mpi-vector ,i) 0)))))))
  (webify-module-report
   name
   '(#f)
   '(0 data decl)
   (list (webify-module-bundle-entry 0 'linklet '() (list name) phase0-linklet #f)
         (webify-module-bundle-entry 'data 'linklet '() '(.mpi-vector) data-linklet #f)
         (webify-module-bundle-entry 'decl 'linklet '((.mpi-vector)) '(phase-to-link-modules) decl-linklet #f))
   '()
   (list name)
   phase0-linklet
   #t
   '()))

(test-case "stable module report API wraps extractor backend"
  (define report
    (webify-compile-module-report
     '(module a racket/base
        (provide x)
        (define x 10))))
  (check-true (webify-module-report? report))
  (check-equal? (webify-module-report-name report) 'a)
  (check-equal? (webify-module-report-phase0-exports report) '(x))
  (define import-map (webify-module-report-import-map report))
  (check-true (webify-module-import-map? import-map))
  (check-equal? (webify-module-report-dependency-exports report)
                '(a (x))))

(test-case "stable module report graph resolves linklet inputs"
  (define dep-report
    (webify-module-report
     'dep
     '(#f)
     '(0)
     '()
     '()
     '(x)
     '(linklet () (x) (define-values (x) 1))
     #t
     '()))
  (define use-report
    (webify-module-report
     'use-dep
     '(#f)
     '(0)
     '()
     '((x))
     '(y)
     '(linklet (((x x))) (y)
        (define-values (y) x))
     #t
     '()))
  (define inputs
    (webify-module-reports->resolved-linklet-inputs
     (list dep-report use-report)))
  (check-equal? (map webify-module-linklet-input-name inputs)
                '(dep use-dep))
  (check-equal? (map webify-module-linklet-input-imports inputs)
                '(() ((x dep x)))))

(test-case "provider cache reports hits and misses"
  (define fetch-count 0)
  (define cache
    (make-webify-module-provider-cache
     (lambda (name)
       (set! fetch-count (add1 fetch-count))
       (webify-module-report
        name
        '(#f)
        '(0)
        '()
        '()
        '(x)
        '(linklet () (x) (define-values (x) 'x))
        #t
        '()))))
  (void (webify-module-provider-cache-ref cache 'racket/list))
  (void (webify-module-provider-cache-ref cache 'racket/list))
  (check-equal? fetch-count 1)
  (check-equal? (webify-module-provider-cache-miss-count cache) 1)
  (check-equal? (webify-module-provider-cache-hit-count cache) 1)
  (check-equal? (webify-module-provider-cache-count cache) 1)
  (check-equal? (webify-module-provider-cache-names cache) '(racket/list)))

(test-case "provider trial manifest lists current discovery-only cases"
  (check-equal? (map webify-provider-trial-module webify-provider-trials)
                '(racket/list racket/string racket/bool racket/vector
                  racket/function racket/bytes racket/hash racket/dict
                  racket/format racket/pretty data/queue racket/logging))
  (define list-exports
    (webify-provider-trial-exports (webify-provider-trial-ref 'racket/list)))
  (for ([name '(first rest filter-map append-map)])
    (check-not-false (memq name list-exports)))
  (check-true (webify-provider-trial-module-allowed? 'racket/list))
  (check-true (webify-provider-trial-module-allowed? 'racket/math)))

(test-case "racket/bytes trial fixture uses and preserves its provider exports"
  (define trial (webify-provider-trial-ref 'racket/bytes))
  (define expected-exports '(bytes-append* bytes-join))
  (parameterize ([current-namespace (make-base-namespace)])
    (eval (webify-provider-trial-source trial))
    (define answer (dynamic-require ''use-bytes 'answer))
    (check-equal? (webify-provider-trial-exports trial) expected-exports)
    (check-equal? (length answer) (length expected-exports))
    (for ([value (in-list answer)] [name (in-list expected-exports)])
      (check-eq? value (dynamic-require 'racket/bytes name)))
    (check-equal? ((car answer) (list #"a" #"b")) #"ab")
    (check-equal? ((cadr answer) (list #"a" #"b") #":") #"a:b")))

(test-case "racket/hash trial fixture preserves all three public procedures"
  (define trial (webify-provider-trial-ref 'racket/hash))
  (check-equal? (webify-provider-trial-exports trial)
                '(hash-union hash-intersect hash-filter))
  (parameterize ([current-namespace (make-base-namespace)])
    (eval (webify-provider-trial-source trial))
    (match-define (list union intersect filter-hash)
      (dynamic-require ''use-hash 'answer))
    (check-equal? (union (hash 'a 1) (hash 'b 2)) (hash 'a 1 'b 2))
    (check-equal? (intersect (hash 'a 1 'b 2) (hash 'b 20 'c 3) #:combine +)
                  (hash 'b 22))
    (check-equal? (filter-hash (hash 'a 1 'b 2)
                              (lambda (key value) (and (eq? key 'b) (= value 2))))
                  (hash 'b 2))))

(for ([name '(hash-union hash-intersect hash-filter)])
  (test-case (format "racket/hash demand expectation repro resolves ~a independently" name)
    (define importer-report
      (webify-compile-module-report
       `(module use-hash-binding-repro racket/base
          (require (only-in racket/hash ,name))
          (provide answer)
          (define answer ,name))))
    (define provider-report (webify-module-path->report 'racket/hash))
    (define demands
      (webify-module-report-import-export-demands
       importer-report
       (list provider-report)
       #:module-protocol-dependency webify-module-protocol-dependency))
    (check-true
     (trial-demands-match? (trial-expected-demands 'racket/hash (list name))
                           demands
                           #:exact? #t)
     (format "actual demands for ~a: ~s" name demands))))

(test-case "racket/hash expectations require the exact expanded helper set"
  (define names    '(hash-union hash-intersect hash-filter))
  (define expected (trial-expected-demands 'racket/hash names))
  (define helpers  (webify-module-export-demand-exports (car expected)))
  (define other   (car (expanded-value-provider-exports 'racket/hash '(hash-union!))))
  (check-equal? (length (remove-duplicates helpers)) 3)
  (check-false (member other helpers))
  (check-true
   (trial-demands-match?
    expected
    (list (webify-module-export-demand 'racket/hash (reverse helpers))
          (webify-module-export-demand 'module-protocol '(.set-transformer!)))
    #:exact? #t))
  (for ([sample (in-list
                (list (list "public names" names)
                      (list "missing helper" (cdr helpers))
                      (list "extra helper" (cons other helpers))
                      (list "duplicate helper" (cons (cadr helpers) (cdr helpers)))
                      (list "unrelated contract helper" (cons other (cdr helpers)))
                      (list "altered helper suffix"
                            (cons (string->symbol (string-append (symbol->string (car helpers)) ".1"))
                                  (cdr helpers)))))])
    (check-false
     (trial-demands-match?
      expected
      (list (webify-module-export-demand 'racket/hash (cadr sample)))
      #:exact? #t)
     (car sample)))
  (check-false
   (trial-demands-match?
    expected (list (webify-module-export-demand 'wrong-provider helpers)) #:exact? #t))
  (check-false
   (trial-demands-match? expected (append expected expected) #:exact? #t)))

(test-case "racket/dict trial fixture preserves all three public procedures"
  (define trial (webify-provider-trial-ref 'racket/dict))
  (check-equal? (webify-provider-trial-exports trial) '(dict-ref dict-count dict-map))
  (parameterize ([current-namespace (make-base-namespace)])
    (eval (webify-provider-trial-source trial))
    (match-define (list ref count map-dict) (dynamic-require ''use-dict 'answer))
    (check-equal? (ref (hash 'a 1 'b 2) 'b) 2)
    (check-equal? (count '((a . 1) (b . 2))) 2)
    (check-equal? (map-dict '((a . 1) (b . 2))
                           (lambda (key value) (cons key (add1 value))))
                  '((a . 2) (b . 3)))))

(for ([name '(dict-ref dict-count dict-map)])
  (test-case (format "racket/dict demand expectation repro resolves ~a with contract support" name)
    (define importer-report
      (webify-compile-module-report
       `(module use-dict-binding-repro racket/base
          (require (only-in racket/dict ,name))
          (provide answer)
          (define answer ,name))))
    ;; demands : (listof webify-module-report?) -> (listof webify-module-export-demand?)
    ;;   Resolve the repro with the supplied provider inventory.
    (define (demands reports)
      (webify-module-report-import-export-demands
       importer-report reports
       #:module-protocol-dependency webify-module-protocol-dependency))
    (check-exn
     #px"(?s:missing-after-reflection.*contract-continuation-mark-key)"
     (lambda () (demands (list (webify-module-path->report 'racket/dict)))))
    (define actual (demands (trial-provider-reports 'racket/dict)))
    (check-true
     (trial-demands-match? (trial-expected-demands 'racket/dict (list name))
                           actual #:exact? #t)
     (format "actual demands for ~a: ~s" name actual))))

(test-case "racket/dict expectations require every generated binding and the contract mark key"
  (define names    '(dict-ref dict-count dict-map))
  (define expected (trial-expected-demands 'racket/dict names))
  (define helpers  (webify-module-export-demand-exports (car expected)))
  (define support  (cdr expected))
  (define others   (expanded-value-provider-exports 'racket/dict '(dict-set!) #:bindings-per-export 2))
  (check-equal? (length (remove-duplicates helpers)) 6)
  (check-true
   (demand-member? 'racket/contract/private/guts '(contract-continuation-mark-key)
                   expected #:exact? #t))
  (for ([other (in-list others)])
    (check-false (member other helpers)))
  (check-true
   (trial-demands-match?
    expected
    (append support (list (webify-module-export-demand 'racket/dict (reverse helpers))))
    #:exact? #t))
  ;; Check every factory and blame record without depending on generated names or order.
  (for ([helper (in-list helpers)])
    (define remaining (remove helper helpers))
    (check-false
     (trial-demands-match?
      expected (cons (webify-module-export-demand 'racket/dict remaining) support)
      #:exact? #t)
     (format "missing binding ~a" helper))
    (for ([other (in-list others)])
      (check-false
       (trial-demands-match?
        expected (cons (webify-module-export-demand 'racket/dict (cons other remaining)) support)
        #:exact? #t)
       (format "unrelated binding ~a replacing ~a" other helper))))
  (for ([bindings (in-list (list names
                                 (cons (car others) helpers)
                                 (cons (cadr helpers) (cdr helpers))))])
    (check-false
     (trial-demands-match?
      expected (cons (webify-module-export-demand 'racket/dict bindings) support)
      #:exact? #t)))
  (check-false (trial-demands-match? expected (list (car expected)) #:exact? #t))
  (check-false
   (trial-demands-match?
    expected
    (list (car expected)
          (webify-module-export-demand 'wrong-provider '(contract-continuation-mark-key)))
    #:exact? #t))
  (check-false
   (trial-demands-match? expected (append expected support) #:exact? #t)))

(test-case "racket/format trial fixture preserves all five public procedures"
  (define trial (webify-provider-trial-ref 'racket/format))
  (define names '(~a ~s ~v ~e ~r))
  (check-equal? (webify-provider-trial-exports trial) names)
  (parameterize ([current-namespace (make-base-namespace)])
    (eval (webify-provider-trial-source trial))
    (define answer (dynamic-require ''use-format 'answer))
    (check-equal? (map object-name answer) names)
    (match-define (list display-format write-format print-format error-format real-format) answer)
    (check-equal? (display-format "a" 1 #:separator ":") "a:1")
    (check-equal? (write-format "x") "\"x\"")
    (check-equal? (print-format '(a b)) "'(a b)")
    (check-equal? (error-format '(a b)) "'(a b)")
    (check-equal? (real-format 12.5 #:precision '(= 2)) "12.50")))

(for ([name '(~a ~s ~v ~e ~r)])
  (test-case (format "racket/format demand expectation repro resolves ~a independently" name)
    (define importer-report
      (webify-compile-module-report
       `(module use-format-binding-repro racket/base
          (require (only-in racket/format ,name))
          (provide answer)
          (define answer ,name))))
    (define provider-report (webify-module-path->report 'racket/format))
    ;; demands : (listof webify-module-report?) -> (listof webify-module-export-demand?)
    ;;   Resolve each contract expansion with the supplied provider inventory.
    (define (demands reports)
      (webify-module-report-import-export-demands
       importer-report reports
       #:module-protocol-dependency webify-module-protocol-dependency))
    (unless (eq? name '~r)
      (check-exn
       #px"(?s:missing-after-reflection.*contract-continuation-mark-key)"
       (lambda () (demands (list provider-report)))))
    (define actual (demands (trial-provider-reports 'racket/format)))
    (when (eq? name '~r)
      (check-equal? actual (demands (list provider-report)))
      (check-false
       (for/or ([demand (in-list actual)])
         (eq? (webify-module-export-demand-module demand) 'racket/contract/private/guts))))
    (check-true
     (trial-demands-match? (trial-expected-demands 'racket/format (list name))
                           actual #:exact? #t)
     (format "actual demands for ~a: ~s" name actual))))

(test-case "racket/format expectations require all nine generated bindings and the contract mark key"
  (define names    '(~a ~s ~v ~e ~r))
  (define expected (trial-expected-demands 'racket/format names))
  (define helpers  (webify-module-export-demand-exports (car expected)))
  (define support  (cdr expected))
  (define others   (expanded-value-provider-exports 'racket/format '(~.a) #:bindings-per-export 2))
  (check-equal? (length (remove-duplicates helpers)) 9)
  (check-true
   (demand-member? 'racket/contract/private/guts '(contract-continuation-mark-key)
                   expected #:exact? #t))
  (for ([other (in-list others)])
    (check-false (member other helpers)))
  (check-true
   (trial-demands-match?
    expected
    (append support (list (webify-module-export-demand 'racket/format (reverse helpers))))
    #:exact? #t))
  (for ([helper (in-list helpers)])
    (define remaining (remove helper helpers))
    (check-false
     (trial-demands-match?
      expected (cons (webify-module-export-demand 'racket/format remaining) support)
      #:exact? #t)
     (format "missing binding ~a" helper))
    (for ([other (in-list others)])
      (check-false
       (trial-demands-match?
        expected (cons (webify-module-export-demand 'racket/format (cons other remaining)) support)
        #:exact? #t)
       (format "unrelated binding ~a replacing ~a" other helper))))
  (for ([bindings (in-list
                  (list names
                        (cons (car others) helpers)
                        (cons (cadr helpers) (cdr helpers))
                        (cons (string->symbol (string-append (symbol->string (car helpers)) ".1"))
                              (cdr helpers))))])
    (check-false
     (trial-demands-match?
      expected (cons (webify-module-export-demand 'racket/format bindings) support)
      #:exact? #t)))
  (check-false (trial-demands-match? expected (list (car expected)) #:exact? #t))
  (check-false
   (trial-demands-match?
    expected
    (list (car expected)
          (webify-module-export-demand 'wrong-provider '(contract-continuation-mark-key)))
    #:exact? #t))
  (check-false
   (trial-demands-match? expected (append expected support) #:exact? #t)))

(test-case "data/queue trial fixture preserves all four public procedures"
  (define trial (webify-provider-trial-ref 'data/queue))
  (define names '(make-queue enqueue! dequeue! queue-empty?))
  (check-equal? (webify-provider-trial-exports trial) names)
  (parameterize ([current-namespace (make-base-namespace)])
    (eval (webify-provider-trial-source trial))
    (define answer (dynamic-require ''use-queue 'answer))
    (check-equal? (map object-name answer) names)
    (match-define (list make enqueue! dequeue! empty?) answer)
    (define q (make))
    (check-true (empty? q))
    (enqueue! q 'first)
    (enqueue! q 'second)
    (check-false (empty? q))
    (check-equal? (dequeue! q) 'first)
    (check-equal? (dequeue! q) 'second)
    (check-true (empty? q))))

(for ([name '(make-queue enqueue! dequeue! queue-empty?)])
  (test-case (format "data/queue demand expectation repro resolves ~a independently" name)
    (define importer-report
      (webify-compile-module-report
       `(module use-queue-binding-repro racket/base
          (require (only-in data/queue ,name))
          (provide answer)
          (define answer ,name))))
    (define provider-report (webify-module-path->report 'data/queue))
    (define actual
      (webify-module-report-import-export-demands
       importer-report (list provider-report)
       #:module-protocol-dependency webify-module-protocol-dependency))
    (define expected (trial-expected-demands 'data/queue (list name)))
    (when (memq name '(enqueue! dequeue!))
      (check-equal? expected (list (webify-module-export-demand 'data/queue (list name)))))
    (check-true
     (trial-demands-match? expected actual #:exact? #t)
     (format "actual demands for ~a: ~s" name actual))))

(test-case "data/queue expectations require the exact mix of direct exports and contract helpers"
  (define names    '(make-queue enqueue! dequeue! queue-empty?))
  (define expected (trial-expected-demands 'data/queue names))
  (define bindings (webify-module-export-demand-exports (car expected)))
  (define others   (expanded-value-provider-exports 'data/queue '(queue-length enqueue-front!)))
  (check-equal? (length (remove-duplicates bindings)) 4)
  (check-not-false (memq 'enqueue! bindings))
  (check-not-false (memq 'dequeue! bindings))
  (for ([other (in-list others)])
    (check-false (member other bindings)))
  (check-true
   (trial-demands-match?
    expected
    (list (webify-module-export-demand 'data/queue (reverse bindings))
          (webify-module-export-demand 'module-protocol '(.set-transformer!)))
    #:exact? #t))
  (for ([binding (in-list bindings)])
    (define remaining (remove binding bindings))
    (check-false
     (trial-demands-match?
      expected (list (webify-module-export-demand 'data/queue remaining)) #:exact? #t)
     (format "missing binding ~a" binding))
    (for ([other (in-list others)])
      (check-false
       (trial-demands-match?
        expected (list (webify-module-export-demand 'data/queue (cons other remaining)))
        #:exact? #t)
       (format "unrelated binding ~a replacing ~a" other binding))))
  (for ([incorrect (in-list
                   (list names
                         (cons (car others) bindings)
                         (cons (cadr bindings) (cdr bindings))
                         (cons (string->symbol (string-append (symbol->string (car bindings)) ".1"))
                               (cdr bindings))))])
    (check-false
     (trial-demands-match?
      expected (list (webify-module-export-demand 'data/queue incorrect)) #:exact? #t)))
  (check-false
   (trial-demands-match?
    expected (list (webify-module-export-demand 'wrong-provider bindings)) #:exact? #t))
  (check-false
   (trial-demands-match? expected (append expected expected) #:exact? #t)))

;; list-cluster-source : list?
;;   Keep the four-export fixture independent of the growing provider trial manifest.
(define list-cluster-source
  '(module use-list racket/base
     (require (only-in racket/list first rest filter-map append-map))
     (provide answer)
     (define answer (list first rest filter-map append-map))))

;; list-demand-repro-source : list?
;;   Reproduce primitive re-exports and sequence-syntax procedure aliases together.
(define list-demand-repro-source
  '(module use-list-demand-repro racket/base
     (require (only-in racket/list cons? empty? range inclusive-range))
     (provide answer)
     (define answer (list cons? empty? range inclusive-range))))

(define list-demand-repro-expected
  (list (webify-module-export-demand '#%kernel '(cons? empty?))
        (webify-module-export-demand 'racket/list '(range-proc inclusive-range-proc))))

(test-case "racket/list demand expectation repro preserves all four bindings"
  (define importer-report (webify-compile-module-report list-demand-repro-source))
  (define provider-report (webify-module-path->report 'racket/list))
  (define demands
    (webify-module-report-import-export-demands
     importer-report
     (list provider-report)
     #:module-protocol-dependency webify-module-protocol-dependency))
  (define expected
    (trial-expected-demands 'racket/list '(cons? empty? range inclusive-range)))
  (check-equal? expected list-demand-repro-expected)
  (check-true
   (trial-demands-match? expected demands)
   (format "actual demands: ~s" demands)))

(test-case "provider trial demand expectations accept reordered exports and generated suffixes"
  (check-true
   (trial-demands-match?
    list-demand-repro-expected
    (list (webify-module-export-demand 'racket/list '(inclusive-range-proc3.1 range-proc.2))
          (webify-module-export-demand 'module-protocol '(.set-transformer!))
          (webify-module-export-demand '#%kernel '(empty? cons?))))))

;; vector-demand-repro-source : list?
;;   Combine a direct kernel primitive with a function imported from its provider.
(define vector-demand-repro-source
  '(module use-vector-demand-repro racket/base
     (require (only-in racket/vector vector-copy vector-empty?))
     (provide answer)
     (define answer (list vector-copy vector-empty?))))

(test-case "racket/vector demand expectation repro preserves both bindings"
  (define importer-report (webify-compile-module-report vector-demand-repro-source))
  (define provider-report (webify-module-path->report 'racket/vector))
  (define demands
    (webify-module-report-import-export-demands
     importer-report
     (list provider-report)
     #:module-protocol-dependency webify-module-protocol-dependency))
  (define expected
    (trial-expected-demands 'racket/vector '(vector-copy vector-empty?)))
  (check-equal? expected
                (list (webify-module-export-demand 'racket/vector '(vector-empty?))))
  (define linklet (webify-module-report-phase0-linklet-datum importer-report))
  (check-true (answer-list-direct-references? linklet '(vector-copy)))
  (check-false (answer-list-direct-references? linklet '(vector-empty?)))
  (check-true
   (trial-demands-match? expected demands)
   (format "actual demands: ~s" demands)))

(for ([sample (in-list
               '(("dropped reference"
                  (linklet () (answer) (define-values (answer) (list))))
                 ("quoted name"
                  (linklet () (answer) (define-values (answer) (list 'vector-copy))))
                 ("imported binding"
                  (linklet ((vector-copy)) (answer)
                    (define-values (answer) (list vector-copy))))
                 ("local binding"
                  (linklet () (answer)
                    (define-values (vector-copy) (lambda (v) v))
                    (define-values (answer) (list vector-copy))))))])
  (test-case (format "racket/vector direct primitive check rejects ~a" (car sample))
    (check-false (answer-list-direct-references? (cadr sample) '(vector-copy)))))

(for ([sample (in-list
               '(("missing export"
                  ((#%kernel (cons?))
                   (racket/list (range-proc inclusive-range-proc))))
                 ("unexpected export"
                  ((#%kernel (cons? empty?))
                   (racket/list (range-proc inclusive-range-proc first))))
                 ("incorrect procedure alias"
                  ((#%kernel (cons? empty?))
                   (racket/list (range inclusive-range-proc))))
                 ("incorrect provider"
                  ((#%kernel (empty?))
                   (racket/list (cons? range-proc inclusive-range-proc))))
                 ("duplicate export"
                  ((#%kernel (cons? cons?))
                   (racket/list (range-proc inclusive-range-proc))))
                 ("duplicate provider group"
                  ((#%kernel (cons? empty?))
                   (#%kernel (cons? empty?))
                   (racket/list (range-proc inclusive-range-proc))))))])
  (test-case (format "provider trial demand expectations reject ~a" (car sample))
    (define demands
      (for/list ([row (in-list (cadr sample))])
        (webify-module-export-demand (car row) (cadr row))))
    (check-false (trial-demands-match? list-demand-repro-expected demands))))

(test-case "real racket/list provider discovery stays extraction-only"
  (define start-ms (current-inexact-milliseconds))
  (define importer-report
    (webify-compile-module-report list-cluster-source))
  (define provider-report
    (webify-module-path->report 'racket/list))
  (define demands
    (webify-module-report-import-export-demands
     importer-report
     (list provider-report)
     #:module-protocol-dependency webify-module-protocol-dependency))
  (define elapsed-ms (- (current-inexact-milliseconds) start-ms))
  (check-true (< elapsed-ms 10000.0))
  (check-true
   (demand-member? 'module-protocol '(.set-transformer!) demands))
  (check-true
   (demand-member? 'use-list:syntax-literals '(.get-syntax-literal!) demands))
  (check-true
   (demand-member? 'racket/list
                   '(first rest filter-map append-map)
                   demands)))

(test-case "real and fake racket/list cluster demands agree"
  (define importer-report
    (webify-compile-module-report list-cluster-source))
  (define fake-list-report
    (webify-module-report
     'racket/list
     '(#f)
     '(0)
     '()
     '()
     '(first rest filter-map append-map)
     '(linklet () (first rest filter-map append-map)
        (define-values (first) 'first)
        (define-values (rest) 'rest)
        (define-values (filter-map) 'filter-map)
        (define-values (append-map) 'append-map))
     #t
     '()))
  (define real-list-report
    (webify-module-path->report 'racket/list))
  (define (demands provider-report)
    (webify-module-report-import-export-demands
     importer-report
     (list provider-report)
     #:module-protocol-dependency webify-module-protocol-dependency))
  (check-equal? (demands real-list-report)
                (demands fake-list-report)))

(for ([trial (in-list webify-provider-trials)])
  (define module (webify-provider-trial-module trial))
  (test-case (format "provider trial manifest resolves real discovery-only demands: ~a" module)
    (define importer-report
      (webify-compile-module-report (webify-provider-trial-source trial)))
    (define provider-reports (trial-provider-reports module))
    (define demands
      (webify-module-report-import-export-demands
       importer-report
       provider-reports
       #:module-protocol-dependency webify-module-protocol-dependency))
    (define expected
      (trial-expected-demands module (webify-provider-trial-exports trial)))
    (when (eq? module 'racket/vector)
      (define linklet (webify-module-report-phase0-linklet-datum importer-report))
      (check-true
       (answer-list-direct-references? linklet vector-direct-primitives)
       (format "expected direct primitive references in: ~s" linklet)))
    (check-true
     (trial-demands-match? expected demands
                           #:exact? (case module
                                      [(racket/hash racket/dict racket/format data/queue) #t]
                                      [else #f]))
     (format "expected demands: ~s\nactual demands: ~s" expected demands))))

(define full-provider-fetches (make-hasheq))
(define reported-providers '())
;; Both full-graph checks inspect the same batch. Keep it lazy so focused
;; extractor checks do not accidentally start full provider discovery.
(define full-provider-trial-reports
  (delay
    (webify-provider-trial-run-all
     #:fetch-provider
     (lambda (name)
       (hash-update! full-provider-fetches name add1 0)
       (webify-module-path->report name))
     #:on-report
     (lambda (report)
       (define provider (webify-provider-trial-module (webify-provider-trial-report-trial report)))
       (set! reported-providers (cons provider reported-providers))
       (printf "PROVIDER ~a: ~a (~a ms, ~a hits, ~a misses)~a\n"
               provider
               (webify-provider-trial-report-status report)
               (webify-provider-trial-report-elapsed-ms report)
               (webify-provider-trial-report-provider-cache-hits report)
               (webify-provider-trial-report-provider-cache-misses report)
               (or (webify-provider-trial-report-error-message report) ""))
       (flush-output)))))

(test-case "provider trial reports primitive demands and cache counts"
  (define reports (force full-provider-trial-reports))
  (for ([report (in-list reports)])
    (with-check-info
     (['provider (webify-provider-trial-module (webify-provider-trial-report-trial report))]
      ['error (webify-provider-trial-report-error-message report)])
     (check-equal? (webify-provider-trial-report-status report) 'ok)
     (check-true (positive? (webify-provider-trial-report-elapsed-ms report)))
     (check-not-false
      (member (webify-provider-trial-module
               (webify-provider-trial-report-trial report))
              (webify-provider-trial-report-input-names report)))
     (check-pred list?
                 (webify-provider-trial-report-missing-primitives report))
     (check-pred list?
                 (webify-provider-trial-report-primitive-ownership-counts report))
     (define hits (webify-provider-trial-report-provider-cache-hits report))
     (define misses (webify-provider-trial-report-provider-cache-misses report))
     (check-true (exact-nonnegative-integer? hits))
     (check-true (exact-nonnegative-integer? misses))
     (check-true (positive? (+ hits misses)))))
  (check-true (positive? (webify-provider-trial-report-provider-cache-misses (car reports))))
  (check-equal? (reverse reported-providers) (map webify-provider-trial-module webify-provider-trials))
  (check-equal? (for/sum ([report (in-list reports)])
                  (webify-provider-trial-report-provider-cache-misses report))
                (for/sum ([count (in-hash-values full-provider-fetches)]) count))
  (check-true (for/and ([count (in-hash-values full-provider-fetches)]) (= count 1))))

(test-case "provider trial reports closure size and demand-slice delta"
  (for ([report (in-list (force full-provider-trial-reports))])
    (with-check-info
     (['provider (webify-provider-trial-module (webify-provider-trial-report-trial report))]
      ['error (webify-provider-trial-report-error-message report)])
     (define demand-summary
       (webify-provider-trial-report-demand-summary report))
     (define full-summary
       (webify-provider-trial-report-full-summary report))
     (define delta
       (webify-provider-trial-closure-summary-delta demand-summary full-summary))
     (check-true (positive?
                  (webify-provider-trial-closure-summary-input-count
                   demand-summary)))
     (check-true
      (>= (webify-provider-trial-closure-summary-input-count full-summary)
          (webify-provider-trial-closure-summary-input-count demand-summary)))
     (check-true (hash-has-key? delta 'inputs))
     (check-pred list?
                 (webify-provider-trial-closure-summary-largest-inputs
                  demand-summary))
     (define summary-datum
       (webify-provider-trial-report->summary-datum report))
     (check-equal? (hash-ref summary-datum 'module)
                   (webify-provider-trial-module
                    (webify-provider-trial-report-trial report)))
     (check-true (hash-has-key? summary-datum 'largest-inputs)))))

(test-case "synthetic provider-shaped registry compiles without real provider graph"
  (define provider-input
    (webify-module-linklet-input
     'synthetic/provider
     '(linklet () (fake-first)
        (define-values (fake-first) 'ok))
     '()))
  (define main-input
    (webify-module-linklet-input
     'main
     '(linklet (((fake-first fake-first))) (answer)
        (define-values (answer) fake-first))
     '((fake-first synthetic/provider fake-first))))
  (define registry
    (webify-module-linklet-inputs->registry
     (list provider-input main-input)))
  (define-values (observed _fragments _instances _exports-info)
    (compose-module-registry/roots+observations registry
                                                '(main)
                                                '((main answer))))
  (check-true
   (string-contains? (wat-string (comp (datum->syntax #f observed)))
                     "$module-variable-ref")))

(test-case "stable provider-report resolver handles internalized imports"
  (define importer-report
    (webify-module-report
     'use-string
     '(#f)
     '(0)
     '()
     '((string-join.1))
     '(y)
     '(linklet (((string-join.1 string-join.1))) (y)
        (define-values (y) string-join.1))
     #t
     '()))
  (define string-report
    (webify-module-report
     'racket/string
     '(#f)
     '(0)
     '()
     '()
     '(string-join9.1 string-join.2 string-join.1)
     '(linklet () (string-join9.1 string-join.2 string-join.1)
        (define-values (string-join9.1) 'join9)
        (define-values (string-join.2) 'join2)
        (define-values (string-join.1) 'join1))
     #t
     '()))
  (define input
    (webify-module-report->resolved-linklet-input/providers
     importer-report
     (list string-report)))
  (check-equal? (webify-module-linklet-input-imports input)
                '((string-join.1 racket/string string-join.1))))

(test-case "stable module report exposes one-level required providers"
  (define phase0-linklet
    '(linklet (((first first))) (y)
       (define-values (y) first)))
  (define data-linklet
    '(linklet () (.mpi-vector)
       (define-values (.mpi-vector)
         (deserialize-module-path-indexes '#(#(racket/list)) '#(0)))))
  (define decl-linklet
    '(linklet ((.mpi-vector)) (phase-to-link-modules)
       (define-values (phase-to-link-modules)
         (hasheqv 0 (list (module-use (unsafe-vector*-ref .mpi-vector 0) 0))))))
  (define report
    (webify-module-report
     'use-list
     '(#f)
     '(0 data decl)
     (list (webify-module-bundle-entry 0 'linklet '(((first first))) '(y) phase0-linklet #f)
           (webify-module-bundle-entry 'data 'linklet '() '(.mpi-vector) data-linklet #f)
           (webify-module-bundle-entry 'decl 'linklet '((.mpi-vector)) '(phase-to-link-modules) decl-linklet #f))
     '(((first first)))
     '(y)
     phase0-linklet
     #t
     '()))
  (check-equal? (webify-module-report-required-provider-names report)
                '(racket/list)))

(test-case "transformer MPI entries do not become phase-0 provider demands"
  (define report
    (webify-compile-module-report
     '(module transformer-only racket/base
        (require (for-syntax racket/base syntax/parse))
        (provide answer)
        (define-syntax (literal stx)
          (syntax-parse stx [(_) #'42]))
        (define answer (literal)))))
  (check-equal? (webify-module-report-required-provider-names report) '()))

(test-case "stable module report discovers transitive provider closure"
  (define root-report (synthetic-report 'root '(dep/a dep/b)))
  (define dep-a-report (synthetic-report 'dep/a '(dep/c)))
  (define dep-b-report (synthetic-report 'dep/b '(dep/c)))
  (define dep-c-report (synthetic-report 'dep/c '()))
  (define fetched '())
  (define provider-table
    (hasheq 'dep/a dep-a-report
            'dep/b dep-b-report
            'dep/c dep-c-report))
  (define closure
    (webify-module-reports->required-provider-closure
     (list root-report)
     #:fetch-provider
     (lambda (name)
       (set! fetched (append fetched (list name)))
       (hash-ref provider-table name))))
  (check-equal? (car (map webify-module-report-name closure)) 'root)
  (check-equal? (sort (cdr (map webify-module-report-name closure)) symbol<?)
                '(dep/a dep/b dep/c))
  (check-equal? (sort fetched symbol<?) '(dep/a dep/b dep/c)))

(test-case "provider discovery trace records reasons, depth, cache, and frontier"
  (define root-report (synthetic-report 'root '(dep/a dep/b)))
  (define dep-a-report (synthetic-report 'dep/a '(dep/c)))
  (define dep-b-report (synthetic-report 'dep/b '(dep/c)))
  (define dep-c-report (synthetic-report 'dep/c '()))
  (define provider-table
    (hasheq 'dep/a dep-a-report
            'dep/b dep-b-report
            'dep/c dep-c-report))
  (define trace-box (box '()))
  (define closure
    (webify-module-reports->required-provider-closure
     (list root-report)
     #:trace-box trace-box
     #:fetch-provider (lambda (name) (hash-ref provider-table name))))
  (check-equal? (car (map webify-module-report-name closure)) 'root)
  (check-equal? (sort (cdr (map webify-module-report-name closure)) symbol<?)
                '(dep/a dep/b dep/c))
  (define trace (unbox trace-box))
  (check-not-false
   (for/or ([event (in-list trace)])
     (and (eq? (webify-module-provider-discovery-trace-event-provider event)
               'dep/c)
          (webify-module-provider-discovery-trace-event-cached? event))))
  (check-not-false
   (for/or ([event (in-list trace)])
     (and (eq? (webify-module-provider-discovery-trace-event-provider event)
               'dep/a)
          (= (webify-module-provider-discovery-trace-event-depth event) 1)
          (eq? (webify-module-provider-discovery-trace-event-reason event)
               'required-provider))))
  (check-exn
   #rx"provider discovery frontier limit reached"
   (lambda ()
     (webify-module-reports->required-provider-closure
      (list root-report)
      #:frontier-limit 2
      #:fetch-provider (lambda (name) (hash-ref provider-table name))))))

(test-case "provider discovery can cut selected providers before fetching"
  (define root-report (synthetic-report 'root '(dep/a dep/cut)))
  (define dep-a-report (synthetic-report 'dep/a '()))
  (define fetched '())
  (define trace-box (box '()))
  (define closure
    (webify-module-reports->required-provider-closure
     (list root-report)
     #:skip-provider? (lambda (name) (eq? name 'dep/cut))
     #:trace-box trace-box
     #:fetch-provider
     (lambda (name)
       (set! fetched (append fetched (list name)))
       (case name
         [(dep/a) dep-a-report]
         [else (error 'fetch-provider "unexpected fetch: ~s" name)]))))
  (check-equal? (map webify-module-report-name closure)
                '(root dep/a))
  (check-equal? fetched '(dep/a))
  (check-not-false
   (for/or ([event (in-list (unbox trace-box))])
     (and (eq? (webify-module-provider-discovery-trace-event-provider event)
               'dep/cut)
          (eq? (webify-module-provider-discovery-trace-event-status event)
               'cut)))))

(test-case "stable provider closure skips unfetchable candidates"
  (define root-report (synthetic-report 'root '(dep/a dep/missing)))
  (define dep-a-report (synthetic-report 'dep/a '()))
  (define fetched '())
  (define closure
    (webify-module-reports->required-provider-closure
     (list root-report)
     #:fetch-provider
     (lambda (name)
       (set! fetched (append fetched (list name)))
       (case name
         [(dep/a) dep-a-report]
         [else (raise-arguments-error 'fetch-provider
                                      "no such provider"
                                      "module" name)]))))
  (check-equal? (map webify-module-report-name closure)
                '(root dep/a))
  (check-equal? (sort fetched symbol<?)
                '(dep/a dep/missing))
  (check-exn
   #rx"no such provider"
   (lambda ()
     (webify-module-reports->required-provider-closure
      (list root-report)
      #:skip-unfetchable? #f
      #:fetch-provider
      (lambda (name)
        (case name
          [(dep/a) dep-a-report]
          [else (raise-arguments-error 'fetch-provider
                                       "no such provider"
                                       "module" name)]))))))

(test-case "provider discovery performance reuses candidate import metadata"
  (define metadata-builds 0)
  (define shared
    (chaperone-struct
     (synthetic-report 'dep/shared '())
     webify-module-report-phase0-imports
     (lambda (_report imports)
       (set! metadata-builds (add1 metadata-builds))
       imports)))
  (define base (synthetic-report 'root '(dep/shared)))
  (define imports
    (for/list ([i (in-range 8)])
      (define name (string->symbol (format "unresolved~a" i)))
      (list name name)))
  (define root
    (webify-module-report
     'root
     (webify-module-report-directory-keys base)
     (webify-module-report-bundle-keys base)
     (webify-module-report-bundle-entries base)
     (list imports)
     '(root)
     `(linklet (,imports) (root) (define-values (root) (list ,@(map car imports))))
     #t
     '()))
  (define closure
    (webify-module-reports->required-provider-closure
     (list root)
     #:fetch-provider
     (lambda (name)
       (check-eq? name 'dep/shared)
       shared)))
  (check-equal? (map webify-module-report-name closure) '(root dep/shared))
  (check-equal? metadata-builds 1
                "candidate import metadata should be built once per report"))

(test-case "provider discovery performance remembers unavailable candidates per run"
  (define root (synthetic-report 'root '(dep/a dep/b)))
  (define reports
    (hasheq 'dep/a (synthetic-report 'dep/a '(dep/missing))
            'dep/b (synthetic-report 'dep/b '(dep/missing))))
  (define missing-fetches 0)
  (define trace (box '()))
  ;; fetch : symbol? -> webify-module-report?
  ;;   Count repeated attempts to fetch the shared missing provider.
  (define (fetch name)
    (hash-ref reports name
              (lambda ()
                (set! missing-fetches (add1 missing-fetches))
                (error 'fetch "unavailable provider: ~a" name))))
  (define closure
    (webify-module-reports->required-provider-closure
     (list root) #:fetch-provider fetch #:trace-box trace))
  (check-equal? (sort (map webify-module-report-name closure) symbol<?)
                '(dep/a dep/b root))
  (check-equal? missing-fetches 1
                "a shared unavailable provider should be fetched once per run")
  (check-not-false
   (for/or ([event (in-list (unbox trace))])
     (and (eq? (webify-module-provider-discovery-trace-event-provider event) 'dep/missing)
          (webify-module-provider-discovery-trace-event-cached? event)
          (eq? (webify-module-provider-discovery-trace-event-status event) 'skipped))))
  ;; A later discovery must retry instead of retaining an earlier failure.
  (define available (synthetic-report 'dep/missing '()))
  (define retried
    (webify-module-reports->required-provider-closure
     (list root)
     #:fetch-provider
     (lambda (name)
       (hash-ref reports name (lambda () available)))))
  (check-equal? (sort (map webify-module-report-name retried) symbol<?)
                '(dep/a dep/b dep/missing root)))

(test-case "provider discovery performance distinguishes reports with the same module name"
  (define full (synthetic-report 'same '(dep/full)))
  (define sliced (synthetic-report 'same '(dep/sliced)))
  (call-with-module-analysis-cache
   (lambda ()
     (define full-map (webify-module-report-import-map full))
     (check-eq? full-map (webify-module-report-import-map full))
     (check-not-eq? full-map (webify-module-report-import-map sliced))
     (check-equal? (webify-module-report-required-provider-names full) '(dep/full))
     (check-equal? (webify-module-report-required-provider-names sliced) '(dep/sliced)))))

(test-case "provider discovery performance preserves cached fetch exceptions and retries in a fresh cache"
  (define fetches 0)
  (define available? #f)
  (define failure (exn:fail "missing provider repro" (current-continuation-marks)))
  (define report (synthetic-report 'dep/missing '()))
  ;; fetch : symbol? -> webify-module-report?
  ;;   Make a previously missing provider available in the same resolver context.
  (define (fetch _name)
    (set! fetches (add1 fetches))
    (if available? report (raise failure)))
  (define cache (make-webify-module-provider-cache fetch #:cache-failures? #t))
  ;; same-failure? : any/c -> boolean?
  ;;   Require the original exception object when a failed fetch is reused.
  (define (same-failure? exn) (eq? exn failure))
  (check-exn same-failure? (lambda () (webify-module-provider-cache-ref cache 'dep/missing)))
  (check-exn same-failure? (lambda () (webify-module-provider-cache-ref cache 'dep/missing)))
  (check-equal? fetches 1)
  (check-equal? (webify-module-provider-cache-hit-count cache) 1)
  (check-equal? (webify-module-provider-cache-miss-count cache) 1)
  (check-equal? (webify-module-provider-cache-names cache) '())
  (check-equal? (webify-module-provider-cache-count cache) 0)
  ;; A strict caller must still receive the stored exception, not a missing report.
  (check-exn
   same-failure?
   (lambda ()
     (webify-module-reports->required-provider-closure
      (list (synthetic-report 'root '(dep/missing)))
      #:skip-unfetchable? #f
      #:fetch-provider (lambda (name) (webify-module-provider-cache-ref cache name)))))
  (set! available? #t)
  (define fresh (make-webify-module-provider-cache fetch #:cache-failures? #t))
  (check-eq? (webify-module-provider-cache-ref fresh 'dep/missing) report)
  (check-equal? fetches 2))

(test-case "provider cache retries failures by default"
  (define available? #f)
  (define report (synthetic-report 'dep/later '()))
  (define cache
    (make-webify-module-provider-cache
     (lambda (_name)
       (if available? report (error 'fetch "not ready")))))
  (check-exn #rx"not ready" (lambda () (webify-module-provider-cache-ref cache 'dep/later)))
  (set! available? #t)
  (check-eq? (webify-module-provider-cache-ref cache 'dep/later) report)
  (check-equal? (webify-module-provider-cache-miss-count cache) 2))

(test-case "stable provider cache reuses fetched reports across closures"
  (define root-a (synthetic-report 'root/a '(dep/shared)))
  (define root-b (synthetic-report 'root/b '(dep/shared)))
  (define shared (synthetic-report 'dep/shared '()))
  (define fetch-count 0)
  (define cache
    (make-webify-module-provider-cache
     (lambda (name)
       (set! fetch-count (add1 fetch-count))
       (check-equal? name 'dep/shared)
       shared)))
  (define (cached-fetch name)
    (webify-module-provider-cache-ref cache name))
  (define closure-a
    (webify-module-reports->required-provider-closure
     (list root-a) #:fetch-provider cached-fetch))
  (define closure-b
    (webify-module-reports->required-provider-closure
     (list root-b) #:fetch-provider cached-fetch))
  (check-equal? (map webify-module-report-name closure-a) '(root/a dep/shared))
  (check-equal? (map webify-module-report-name closure-b) '(root/b dep/shared))
  (check-equal? fetch-count 1)
  (check-equal? (webify-module-provider-cache-count cache) 1)
  (check-equal? (webify-module-provider-cache-names cache) '(dep/shared)))

(test-case "stable module report resolves discovered provider graph"
  (define dep-data-linklet
    '(linklet () (.mpi-vector)
       (define-values (.mpi-vector)
         (deserialize-module-path-indexes '#() '#(0)))))
  (define dep-decl-linklet
    '(linklet ((.mpi-vector)) (phase-to-link-modules)
       (define-values (phase-to-link-modules)
         (hasheqv))))
  (define dep-report
    (webify-module-report
     'dep
     '(#f)
     '(0 data decl)
     (list (webify-module-bundle-entry 0 'linklet '() '(x) '(linklet () (x) (define-values (x) 1)) #f)
           (webify-module-bundle-entry 'data 'linklet '() '(.mpi-vector) dep-data-linklet #f)
           (webify-module-bundle-entry 'decl 'linklet '((.mpi-vector)) '(phase-to-link-modules) dep-decl-linklet #f))
     '()
     '(x)
     '(linklet () (x) (define-values (x) 1))
     #t
     '()))
  (define phase0-linklet
    '(linklet (((x x))) (y)
       (define-values (y) x)))
  (define data-linklet
    '(linklet () (.mpi-vector)
       (define-values (.mpi-vector)
         (deserialize-module-path-indexes '#(#(dep)) '#(0)))))
  (define decl-linklet
    '(linklet ((.mpi-vector)) (phase-to-link-modules)
       (define-values (phase-to-link-modules)
         (hasheqv 0 (list (module-use (unsafe-vector*-ref .mpi-vector 0) 0))))))
  (define use-report
    (webify-module-report
     'use-dep
     '(#f)
     '(0 data decl)
     (list (webify-module-bundle-entry 0 'linklet '(((x x))) '(y) phase0-linklet #f)
           (webify-module-bundle-entry 'data 'linklet '() '(.mpi-vector) data-linklet #f)
           (webify-module-bundle-entry 'decl 'linklet '((.mpi-vector)) '(phase-to-link-modules) decl-linklet #f))
     '(((x x)))
     '(y)
     phase0-linklet
     #t
     '()))
  (define inputs
    (webify-module-reports->discovered-resolved-linklet-inputs
     (list use-report)
     #:fetch-provider (lambda (name)
                        (check-equal? name 'dep)
                        dep-report)))
  (check-equal? (map webify-module-linklet-input-name inputs)
                '(use-dep dep))
  (check-equal? (webify-module-linklet-input-imports (car inputs))
                '((x dep x)))
  (define registry
    (webify-module-reports->discovered-registry
     (list use-report)
     #:fetch-provider (lambda (_name) dep-report)))
  (check-equal? (webify-module-registry-plan registry '(use-dep))
                '(dep use-dep)))

(test-case "stable module report graph registers and composes"
  (define dep-report
    (webify-module-report
     'dep
     '(#f)
     '(0)
     '()
     '()
     '(x)
     '(linklet () (x)
        (define-values (x) 10))
     #t
     '()))
  (define use-report
    (webify-module-report
     'use-dep
     '(#f)
     '(0)
     '()
     '((x))
     '(y)
     '(linklet (((x x))) (y)
        (define-values (y) x))
     #t
     '()))
  (define registry
    (webify-module-reports->registry (list dep-report use-report)))
  (check-equal? (webify-module-registry-plan registry '(use-dep))
                '(dep use-dep))
  (define loader (make-webify-module-loader registry))
  (define composition
    (webify-module-loader-instantiate!
     loader
     '(use-dep)
     #:serializable?-box     #f
     #:datum-intern?         #f
     #:target                #f
     #:allow-set!-undefined? #f
     #:unsafe-mode?          #f
     #:enforce-constant?     #t
     #:allow-inline?         #t
     #:no-prompt?            #f
     #:prim-knowns           test-prim-knowns
     #:primitives            test-primitives
     #:compiler-query        (lambda (v) #f)
     #:get-import-knowns     (lambda (key) (values #f #f #f))
     #:import-keys           #f))
  (check-true (webify-module-composition? composition))
  (define y-cell (webify-module-loader-lookup-export-cell loader 'use-dep 'y))
  (check-equal? y-cell 'webify-export-cell0$1)
  (define observed
    (webify-module-loader-observe loader '((use-dep y))))
  (check-not-false
   (member '("js-log" ("module-variable-ref" "webify-export-cell0$1"))
           (normalize-symbols observed)))
  (check-true (string-contains? (wat-string (comp (datum->syntax #f observed)))
                                "$module-variable-ref")))
