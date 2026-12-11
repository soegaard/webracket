#lang racket

;; Exercise the adopted metadata consumers with isolated compiler edits.
;; Never rewrite the working checkout while another build may be using it.
(require json rackunit racket/runtime-path
         "support/box-immutable-predicate-cases.rkt"
         "support/vector-predicate-cases.rkt"
         "support/constructor-predicate-cases.rkt"
         "support/constructor-call-cases.rkt"
         "support/unary-predicate-cases.rkt"
         (only-in "support/unary-comparison-cases.rkt" unary-comparison-cases)
         (only-in "support/typed-comparison-cases.rkt" typed-comparison-cases)
         (only-in "support/typed-count-cases.rkt" typed-count-cases)
         (only-in "support/primitive-arithmetic-cases.rkt" arithmetic-cases)
         (only-in "support/primitive-arithmetic-fold-cases.rkt" arithmetic-fold-cases)
         (only-in "support/primitive-pair-list-cases.rkt" pair-list-cases)
         (only-in "support/primitive-accessor-cases.rkt" accessor-cases accessor-ordinals)
         (only-in "support/primitive-list-call-cases.rkt" list-call-cases)
         (only-in "support/primitive-comparison-call-cases.rkt"
                  comparison-call-cases module-comparison-call-cases comparison-call-imports)
         (only-in "support/primitive-collection-cases.rkt" collection-call-cases module-collection-call-cases)
         (only-in "support/primitive-pair-selector-cases.rkt"
                  pair-selector-context-cases module-pair-selector-cases pair-selector-imports)
         (only-in "support/primitive-mutability-predicate-cases.rkt"
                  mutability-predicate-cases module-mutability-predicate-cases mutability-predicate-imports)
         (only-in "support/primitive-hash-cases.rkt"
                  hash-operation-cases module-hash-operation-cases hash-operation-imports)
         (only-in "support/primitive-unicode-cases.rkt" unicode-cases-for unicode-imports)
         (only-in "support/primitive-numeric-predicate-cases.rkt"
                  numeric-predicate-cases-for numeric-predicate-imports)
         (only-in "support/primitive-numeric-operation-cases.rkt"
                  numeric-operation-cases-for numeric-operation-imports)
         (only-in "support/primitive-elementary-math-cases.rkt"
                  elementary-math-cases-for elementary-math-imports)
         (only-in "support/primitive-fixnum-cases.rkt" fixnum-cases-for fixnum-core-imports)
         (only-in "support/primitive-flonum-cases.rkt" flonum-cases-for flonum-imports)
         (only-in "support/primitive-text-cases.rkt" text-cases-for text-imports)
         (only-in "support/primitive-port-cases.rkt" port-cases-for port-imports)
         (only-in "support/primitive-bulk-port-cases.rkt" bulk-port-cases-for bulk-port-imports)
         (only-in "support/primitive-path-cases.rkt" path-cases-for path-imports)
         (only-in "support/primitive-treelist-cases.rkt" treelist-cases-for treelist-imports)
         (only-in "support/primitive-vector-operation-cases.rkt" vector-operation-cases-for vector-operation-imports)
         (only-in "support/primitive-hash-traversal-cases.rkt" hash-traversal-cases-for hash-traversal-imports)
         (only-in "support/primitive-exception-cases.rkt"
                  exception-cases-for exception-imports exception-library-raise
                  exception-consumer-check exception-consumer-expected)
         (only-in "support/primitive-source-location-cases.rkt"
                  source-location-cases-for source-location-imports source-location-library-definition
                  source-location-consumer-check source-location-consumer-expected)
         (only-in "support/primitive-structure-cases.rkt"
                  structure-cases-for structure-imports structure-library-definitions structure-library-exports
                  structure-consumer-check structure-consumer-expected)
         (only-in "support/primitive-procedure-cases.rkt"
                  procedure-cases-for procedure-imports procedure-library-definition
                  procedure-consumer-check procedure-consumer-expected)
         (only-in "support/primitive-date-time-cases.rkt"
                  date-time-cases date-time-imports date-time-library-definition
                  date-time-consumer-check date-time-consumer-expected)
         (only-in "support/primitive-boolean-parameter-cases.rkt"
                  boolean-parameter-library-definition boolean-parameter-consumer-check
                  boolean-parameter-consumer-expected)
         (only-in "support/primitive-dynamic-parameter-cases.rkt"
                  dynamic-parameter-library-definition dynamic-parameter-consumer-check
                  dynamic-parameter-consumer-expected)
         (only-in "support/primitive-runtime-resource-cases.rkt"
                  runtime-resource-library-definition runtime-resource-consumer-check
                  runtime-resource-consumer-expected)
         (only-in "support/primitive-synchronization-cases.rkt"
                  synchronization-library-definition synchronization-consumer-check
                  synchronization-consumer-expected)
         "support/primitive-reviewed-single-result-cases.rkt"
         "support/primitive-positional-predicate-cases.rkt"
         (only-in "support/primitive-result-count-cases.rkt" predicate-result-count-cases)
         (only-in "support/primitive-fold-cases.rkt" unary-fold-cases)
         (only-in "support/primitive-remaining-fold-cases.rkt" remaining-fold-cache-cases)
         (only-in "support/primitive-repeatability-cases.rkt" unary-repeatability-cases)
         (only-in "support/primitive-semantics-validation.rkt" observation-definitions)
         (only-in "../pkgs/webracket-lib/compiler/build-modules.rkt" read-build-index)
         (only-in "../pkgs/webracket-lib/compiler/module-artifact.rkt" artifact-binary-path read-module-interface))

(define-runtime-path repo/relative "..")
(define repo (simplify-path repo/relative))
(define work (simplify-path (make-temporary-file "primitive-arity-cache-~a" 'directory (build-path repo "local"))))
(define scratch (build-path work "scratch"))
(define installation (build-path scratch "installation"))
(define source (build-path scratch "source"))
(define ordinary (build-path scratch "ordinary"))
(define separate (build-path scratch "separate"))
(define artifact-cache (build-path scratch "artifacts"))
(define operations '())
(define baseline-stdout #f)
(define base-expected "(#t #t seven 9 (3 4) #t (1 2) contract (#t #t #f) (#f 2) contract (#t #f #t #f) (42 42 1 arity arity) (42 42 1 arity arity) (42 42 42 arity arity (1 2) (arity 1)) (#t #t #t 1 arity arity arity (7 7)) (#t #t (#f 2) arity arity (#f 2)) (#t #t #t (#f 2) arity arity (#f 2)) (#f #f contract (#f (size fill)) #t) ((#t #t #f) (#t #t #f) (contract contract contract) ((#t #t #f) (vector mutable immutable)) (#t #f #t) foreign-predicate) (#t (#t 1) arity arity contract #f foreign-predicate #t) (#f (#f 1) arity arity contract #t foreign-predicate (#f #f 8 7)) ((#t (#t 1) arity arity contract #f foreign-predicate) (#f (#f 1) arity arity contract #t foreign-predicate) (#t #f #f 8 7)))\n#<void>\n")
(define reused-case-groups
  (list box-immutable-predicate-cases vector-predicate-cases constructor-predicate-cases constructor-single-result-cases
        unary-predicate-cases unary-fold-cases unary-repeatability-cases unary-comparison-cases
        (append typed-comparison-cases comparison-call-cases module-comparison-call-cases)
        typed-count-cases predicate-result-count-cases (append arithmetic-cases arithmetic-fold-cases)
        pair-list-cases accessor-cases list-call-cases
        (append collection-call-cases module-collection-call-cases
                mutability-predicate-cases module-mutability-predicate-cases)
        (append pair-selector-context-cases module-pair-selector-cases)
        (append hash-operation-cases module-hash-operation-cases)
        (unicode-cases-for #f #t)
        (numeric-predicate-cases-for #t)
        (numeric-operation-cases-for #t)
        (elementary-math-cases-for #t)
        (fixnum-cases-for #t)
        (flonum-cases-for #t)
        (text-cases-for #t)
        (port-cases-for #t)
        (bulk-port-cases-for #t)
        (path-cases-for #t)
        (treelist-cases-for #t)
        (vector-operation-cases-for #t)
        (hash-traversal-cases-for #t)
        (exception-cases-for #t)
        (source-location-cases-for #t)
        (structure-cases-for #t)
        (procedure-cases-for #t) date-time-cases reviewed-single-result-cases positional-predicate-cases
        remaining-fold-cache-cases))
(define expected
  (append (read (open-input-string base-expected))
          (for/list ([cases (in-list reused-case-groups)])
            (map (lambda (row) (list (car row) (caddr row))) cases))
          (list exception-consumer-expected source-location-consumer-expected structure-consumer-expected
                procedure-consumer-expected date-time-consumer-expected boolean-parameter-consumer-expected
                dynamic-parameter-consumer-expected runtime-resource-consumer-expected
                synchronization-consumer-expected '(5 7 #t 66 2 (67 68)))))
;; reused-library-text : string?
;;   Reuse the matrix cases in the source-free and cache-invalidated libraries.
(define reused-library-text
  (with-output-to-string
    (lambda ()
      (define observe-form
        (findf (lambda (form) (and (list? (cadr form)) (eq? (caadr form) 'observe-single-result)))
               observation-definitions))
      (write '(define (runtime-apply proc args) (apply proc args)))
      (newline)
      (write observe-form)
      (newline)
      (for ([name '(immutable-box-results vector-results constructor-predicate-results constructor-call-results
                    unary-predicate-results unary-fold-results unary-repeatability-results unary-comparison-results
                    typed-comparison-results typed-count-results predicate-count-results arithmetic-results
                    pair-list-results accessor-results list-call-results collection-results pair-selector-results
                    hash-operation-results unicode-results numeric-predicate-results
                    numeric-operation-results elementary-math-results fixnum-results flonum-results text-results
                    port-results bulk-port-results path-results treelist-results
                    vector-operation-results hash-traversal-results exception-results source-location-results
                    structure-results procedure-results date-time-results reviewed-single-results
                    positional-predicate-results remaining-fold-results)]
            [cases (in-list reused-case-groups)])
        (write `(define (,name)
                  (list ,@(for/list ([row (in-list cases)])
                             `(list ',(car row) (observe-single-result (lambda () ,(cadr row))))))))
        (newline)))))
(define main-text
  (format (string-append "#lang webracket/base\n(require \"library.rkt\" (only-in webracket/primitives syntax-srcloc))\n"
                         "(displayln (append (answer) (list ~s ~s ~s ~s ~s ~s ~s ~s ~s (catalog-result))))\n")
          exception-consumer-check source-location-consumer-check structure-consumer-check procedure-consumer-check
          date-time-consumer-check boolean-parameter-consumer-check dynamic-parameter-consumer-check
          runtime-resource-consumer-check synchronization-consumer-check))
(define library-text
  (string-append
   "#lang webracket/base\n"
   "(require (only-in racket/bool boolean=? symbol=?)\n"
   "         (only-in racket/base [unbox renamed-unbox] [bytes-ref renamed-bytes-ref] [vector-copy! renamed-vector-copy!])\n"
   (format "         ~s\n" `(only-in racket/list empty? rest ,@accessor-ordinals))
   "         (only-in webracket/primitives mutable-vector? immutable-vector? mutable-box? immutable-box?\n"
   "                  mutable-string? immutable-string? mutable-bytes? immutable-bytes?\n"
   "                  mutable-hash? immutable-hash?\n"
   "                  symbol->immutable-string keyword->immutable-string vector-empty? vector-copy))\n"
   (format "~s\n" (car pair-selector-imports))
   (format "~s\n" (car comparison-call-imports))
   (format "~s\n" (car (mutability-predicate-imports #f)))
   (format "~s\n" (car hash-operation-imports))
   (format "~s\n" (car unicode-imports))
   (format "~s\n" (car (numeric-predicate-imports #f)))
   (format "~s\n" (car numeric-operation-imports))
   (format "~s\n" (car elementary-math-imports))
   (format "~s\n" (car fixnum-core-imports))
   (format "~s\n" (car flonum-imports))
   (format "~s\n" (car text-imports))
   (format "~s\n" (car port-imports))
   (format "~s\n" (car bulk-port-imports))
   (format "~s\n" (car path-imports))
   (format "~s\n" (car treelist-imports))
   (format "~s\n" (car vector-operation-imports))
   (format "~s\n" (car hash-traversal-imports))
   (format "~s\n" (car exception-imports))
   (format "~s\n" (car source-location-imports))
   (format "~s\n" (car structure-imports))
   (format "~s\n" (car procedure-imports))
   (format "~s\n" (car date-time-imports))
   (format "~s\n" (car reviewed-single-result-imports))
   (format "~s\n" (car positional-predicate-imports))
   "(require (only-in webracket/primitives $stencil-vector? $system-stencil-vector? stencil-vector? stencil-vector-mask-width))\n"
   "(require (only-in webracket/primitives flrandom))\n"
   "(provide answer raise-library-exception published-located-syntax published-arity-procedure date-time-export boolean-parameter-export dynamic-parameter-export runtime-resource-export synchronization-export catalog-result)\n"
   "(define (catalog-result)\n"
   "  (define in (open-input-bytes #\"AB\"))\n"
   "  (define out (open-output-bytes))\n"
   "  (parameterize ([current-input-port in])\n"
   "    (define progress (port-progress-evt))\n"
   "    (peek-byte)\n"
   "    (list (apply string->number '(\"101\" 2)) (apply max '(1 7 2))\n"
   "          (apply port-commit-peeked (list 1 progress always-evt)) (read-byte)\n"
   "          (write-bytes #\"CD\" out) (bytes->list (get-output-bytes out)))))\n"
   (format "~s\n" procedure-library-definition)
   (format "~s\n" date-time-library-definition)
   (format "~s\n" boolean-parameter-library-definition)
   (format "~s\n" dynamic-parameter-library-definition)
   (format "~s\n" runtime-resource-library-definition)
   (format "~s\n" synchronization-library-definition)
   (format "~s\n" (cons 'provide structure-library-exports))
   (format "~s\n" exception-library-raise)
   (format "~s\n" source-location-library-definition)
   (apply string-append (map (lambda (form) (format "~s\n" form)) structure-library-definitions))
   "(define (predicate x) (let ([result (not x)]) result))\n"
   "(define (integer-test x) (let ([result (fixnum? x)]) result))\n"
   "(define (allocate-vector n) (let ([result (make-vector n 'seven)]) result))\n"
   "(define (allocate-box x) (let ([result (box x)]) result))\n"
   "(define (port) (let ([result (current-output-port)]) result))\n"
   "(define (read-element v i) (let ([result (vector-ref v i)]) result))\n"
   "(define (read-across-mutation) (define v (vector 1)) (define before (read-element v 0)) (vector-set! v 0 2) (list before (read-element v 0)))\n"
   "(define (boolean-results x) (list (boolean=? (not x) (not x)) (boolean=? (fixnum? x) (fixnum? x)) (fixnum? x)))\n"
   "(define (boolean-effects) (define count 0) (define result (boolean=? (not (begin (set! count (add1 count)) (= count 1))) (not (begin (set! count (add1 count)) (= count 1))))) (list result count))\n"
   "(define (boolean-shadow) (define (not x) 'truthy) (with-handlers ([exn:fail:contract? (lambda (e) 'contract)]) (boolean=? (not #f) (not #f))))\n"
   "(define (folded-results) (list (not #f) (not 0) (fixnum? 536870911) (fixnum? 536870912)))\n"
   "(define (discarded-result x) (let ([unused (not x)]) 42))\n"
   "(define (discarded-recursive-result x) (letrec ([unused (not x)]) 42))\n"
   "(define (discarded-effects) (define count 0) (not (begin (set! count (add1 count)) #f)) count)\n"
   "(define (discarded-error) (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity)]) (letrec ([unused (not (values))]) 42)))\n"
   "(define (discarded-shadow) (define (not x) (values x x)) (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity)]) (let ([unused (not #f)]) 42)))\n"
   "(define (discarded-results) (list (discarded-result #f) (discarded-recursive-result #t) (discarded-effects) (discarded-error) (discarded-shadow)))\n"
   "(define (discarded-fixnum-result x) (let ([unused (fixnum? x)]) 42))\n"
   "(define (discarded-fixnum-recursive-result) (letrec ([unused (fixnum? 17)]) 42))\n"
   "(define (discarded-fixnum-effects) (define count 0) (fixnum? (begin (set! count (add1 count)) #f)) count)\n"
   "(define (discarded-fixnum-error) (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity)]) (letrec ([unused (fixnum? (values))]) 42)))\n"
   "(define (discarded-fixnum-shadow) (define (fixnum? x) (values x x)) (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity)]) (let ([unused (fixnum? #f)]) 42)))\n"
   "(define (discarded-fixnum-results) (list (discarded-fixnum-result #f) (discarded-fixnum-recursive-result) (discarded-fixnum-effects) (discarded-fixnum-error) (discarded-fixnum-shadow)))\n"
   "(define (counted-error thunk) (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity)]) (thunk)))\n"
   "(define (counted-shadow) (let ([core-values values] [calls 0]) (define (values . args) (set! calls (add1 calls)) (core-values 8 9)) (define result (counted-error (lambda () (letrec ([unused (values 1)]) 42)))) (list result calls)))\n"
   "(define (counted-effects) (define events '()) (letrec-values ([(x y) (values (begin (set! events (cons 1 events)) 1) (begin (set! events (cons 2 events)) 2))]) (reverse events)))\n"
   "(define (counted-results) (list (letrec-values ([() (values)]) 42) (letrec ([unused (values 1)]) 42) (letrec-values ([(x y) (values 1 2)]) 42) (counted-error (lambda () (letrec ([unused (values 1 2)]) 42))) (counted-error (lambda () (letrec ([unused (values (values))]) 42))) (counted-effects) (counted-shadow)))\n"
   "(define (forward-value x) (values x))\n"
   "(define (forward-bound produce) (let ([x (values (produce))]) (list x x)))\n"
   "(define (forward-results) (define b (box 7)) (define calls 0) (define (produce) (set! calls (add1 calls)) b) (define result (forward-bound produce)) (list (eq? (forward-value b) b) (eq? (car result) b) (eq? (cadr result) b) calls (counted-error (lambda () (values (values)))) (counted-error (lambda () (forward-bound (lambda () (values 1 2))))) (counted-error (lambda () (values (values 1 2)))) (let ([values (lambda (x) (list x x))]) (values 7))))\n"
   "(define (repeated-not x) (boolean=? (not x) (not x)))\n"
   "(define (repeated-not-unknown produce) (boolean=? (not (produce)) (not (produce))))\n"
   "(define (repeated-not-state) (define calls 0) (define (produce) (set! calls (add1 calls)) (= calls 1)) (define result (repeated-not-unknown produce)) (list result calls))\n"
   "(define (repeated-not-shadow) (define calls 0) (define (not x) (set! calls (add1 calls)) (= calls 1)) (define result (boolean=? (not #f) (not #f))) (list result calls))\n"
   "(define (repeat-results) (list (repeated-not #f) (repeated-not 'truthy) (repeated-not-state) (counted-error (lambda () (repeated-not-unknown (lambda () (values))))) (counted-error (lambda () (repeated-not-unknown (lambda () (values #f #t))))) (repeated-not-shadow)))\n"
   "(define (repeated-fixnum x) (boolean=? (fixnum? x) (fixnum? x)))\n"
   "(define (repeated-fixnum-unknown produce) (boolean=? (fixnum? (produce)) (fixnum? (produce))))\n"
   "(define (repeated-fixnum-state) (define calls 0) (define (produce) (set! calls (add1 calls)) (if (= calls 1) 7 #f)) (define result (repeated-fixnum-unknown produce)) (list result calls))\n"
   "(define (repeated-fixnum-shadow) (define calls 0) (define (fixnum? x) (set! calls (add1 calls)) (= calls 1)) (define result (boolean=? (fixnum? 7) (fixnum? 7))) (list result calls))\n"
   "(define (repeat-fixnum-results) (list (repeated-fixnum -536870912) (repeated-fixnum 536870912) (repeated-fixnum 0.0) (repeated-fixnum-state) (counted-error (lambda () (repeated-fixnum-unknown (lambda () (values))))) (counted-error (lambda () (repeated-fixnum-unknown (lambda () (values 7 #f))))) (repeated-fixnum-shadow)))\n"
   "(define (vector-mutability n) (immutable? (make-vector n)))\n"
   "(define (vector-mutability/fill n fill) (immutable? (make-vector n fill)))\n"
   "(define (mutability-effects) (define events '()) (define result (immutable? (make-vector (begin (set! events (cons 'size events)) 0) (begin (set! events (cons 'fill events)) 7)))) (list result (reverse events)))\n"
   "(define (mutability-shadow) (define (make-vector n) (vector-immutable n)) (immutable? (make-vector 2)))\n"
   "(define (mutability-results) (list (vector-mutability 0) (vector-mutability/fill 2 'seven) (with-handlers ([exn:fail:contract? (lambda (e) 'contract)]) (vector-mutability -1)) (mutability-effects) (mutability-shadow)))\n"
   "(define (vector-predicate-defaults n) (list (vector? (make-vector n)) (mutable-vector? (make-vector n)) (immutable-vector? (make-vector n))))\n"
   "(define (vector-predicate-fills n fill) (list (vector? (make-vector n fill)) (mutable-vector? (make-vector n fill)) (immutable-vector? (make-vector n fill))))\n"
   "(define (vector-predicate-errors) (list (with-handlers ([exn:fail:contract? (lambda (e) 'contract)]) (vector? (make-vector -1))) (with-handlers ([exn:fail:contract? (lambda (e) 'contract)]) (mutable-vector? (make-vector -1))) (with-handlers ([exn:fail:contract? (lambda (e) 'contract)]) (immutable-vector? (make-vector -1)))))\n"
   "(define (vector-predicate-effects) (define events '()) (define result (list (vector? (make-vector (begin (set! events (cons 'vector events)) 0))) (mutable-vector? (make-vector (begin (set! events (cons 'mutable events)) 0))) (immutable-vector? (make-vector (begin (set! events (cons 'immutable events)) 0))))) (list result (reverse events)))\n"
   "(define (vector-predicate-shadow) (define (make-vector n) (vector-immutable n)) (list (vector? (make-vector 0)) (mutable-vector? (make-vector 0)) (immutable-vector? (make-vector 0))))\n"
   "(define (vector-predicate-outer-shadow) (define (vector? value) 'foreign-predicate) (vector? (make-vector 0)))\n"
   "(define (vector-predicate-results) (list (vector-predicate-defaults 0) (vector-predicate-fills 2 'seven) (vector-predicate-errors) (vector-predicate-effects) (vector-predicate-shadow) (vector-predicate-outer-shadow)))\n"
   "(define (boxed-predicate x) (box? (box x)))\n"
   "(define (boxed-predicate-effects) (define calls 0) (define result (box? (box (begin (set! calls (add1 calls)) 7)))) (list result calls))\n"
   "(define (boxed-predicate-shadow) (define (box x) x) (box? (box 7)))\n"
   "(define (boxed-predicate-outer-shadow) (define (box? x) 'foreign-predicate) (box? (box 7)))\n"
   "(define (boxed-predicate-results) (list (boxed-predicate 7) (boxed-predicate-effects) (counted-error (lambda () (box? (box (values))))) (counted-error (lambda () (box? (box (values 1 2))))) (with-handlers ([exn:fail:contract? (lambda (e) 'contract)]) (box? (box (car #f)))) (boxed-predicate-shadow) (boxed-predicate-outer-shadow) (let ([x (box 7)]) (and (box? x) (not (immutable? x))))))\n"
   "(define (boxed-mutability x) (immutable? (box x)))\n"
   "(define (boxed-mutability-effects) (define calls 0) (define result (immutable? (box (begin (set! calls (add1 calls)) 7)))) (list result calls))\n"
   "(define (boxed-mutability-shadow) (define (box x) (box-immutable x)) (immutable? (box 7)))\n"
   "(define (boxed-mutability-outer-shadow) (define (immutable? x) 'foreign-predicate) (immutable? (box 7)))\n"
   "(define (boxed-mutability-identity) (define a (box 7)) (define b (box 7)) (set-box! a 8) (list (immutable? a) (eq? a b) (unbox a) (unbox b)))\n"
   "(define (boxed-mutability-results) (list (boxed-mutability 7) (boxed-mutability-effects) (counted-error (lambda () (immutable? (box (values))))) (counted-error (lambda () (immutable? (box (values 1 2))))) (with-handlers ([exn:fail:contract? (lambda (e) 'contract)]) (immutable? (box (car #f)))) (boxed-mutability-shadow) (boxed-mutability-outer-shadow) (boxed-mutability-identity)))\n"
   "(define (boxed-kind-mutable x) (mutable-box? (box x)))\n"
   "(define (boxed-kind-mutable-effects) (define calls 0) (define result (mutable-box? (box (begin (set! calls (add1 calls)) 7)))) (list result calls))\n"
   "(define (boxed-kind-mutable-shadow) (define (box x) (box-immutable x)) (mutable-box? (box 7)))\n"
   "(define (boxed-kind-mutable-outer-shadow) (define (mutable-box? x) 'foreign-predicate) (mutable-box? (box 7)))\n"
   "(define (boxed-kind-mutable-results) (list (boxed-kind-mutable 7) (boxed-kind-mutable-effects) (counted-error (lambda () (mutable-box? (box (values))))) (counted-error (lambda () (mutable-box? (box (values 1 2))))) (with-handlers ([exn:fail:contract? (lambda (e) 'contract)]) (mutable-box? (box (car #f)))) (boxed-kind-mutable-shadow) (boxed-kind-mutable-outer-shadow)))\n"
   "(define (boxed-kind-immutable x) (immutable-box? (box x)))\n"
   "(define (boxed-kind-immutable-effects) (define calls 0) (define result (immutable-box? (box (begin (set! calls (add1 calls)) 7)))) (list result calls))\n"
   "(define (boxed-kind-immutable-shadow) (define (box x) (box-immutable x)) (immutable-box? (box 7)))\n"
   "(define (boxed-kind-immutable-outer-shadow) (define (immutable-box? x) 'foreign-predicate) (immutable-box? (box 7)))\n"
   "(define (boxed-kind-immutable-results) (list (boxed-kind-immutable 7) (boxed-kind-immutable-effects) (counted-error (lambda () (immutable-box? (box (values))))) (counted-error (lambda () (immutable-box? (box (values 1 2))))) (with-handlers ([exn:fail:contract? (lambda (e) 'contract)]) (immutable-box? (box (car #f)))) (boxed-kind-immutable-shadow) (boxed-kind-immutable-outer-shadow)))\n"
   "(define (boxed-kind-identity) (define a (box 7)) (define b (box 7)) (set-box! a 8) (list (mutable-box? a) (immutable-box? a) (eq? a b) (unbox a) (unbox b)))\n"
   "(define (boxed-kind-results) (list (boxed-kind-mutable-results) (boxed-kind-immutable-results) (boxed-kind-identity)))\n"
   reused-library-text
   "(define (answer) (list (predicate #f) (integer-test 7) (read-element (allocate-vector 1) 0) (unbox (allocate-box 9)) (call-with-values (lambda () (values 3 4)) list) (output-port? (port)) (read-across-mutation) (with-handlers ([exn:fail:contract? (lambda (e) 'contract)]) (read-element (vector) 0)) (boolean-results #f) (boolean-effects) (boolean-shadow) (folded-results) (discarded-results) (discarded-fixnum-results) (counted-results) (forward-results) (repeat-results) (repeat-fixnum-results) (mutability-results) (vector-predicate-results) (boxed-predicate-results) (boxed-mutability-results) (boxed-kind-results) (immutable-box-results) (vector-results) (constructor-predicate-results) (constructor-call-results) (unary-predicate-results) (unary-fold-results) (unary-repeatability-results) (unary-comparison-results) (typed-comparison-results) (typed-count-results) (predicate-count-results) (arithmetic-results) (pair-list-results) (accessor-results) (list-call-results) (collection-results) (pair-selector-results) (hash-operation-results) (unicode-results) (numeric-predicate-results) (numeric-operation-results) (elementary-math-results) (fixnum-results) (flonum-results) (text-results) (port-results) (bulk-port-results) (path-results) (treelist-results) (vector-operation-results) (hash-traversal-results) (exception-results) (source-location-results) (structure-results) (procedure-results) (date-time-results) (reviewed-single-results) (positional-predicate-results) (remaining-fold-results)))\n"))

;; put! : path? string? -> void?
;;   Write owned fixture files below local/.
(define (put! path text)
  (make-directory* (path-only path))
  (display-to-file text path #:exists 'replace))

;; copy-installation! : -> void?
;;   Copy compiler/provider sources and assets without build outputs or bytecode.
(define (copy-installation!)
  (for ([relative '("pkgs/webracket-lib" "pkgs/webracket" "racket-src")])
    (define root (build-path repo relative))
    (for ([path (in-directory root (lambda (path) (not (equal? (file-name-from-path path) (string->path "compiled")))))]
          #:when (and (file-exists? path) (member (path-get-extension path) '(#".rkt" #".rktl" #".js" #".ffi"))))
      (define target (build-path installation (find-relative-path repo path)))
      (make-directory* (path-only target))
      (copy-file path target)))
  (copy-file (build-path repo "webracket.rkt") (build-path installation "webracket.rkt")))

;; invoke! : string? path? list? -> (values string? string?)
;;   Retain complete command receipts and elapsed time, requiring successful exit.
(define (invoke! label executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define start (current-inexact-monotonic-milliseconds))
  (define status
    (parameterize ([current-directory installation] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (putenv "PLTCOLLECTS"
              (string-append (path->string (build-path installation "pkgs")) ":"
                             (or (getenv "PLTCOLLECTS") "")))
      ;; New bytecode for the copied compiler belongs to scratch. Reuse valid
      ;; existing host dependencies through the runner's inherited roots.
      (putenv "PLTCOMPILEDROOTS"
              (string-append (path->string (build-path scratch "host-bytecode")) ":"
                             (or (getenv "PLTCOMPILEDROOTS") "")))
      (apply system*/exit-code executable (map ~a args))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (put! (build-path work (string-append label ".stdout.log")) stdout)
  (put! (build-path work (string-append label ".stderr.log")) stderr)
  (define elapsed (- (current-inexact-monotonic-milliseconds) start))
  (set! operations (cons (hasheq 'case label 'status status 'milliseconds elapsed 'arguments (map ~a args)) operations))
  (unless (zero? status) (error 'primitive-arity-cache "~a: ~a~a" label stdout stderr))
  (printf "~a: ~a ms\n" label elapsed)
  (flush-output)
  (values stdout stderr))

;; compile! : string? list? -> (values string? string?)
;;   Use the normal CLI, selecting the copied installation's collections first.
(define (compile! label args)
  (invoke! label (find-system-path 'exec-file)
           (append (list "-y" (build-path installation "webracket.rkt")) args)))

;; check-run! : string? path? -> void?
;;   Check the returned datum and require identical output across cache runs.
(define (check-run! label host)
  (define-values (out err) (invoke! (string-append label "-run") (find-executable-path "node") (list host)))
  (define in (open-input-string out))
  (check-equal? err "" label)
  ;; Native and Wasm printers can choose different spellings for a flonum.
  (check-equal? (read in) expected label)
  (check-equal? (port->string in) "\n#<void>\n" label)
  (if baseline-stdout
      (check-equal? out baseline-stdout label)
      (set! baseline-stdout out)))

;; ordinary! : string? boolean? [#:bridge-miss? boolean?] -> void?
;;   Require an actual output-cache hit or miss, then check the resulting program.
(define (ordinary! label hit? #:bridge-miss? [bridge-miss? #f])
  (define-values (out err)
    (compile! label (list "--node" "--no-stdlib" "--no-io-format-provider" "--enable-simplify" "--verbose"
                          "--provider-cache-dir" (build-path scratch "ordinary-cache")
                          "--runtime-provider-cache-dir" (build-path scratch "runtime-cache")
                          "--dest" ordinary (build-path source "main.rkt"))))
  (check-equal? (regexp-match? #rx"compiled output cache hit:" err) hit? label)
  (unless hit? (check-true (regexp-match? #rx"compiled output cache write:" err) label))
  (when bridge-miss? (check-regexp-match #rx"module bridge result miss:" err label))
  (check-run! label (build-path ordinary "main.js")))

;; separate! : string? (or/c 'warm 'expand 'compile) [path?] [path?] [list?] -> hash?
;;   Assert measured work on real separate builds and preserve their manifests.
(define (separate! label work-kind [root (build-path source "main.rkt")] [dest separate] [extra '()])
  ;; Defaults: original source/destination, no extra artifact-only arguments.
  (define-values (out err)
    (compile! label (append (list "--node" "--separate-modules" "--enable-simplify" "--jobs" "1" "--prefix" "arity"
                                 "--project-root" (path-only root) "--artifact-cache" artifact-cache "--dest" dest)
                           extra (list root))))
  (check-equal? out "" label)
  (check-equal? err "" label)
  (define result (call-with-input-file (build-path dest "build.json") read-json))
  (put! (build-path work (string-append label ".build.json")) (jsexpr->string result))
  (case work-kind
    [(warm expand)
     (for ([field '(compilerInvocations compilations assemblies links)])
       (check-equal? (hash-ref result field) 0 (format "~a ~a" label field)))
     (define expansions (hash-ref result 'expansions))
     (if (eq? work-kind 'expand)
         (check-true (positive? expansions) label)
         (check-equal? expansions 0 label))]
    [(compile)
     (check-true (positive? (hash-ref result 'compilations)) label)
     (check-true (positive? (hash-ref result 'assemblies)) label)])
  (printf "~a actual work: expansions ~a, compilations ~a, assemblies ~a, links ~a\n"
          label (hash-ref result 'expansions) (hash-ref result 'compilations)
          (hash-ref result 'assemblies) (hash-ref result 'links))
  (check-run! label (string->path (hash-ref result 'host)))
  result)

;; change-implementation! : string? -> void?
;;   Change only one copied compiler input, making size and mtime changes explicit.
(define (change-implementation! name)
  (define path (build-path installation "pkgs/webracket-lib/compiler" name))
  (define old-time (file-or-directory-modify-seconds path))
  (define comment (if (equal? (path-get-extension path) #".js") "//" ";;"))
  (cond
    [(equal? name "private/primitive-semantics.rkt")
     ;; Reorder two real cases of the padded call. The same calls must still work
     ;; after both caches rebuild against the edited description.
     (define original (file->string path))
     (define old "(define-port-semantics port-progress-evt\n  [signatures [() -> (values any)] [([p input-port]) -> (values any)]]")
     (define new "(define-port-semantics port-progress-evt\n  [signatures [([p input-port]) -> (values any)]\n              [() -> (values any)]]")
     (unless (string-contains? original old) (error 'change-implementation! "missing port-progress-evt cases"))
     (put! path (string-replace original old new))]
    [else
     (call-with-output-file path (lambda (out) (fprintf out "\n~a Isolated arity cache invalidation probe.\n" comment))
       #:exists 'append)])
  (file-or-directory-modify-seconds path (max (add1 old-time) (current-seconds))))

;; remove-scratch! : path? -> void?
;;   Retry cleanup if a desktop metadata file appears during directory removal.
(define (remove-scratch! path)
  (with-handlers ([exn:fail:filesystem?
                   (lambda (_) (delete-directory/files path #:must-exist? #f))])
    (delete-directory/files path #:must-exist? #f)))

;; selected-cache-edits : (listof (list/c string? string?)) -> (listof (list/c string? string?))
;;   Run all edits by default, or select individual edits for a focused migration check.
(define (selected-cache-edits edits)
  (define focus (getenv "WEBRACKET_TEST_CACHE_EDITS"))
  (cond
    [(not focus) edits]
    [else
     (define labels (string-split focus ","))
     (when (null? labels) (error 'selected-cache-edits "expected at least one edit label"))
     (for/list ([label (in-list labels)])
       (or (findf (lambda (edit) (equal? label (cadr edit))) edits)
           (error 'selected-cache-edits "unknown edit label: ~s" label)))]))

(test-case "metadata and adapter edits invalidate caches; unchanged and source-free builds reuse them"
  (dynamic-wind
    void
    (lambda ()
      (copy-installation!)
      (define reference-relative "test/support/primitive-reflection-reference.rkt")
      (define reflection-reference (build-path installation reference-relative))
      (put! reflection-reference (file->string (build-path repo reference-relative)))
      (put! (build-path source "main.rkt") main-text)
      (put! (build-path source "library.rkt") library-text)
      (ordinary! "ordinary-cold" #f)
      (ordinary! "ordinary-warm" #t)
      (define first (separate! "separate-cold" 'compile))
      (separate! "separate-warm" 'warm)
      (put! reflection-reference (string-append (file->string reflection-reference)
                                                "\n;; Edit the independent test reference.\n"))
      (ordinary! "ordinary-test-reference-edit" #t)
      (separate! "separate-test-reference-edit" 'warm)
      ;; A façade edit invalidates expansion. A comment-only edit leaves the
      ;; normalized program and the independently compiled Wasm reusable.
      (change-implementation! "../../webracket/primitives.rkt")
      (separate! "separate-primitive-facade-edit" 'expand)
      (separate! "separate-primitive-facade-warm" 'warm)
      (ordinary! "ordinary-primitive-facade-edit" #f)
      (ordinary! "ordinary-primitive-facade-warm" #t)
      (for ([edit (selected-cache-edits
                   '(["compiler.rkt" "compiler"]
                    ["private/primitive-inventory.rkt" "primitive-inventory"]
                    ["private/primitive-semantics.rkt" "metadata"]
                    ["private/primitive-behavior-facts.rkt" "behavior-catalog"]
                    ["private/primitive-arity.rkt" "arity-adapter"]
                    ["private/primitive-optional-call.rkt" "optional-call-adapter"]
                    ["private/primitive-single-result.rkt" "result-adapter"]
                    ["runtime-wasm/runtime-primitives.rkt" "runtime-primitive-initializers"]
                    ["private/primitive-list-result.rkt" "list-result-adapter"]
                    ["private/primitive-accessor-result.rkt" "accessor-adapter"]
                    ["private/define-foreign.rkt" "ffi-wrappers"]
                    ["private/primitive-arithmetic-result.rkt" "arithmetic-adapter"]
                    ["runtime-wasm/core/numbers.rkt" "number-runtime"]
                    ["runtime-wasm/core/fixnums.rkt" "fixnum-runtime"]
                    ["runtime-wasm/core/flonums.rkt" "flonum-runtime"]
                    ["runtime-wasm/core/characters.rkt" "character-runtime"]
                    ["runtime-wasm/core/strings.rkt" "string-runtime"]
                    ["runtime-wasm/core/bytes.rkt" "byte-string-runtime"]
                    ["runtime-wasm/core/ports.rkt" "port-runtime"]
                    ["runtime-wasm/core/paths.rkt" "path-runtime"]
                    ["runtime-wasm/core/treelists.rkt" "treelist-runtime"]
                    ["runtime-wasm/core/lists.rkt" "list-runtime"]
                    ["webify/module-extractor-spike.rkt" "module-extractor"]
                    ["webify/lower.rkt" "module-lowering"]
                    ["runtime-wasm/core/symbols.rkt" "symbol-runtime"]
                    ["runtime-wasm/core/keywords.rkt" "keyword-runtime"]
                    ["runtime-wasm/core/vectors.rkt" "vector-runtime"]
                    ["runtime-wasm/core/hashes.rkt" "generic-hash-runtime"]
                    ["runtime-wasm/core/immutable-hashes.rkt" "immutable-hash-runtime"]
                    ["runtime-wasm/core/mutable-hashes.rkt" "hash-runtime"]
                    ["runtime-wasm/core/exceptions.rkt" "exception-runtime"]
                    ["runtime-wasm/core/locations.rkt" "source-location-runtime"]
                    ["runtime-wasm/core/syntax.rkt" "syntax-runtime"]
                    ["runtime-wasm/core/structs.rkt" "structure-runtime"]
                    ["runtime-wasm/core/procedures.rkt" "procedure-invoker-runtime"]
                    ["runtime-wasm/core/random.rkt" "random-runtime"]
                    ["runtime-wasm/core/threads.rkt" "thread-cell-runtime"]
                    ["runtime-wasm/core/loggers.rkt" "logging-runtime"]
                    ["runtime-wasm/core/events.rkt" "synchronization-runtime"]
                    ["runtime-wasm/core/time.rkt" "date-time-runtime"]
                    ["runtime-wasm/core/parameters.rkt" "policy-parameter-runtime"]
                    ["runtime-js/imports.js" "host-date-bridge"]
                    ["runtime-wasm/core/formatter-error-closure.rkt" "procedure-formatting-closure"]
                    ["runtime-wasm/core/formatting.rkt" "procedure-formatting-runtime"]
                    ["runtime-wasm/shared-types.rkt" "wasm-shared-types"]
                    ["legacy-stdlib/exceptions.rkt" "exception-stdlib"]
                    ["private/primitive-boolean-result.rkt" "boolean-adapter"]
                    ["private/primitive-fold.rkt" "fold-adapter"]
                    ["private/primitive-discard.rkt" "discard-adapter"]
                    ["private/primitive-result-count.rkt" "count-adapter"]
                    ["private/primitive-values-identity.rkt" "identity-adapter"]
                    ["private/primitive-repeatability.rkt" "repeatability-adapter"]
                    ["private/primitive-comparison-result.rkt" "comparison-result-adapter"]
                    ["private/primitive-result-mutability.rkt" "mutability-adapter"]
                    ["private/primitive-result-predicate.rkt" "predicate-adapter"]
                    ["private/primitive-constructor-result.rkt" "constructor-result-adapter"]))])
        (define label (cadr edit))
        (change-implementation! (car edit))
        (ordinary! (string-append "ordinary-" label "-edit") #f
                   #:bridge-miss? (and (member label '("module-extractor" "module-lowering")) #t))
        (ordinary! (string-append "ordinary-" label "-warm") #t)
        (define rebuilt (separate! (string-append "separate-" label "-edit") 'compile))
        (check-equal? (hash-ref rebuilt 'compilations) (hash-ref first 'compilations))
        (separate! (string-append "separate-" label "-warm") 'warm))
      ;; Publish the dependency, then remove its source. A new consumer may use
      ;; the interface/expansion artifacts, but cannot read library.rkt.
      (define package (build-path scratch "published"))
      (make-directory* package)
      (copy-directory/files (build-path separate "artifacts") (build-path package "artifacts"))
      (define index (call-with-input-file (build-path separate "artifact-index.rktd") read))
      (define index-path (build-path package "artifact-index.rktd"))
      (put! index-path (format "~s" (hash-set index 'modules (hash-remove (hash-ref index 'modules) 'arity/main))))
      (delete-file (build-path source "library.rkt"))
      (check-false (file-exists? (build-path source "library.rkt")))
      (define consumer (build-path scratch "consumer/main.rkt"))
      (put! consumer main-text)
      (define extra (list "--artifact-only" "--artifact-index" index-path))
      (define dest (build-path scratch "source-free"))
      (define source-free (separate! "source-free" 'compile consumer dest extra))
      (check-equal? (hash-ref source-free 'compilations) 1)
      (separate! "source-free-warm" 'warm consumer dest extra)
      (define modules (hash-ref (read-build-index index-path) 'modules))
      (define interface (hash-ref (hash-ref modules 'arity/library) 'runtime))
      (define binary (artifact-binary-path interface (read-module-interface interface)))
      (delete-file binary)
      (define recovery-dest (build-path scratch "source-free-recovery"))
      (define recovered (separate! "source-free-recovery" 'compile consumer recovery-dest extra))
      (define events (hash-ref recovered 'events))
      (define recovered-modules
        (for/list ([event (in-list events)] #:when (equal? (hash-ref event 'stage) "recover"))
          (hash-ref event 'module)))
      ;; The in-hash case can also need its sequence checker from the published
      ;; expansion graph when recovering the library.
      (check-not-false (member "arity/library" recovered-modules))
      (check-equal? (remove* '("arity/library" "webracket/private/for-hash-checks") recovered-modules) '())
      (check-equal? (hash-ref recovered 'recoveries) (length (remove-duplicates recovered-modules)))
      (define compiled-modules
        (for/list ([event (in-list events)] #:when (equal? (hash-ref event 'stage) "compile"))
          (hash-ref event 'module)))
      (check-equal? (sort compiled-modules string<?) (sort (cons "arity/main" recovered-modules) string<?))
      (check-equal? (hash-ref recovered 'compilations) (length compiled-modules))
      (check-equal? (hash-ref recovered 'expansions) 1)
      (check-false (file-exists? (build-path source "library.rkt")))
      (check-false (file-exists? binary))
      (separate! "source-free-recovery-warm" 'warm consumer recovery-dest extra)
      (void))
    (lambda () (remove-scratch! scratch))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations (reverse operations) 'scratchRemoved (not (directory-exists? scratch)) 'browsers '()) out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
