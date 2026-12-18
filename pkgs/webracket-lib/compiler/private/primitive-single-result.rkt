#lang racket/base

;; See docs/primitive-semantics.md. This adapter exposes only whether every
;; declared call shape returns one value normally, never permission to discard
;; evaluation, omit argument checks, or assume that a call succeeds.
(require racket/match
         (only-in "primitive-semantics.rkt"
                  primitive-semantics-table primitive-semantics-ref primitive-approved-core-names
                  primitive-semantics-signatures primitive-signature-results))

(provide primitive-single-result-pilot-names
         make-primitive-single-result-table primitive-single-result-ref
         primitive-single-result-binding-key current-primitive-single-result-mode)

(define primitive-single-result-pilot-names
  (primitive-approved-core-names 'single-result 'single-result-or-nonreturn))

(define primitive-single-result-refusal-names
  (primitive-approved-core-names 'refuse-single-result))

(define primitive-single-result-reviewed-names
  (append primitive-single-result-pilot-names primitive-single-result-refusal-names))

(define primitive-single-result-nonreturn-names
  (primitive-approved-core-names 'single-result-or-nonreturn))

;; make-primitive-single-result-table : hash? -> immutable-hash?
;;   Project a one-result proof or an explicit refusal for each reviewed entry.
(define (make-primitive-single-result-table table)
  (for/hash ([name (in-list primitive-single-result-reviewed-names)])
    (define key (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-single-result "missing approved declaration: ~s" key))
    (define signatures (primitive-semantics-signatures entry))
    (define single?
      (and (pair? signatures)
           (for/and ([signature (in-list signatures)])
             (match (primitive-signature-results signature)
               [(list 'values _) #t]
               ['never (and (memq name primitive-single-result-nonreturn-names) #t)]
               [_ #f]))))
    (when (and single? (memq name primitive-single-result-refusal-names))
      (error 'primitive-single-result "unexpected single result for ~s" key))
    (values key single?)))

(define pilot-results (make-primitive-single-result-table primitive-semantics-table))

;; current-primitive-single-result-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select the migration path for verification, without adding a CLI option.
(define current-primitive-single-result-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-single-result-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-single-result-ref : any/c (-> boolean?) [#:results hash?] -> boolean?
;;   Use approved core proofs, distinguishing unknown (#f) from an absent entry.
;; The caller certifies internal core keys; source syntax needs binding checks.
;; The optional projection defaults to the live pilot and supports negative tests.
(define (primitive-single-result-ref key legacy #:results [results pilot-results])
  (define adopted? (hash-has-key? results key))
  (define single? (hash-ref results key #f))
  (case (current-primitive-single-result-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     ;; Legacy reflection can leave these result counts unknown.
     ;; The reviewed core lowerings each return one value normally.
     ;; Comparison still returns the independent legacy answer.
     (define reviewed-refinement?
       (and (member key '((core boxed) (core unboxed)
                          (core unsafe-vector-ref) (core unsafe-vector*-ref)
                          (core unsafe-struct?) (core unsafe-sealed-struct?)
                          (core vector-ref) (core string->symbol) (core reverse) (core string-find)
                          (core append) (core member) (core assoc) (core assq) (core assv)
                          (core remove) (core remq) (core remv)
                          (core boolean=?) (core string=?) (core symbol=?) (core string-ci=?)
                          (core string<?) (core string<=?) (core string>?) (core string>=?)
                          (core unbox) (core vector-empty?)
                          (core hash-empty?) (core hash-has-key?) (core hash-set) (core hash-set!)
                          (core hash-remove) (core hash-remove!) (core hash-clear!)
                          (core double-flonum?) (core fixnum-for-every-system?) (core fxzero?)
                          (core positive-integer?) (core negative-integer?) (core nonpositive-integer?)
                          (core nonnegative-integer?) (core natural?) (core odd?)
                          (core quotient) (core remainder)
                          (core floor) (core ceiling) (core truncate)
                          (core exact-round) (core exact-floor) (core exact-ceiling) (core exact-truncate)
                          (core bitwise-first-bit-set) (core bitwise-bit-field) (core integer-length)
                          (core nan?) (core infinite?) (core exact->inexact) (core rationalize)
                          (core magnitude) (core angle) (core conjugate) (core sqrt) (core exp) (core log)
                          (core sin) (core cos) (core tan) (core asin) (core acos) (core atan)
                          (core most-positive-fixnum) (core most-negative-fixnum)
                          (core flfloor) (core flceiling) (core fltruncate)
                          (core flexp) (core flsqrt) (core flsin) (core flcos) (core fltan)
                          (core flasin) (core flacos) (core flexpt) (core flbit-field)
                          (core bytes-append*) (core string-append*) (core string->bytes/locale)
                          (core string->uninterned-symbol)
                          (core port?) (core input-port?) (core output-port?)
                          (core byte-ready?) (core char-ready?)
                          (core open-input-string) (core open-output-string) (core open-output-bytes)
                          (core get-output-string) (core close-input-port) (core close-output-port)
                          (core port-count-lines!)
                          (core read-byte) (core read-char) (core peek-byte) (core peek-char)
                          (core read-bytes) (core read-string)
                          (core read-bytes!) (core read-string!) (core read-bytes-avail!) (core read-bytes-avail!*)
                          (core peek-bytes) (core peek-string)
                          (core peek-bytes!) (core peek-string!) (core peek-bytes-avail!) (core peek-bytes-avail!*)
                          (core read-line) (core read-bytes-line) (core write-bytes) (core write-string)
                          (core flush-output) (core terminal-port?)
                          (core port-commit-peeked) (core write-bytes-avail-evt) (core write-bytes-avail/enable-break)
                          (core path-string?) (core path-element?) (core path-has-extension?)
                          (core path->string) (core string->path-element) (core bytes->path-element)
                          (core path-element->string) (core explode-path) (core path-only)
                          (core path-replace-extension) (core path-add-extension)
                          (core path-get-extension) (core path-replace-suffix) (core path-add-suffix)
                          (core treelist?) (core treelist) (core make-treelist) (core treelist-empty?)
                          (core treelist-length) (core treelist-ref) (core treelist-first) (core treelist-last)
                          (core treelist-add) (core treelist-set) (core treelist-take) (core treelist-drop)
                          (core treelist-append) (core treelist-cons) (core treelist-insert) (core treelist-delete)
                          (core treelist-take-right) (core treelist-drop-right) (core treelist-sublist)
                          (core treelist-reverse) (core treelist-rest) (core treelist-append*) (core treelist-flatten)
                          (core vector->treelist) (core treelist->vector) (core list->treelist) (core treelist->list)
                          (core treelist-sort) (core treelist-map) (core treelist-for-each) (core treelist-filter)
                          (core treelist-find) (core treelist-member?) (core treelist-index-of)
                          (core vector*-ref) (core vector*-set!) (core vector-append) (core vector-extend)
                          (core vector-take) (core vector-take-right) (core vector-drop) (core vector-drop-right)
                          (core vector-memq) (core vector-memv)
                          (core build-vector) (core vector-map) (core vector-map!) (core vector-count)
                          (core vector-argmin) (core vector-argmax) (core vector-filter) (core vector-filter-not)
                          (core vector-member)
                          (core equal?) (core equal-always?) (core eq-hash-code) (core eqv-hash-code)
                          (core hash-iterate-key) (core hash-iterate-value) (core hash-iterate-pair)
                          (core hash->list) (core hash-keys) (core hash-values) (core hash-keys-subset?)
                          (core hash-ref!) (core hash-update) (core hash-update!) (core hash-for-each)
                          (core hash-map) (core hash-filter) (core hash-filter-keys) (core hash-filter-values)
                          (core exn) (core make-exn) (core exn:fail) (core make-exn:fail)
                          (core exn:fail:contract) (core make-exn:fail:contract)
                          (core exn:fail:contract:arity) (core make-exn:fail:contract:arity)
                          (core exn:fail:contract:continuation) (core make-exn:fail:contract:continuation)
                          (core exn:fail:contract:divide-by-zero) (core make-exn:fail:contract:divide-by-zero)
                          (core exn:fail:contract:non-fixnum-result) (core make-exn:fail:contract:non-fixnum-result)
                          (core exn:fail:contract:variable) (core make-exn:fail:contract:variable)
                          (core exn-message) (core exn-continuation-marks) (core exn:fail:contract:variable-id)
                          (core exn:fail:read) (core make-exn:fail:read)
                          (core exn:fail:read:eof) (core make-exn:fail:read:eof)
                          (core exn:fail:read:non-char) (core make-exn:fail:read:non-char)
                          (core exn:fail:read-srclocs)
                          (core exn:fail:out-of-memory) (core make-exn:fail:out-of-memory)
                          (core exn:fail:unsupported) (core make-exn:fail:unsupported)
                          (core exn:fail:user) (core make-exn:fail:user)
                          (core exn:fail:filesystem) (core make-exn:fail:filesystem)
                          (core exn:fail:filesystem:exists) (core make-exn:fail:filesystem:exists)
                          (core exn:fail:filesystem:version) (core make-exn:fail:filesystem:version)
                          (core exn:fail:filesystem:errno) (core make-exn:fail:filesystem:errno)
                          (core exn:fail:filesystem:missing-module) (core make-exn:fail:filesystem:missing-module)
                          (core exn:fail:network) (core make-exn:fail:network)
                          (core exn:fail:network:errno) (core make-exn:fail:network:errno)
                          (core exn:fail:filesystem:errno-errno) (core exn:fail:filesystem:missing-module-path)
                          (core exn:fail:network:errno-errno) (core exn:fail:filesystem:missing-module?)
                          (core exn:fail:syntax) (core make-exn:fail:syntax)
                          (core exn:fail:syntax:missing-module) (core make-exn:fail:syntax:missing-module)
                          (core exn:fail:syntax:unbound) (core make-exn:fail:syntax:unbound)
                          (core exn:fail:syntax-exprs) (core exn:fail:syntax:missing-module-path)
                          (core exn:fail:syntax?) (core exn:fail:syntax:missing-module?) (core exn:fail:syntax:unbound?)
                          (core srcloc) (core make-srcloc) (core srcloc-source) (core srcloc-line)
                          (core srcloc-column) (core srcloc-position) (core srcloc-span) (core srcloc->string)
                          (core syntax?) (core identifier?) (core datum->syntax) (core syntax-e)
                          (core syntax->datum) (core syntax->list)
                          (core syntax-source) (core syntax-line) (core syntax-column) (core syntax-position)
                          (core syntax-span) (core syntax-srcloc) (core syntax-srclocs)
                          (core exn:srclocs-accessor)
                          (core make-prefab-struct) (core prefab-key?)
                          (core prefab-struct-key) (core prefab-struct-type-key+field-count)
                          (core procedure-struct-type?) (core arity-at-least-value)
                          (core procedure-arity) (core procedure-arity-mask)
                          (core procedure-reduce-arity) (core procedure-reduce-arity-mask)
                          (core compose) (core compose1) (core procedure-rename) (core procedure-realm) (core identity)
                          (core date) (core make-date) (core date*) (core make-date*)
                          (core date-second) (core date-minute) (core date-hour) (core date-day) (core date-month)
                          (core date-year) (core date-week-day) (core date-year-day) (core date-dst?)
                          (core date-time-zone-offset) (core date*-nanosecond) (core date*-time-zone-name)
                          (core current-process-milliseconds) (core current-date)
                          (core read-square-bracket-as-paren) (core read-curly-brace-as-paren)
                          (core read-square-bracket-with-tag) (core read-curly-brace-with-tag)
                          (core read-accept-reader) (core read-accept-lang)
                          (core read-accept-compiled) (core read-accept-box)
                          (core read-accept-bar-quote) (core read-accept-graph)
                          (core read-syntax-accept-graph) (core read-accept-dot)
                          (core read-accept-infix-dot) (core read-accept-quasiquote)
                          (core read-cdot) (core read-single-flonum)
                          (core read-decimal-as-inexact) (core read-case-sensitive)
                          (core current-readtable) (core error-syntax->name-handler)
                          (core error-module-path->string-handler)
                          (core current-namespace) (core current-directory) (core current-directory-for-user)
                          (core current-load-relative-directory)
                          (core current-parameterization) (core parameterization?)
                          (core make-logger) (core log-message)
                          (core custodian-shutdown-all)
                          (core random) (core flrandom)
                          (core channel-put) (core channel-get) (core channel-try-get) (core channel-put-evt)
                          (core semaphore-post) (core semaphore-try-wait?)
                          (core evt?) (core handle-evt?)
                          (core will-register)
                          (core load-on-demand-enabled) (core use-user-specific-search-paths)))
            (eq? previous #f) (eq? single? #t)))
     (when (and adopted? (not (equal? single? previous)) (not reviewed-refinement?))
       (error 'primitive-single-result "result disagreement for ~s: legacy ~s, metadata ~s" key previous single?))
     previous]
    [(metadata) single?]))

;; primitive-single-result-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Resolve the approved bindings, preserving identity through renaming.
(define (primitive-single-result-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (for/or ([name (in-list primitive-single-result-reviewed-names)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))
