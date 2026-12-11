#lang racket/base

;; See docs/primitive-semantics.md. This adapter exposes only whether every
;; declared call shape returns one value normally, never permission to discard
;; evaluation, omit argument checks, or assume that a call succeeds.
(require racket/match
         (only-in "primitive-semantics.rkt"
                  primitive-semantics-table primitive-semantics-ref
                  primitive-semantics-signatures primitive-signature-results))

(provide primitive-single-result-pilot-names
         make-primitive-single-result-table primitive-single-result-ref
         primitive-single-result-binding-key current-primitive-single-result-mode)

;; Names with reviewed single-result proofs for this consumer.
(define primitive-single-result-pilot-names
  '(not fixnum? make-vector box current-output-port vector-ref
    box-immutable vector vector-immutable vector->immutable-vector
    string make-string string-copy string->immutable-string string-append-immutable
    symbol->immutable-string keyword->immutable-string
    bytes make-bytes bytes->immutable-bytes
    char-upcase char-downcase char-foldcase char-titlecase integer->char char->integer
    string-ref string-append string->symbol
    + - * / add1 sub1 abs bitwise-and bitwise-ior bitwise-xor
    cons list list* car cdr caar cdar cadr caddr cddr cadddr cdddr list-ref list-tail
    caaar caadr cadar cdaar cdadr cddar
    caaaar caaadr caadar caaddr cadaar cadadr caddar cdaaar cdaadr cdadar cdaddr cddaar cddadr cdddar cddddr
    append member memq memv assoc assq assv remove remq remv
    boolean=? char=? string=? symbol=? bytes=? string-ci=? = < <= > >= zero?
    char<? char<=? char>? char>=? char-ci=? char-ci<? char-ci<=? char-ci>? char-ci>=?
    string<? string<=? string>? string>=? bytes<? bytes>?
    unbox set-box! vector-length vector-empty? vector-set! vector-fill! vector-copy vector-copy!
    string-length string-set! string-fill! substring string-copy!
    bytes-length bytes-ref bytes-set! bytes-fill! bytes-copy bytes-copy! subbytes
    immutable? mutable-box? immutable-box? mutable-vector? immutable-vector?
    mutable-string? immutable-string? mutable-bytes? immutable-bytes?
    mutable-hash? immutable-hash? hash? hash-eq? hash-eqv? hash-equal? hash-equal-always?
    hash hasheq hasheqv hashalw make-hash make-hasheq make-hasheqv make-hashalw
    make-immutable-hash make-immutable-hasheq make-immutable-hasheqv make-immutable-hashalw
    hash-count hash-copy hash-empty? hash-has-key? hash-set hash-set! hash-remove hash-remove!
    hash-clear hash-clear!
    char-alphabetic? char-lower-case? char-upper-case? char-title-case? char-numeric? char-symbolic?
    char-punctuation? char-graphic? char-whitespace? char-blank? char-iso-control? char-extended-pictographic?
    char-general-category char-grapheme-break-property char-utf-8-length
    string-grapheme-span string-utf-8-length bytes-utf-8-length
    complex? flonum? double-flonum? single-flonum? single-flonum-available?
    fixnum-for-every-system? fxzero? byte? exact-nonnegative-integer? exact-positive-integer?
    positive-integer? negative-integer? nonpositive-integer? nonnegative-integer? natural?
    positive? negative? even? odd?
    quotient remainder modulo gcd lcm integer-sqrt
    round floor ceiling truncate exact-round exact-floor exact-ceiling exact-truncate numerator denominator
    bitwise-not bitwise-bit-set? bitwise-first-bit-set bitwise-bit-field arithmetic-shift integer-length
    exact? inexact? inexact-real? nan? infinite?
    exact->inexact inexact->exact real->double-flonum rationalize
    make-rectangular make-polar real-part imag-part magnitude angle conjugate
    sqrt expt exp log sin cos tan asin acos atan
    fx+ fx- fx* fxabs fxquotient fxremainder fxmodulo
    fx= fx< fx<= fx> fx>= fxmin fxmax fxand fxior fxxor fxnot fxlshift fxrshift
    fx->fl fl->fx most-positive-fixnum most-negative-fixnum
    fl+ fl- fl* fl/ flabs fl= fl< fl<= fl> fl>= flmin flmax
    flround flfloor flceiling fltruncate flsingle fllog flexp flsqrt
    flsin flcos fltan flasin flacos flatan flexpt ->fl fl->exact-integer flbit-field
    string->list list->string bytes->list list->bytes bytes-append bytes-append* string-append*
    string->bytes/utf-8 string->bytes/locale bytes->string/utf-8 bytes->string/latin-1
    symbol->string string->uninterned-symbol symbol-interned? symbol-unreadable? symbol<?
    gensym keyword->string string->keyword keyword<?
    port? input-port? output-port? string-port? port-closed? port-counts-lines? byte-ready? char-ready?
    open-input-string open-input-bytes open-output-string open-output-bytes
    get-output-string get-output-bytes close-input-port close-output-port
    current-input-port current-error-port port-count-lines!
    read-byte read-char peek-byte peek-char write-byte write-char
    read-bytes read-string read-bytes! read-string! read-bytes-avail! read-bytes-avail!*
    peek-bytes peek-string peek-bytes! peek-string! peek-bytes-avail! peek-bytes-avail!*
    read-line read-bytes-line write-bytes write-string newline flush-output
    progress-evt? port-provides-progress-evts? port-writes-atomic? port-writes-special?
    file-stream-port? terminal-port?
    path? path-for-some-system? path-string? path-element?
    absolute-path? relative-path? complete-path? path-has-extension?
    string->path bytes->path path->string path->bytes string->path-element bytes->path-element
    path-element->string path-element->bytes path-convention-type
    build-path build-path/convention-type explode-path path->directory-path cleanse-path path-only
    path-replace-extension path-add-extension path-get-extension path-replace-suffix path-add-suffix
    treelist? treelist make-treelist treelist-empty? treelist-length treelist-ref treelist-first treelist-last
    treelist-add treelist-set treelist-take treelist-drop treelist-append
    treelist-cons treelist-insert treelist-delete treelist-take-right treelist-drop-right treelist-sublist
    treelist-reverse treelist-rest treelist-append* treelist-flatten
    vector->treelist treelist->vector list->treelist treelist->list
    treelist-sort treelist-map treelist-for-each treelist-filter treelist-find treelist-member? treelist-index-of
    vector*-length vector*-ref vector*-set! vector->list list->vector
    vector-append vector-extend vector-set/copy vector-take vector-take-right vector-drop vector-drop-right
    vector-memq vector-memv
    build-vector vector-map vector-map! vector-count vector-argmin vector-argmax vector-filter vector-filter-not
    vector-member
    eq? eqv? equal? equal-always? eq-hash-code eqv-hash-code equal-hash-code equal-always-hash-code
    hash-iterate-first hash-iterate-next hash-iterate-key hash-iterate-value hash-iterate-pair
    hash->list hash-keys hash-values hash-keys-subset?
    hash-ref! hash-update hash-update! hash-for-each hash-map hash-filter hash-filter-keys hash-filter-values
    exn make-exn exn? exn:fail make-exn:fail exn:fail?
    exn:fail:contract make-exn:fail:contract exn:fail:contract?
    exn:fail:contract:arity make-exn:fail:contract:arity exn:fail:contract:arity?
    exn:fail:contract:continuation make-exn:fail:contract:continuation exn:fail:contract:continuation?
    exn:fail:contract:divide-by-zero make-exn:fail:contract:divide-by-zero exn:fail:contract:divide-by-zero?
    exn:fail:contract:non-fixnum-result make-exn:fail:contract:non-fixnum-result exn:fail:contract:non-fixnum-result?
    exn:fail:contract:variable make-exn:fail:contract:variable exn:fail:contract:variable?
    exn-message exn-continuation-marks exn:fail:contract:variable-id
    exn:fail:read make-exn:fail:read exn:fail:read?
    exn:fail:read:eof make-exn:fail:read:eof exn:fail:read:eof?
    exn:fail:read:non-char make-exn:fail:read:non-char exn:fail:read:non-char? exn:fail:read-srclocs
    exn:fail:out-of-memory make-exn:fail:out-of-memory exn:fail:out-of-memory?
    exn:fail:unsupported make-exn:fail:unsupported exn:fail:unsupported?
    exn:fail:user make-exn:fail:user exn:fail:user?
    exn:fail:filesystem make-exn:fail:filesystem exn:fail:filesystem?
    exn:fail:filesystem:exists make-exn:fail:filesystem:exists exn:fail:filesystem:exists?
    exn:fail:filesystem:version make-exn:fail:filesystem:version exn:fail:filesystem:version?
    exn:fail:filesystem:errno make-exn:fail:filesystem:errno exn:fail:filesystem:errno?
    exn:fail:filesystem:missing-module make-exn:fail:filesystem:missing-module
    exn:fail:filesystem:missing-module?
    exn:fail:network make-exn:fail:network exn:fail:network?
    exn:fail:network:errno make-exn:fail:network:errno exn:fail:network:errno?
    exn:fail:filesystem:errno-errno exn:fail:filesystem:missing-module-path exn:fail:network:errno-errno
    exn:fail:syntax make-exn:fail:syntax exn:fail:syntax?
    exn:fail:syntax:missing-module make-exn:fail:syntax:missing-module exn:fail:syntax:missing-module?
    exn:fail:syntax:unbound make-exn:fail:syntax:unbound exn:fail:syntax:unbound?
    exn:fail:syntax-exprs exn:fail:syntax:missing-module-path
    srcloc make-srcloc srcloc? srcloc-source srcloc-line srcloc-column srcloc-position srcloc-span
    srcloc->string
    syntax? identifier? datum->syntax syntax-e syntax->datum syntax->list
    syntax-source syntax-line syntax-column syntax-position syntax-span syntax-srcloc syntax-srclocs
    exn:srclocs? exn:srclocs-accessor
    make-prefab-struct prefab-key? prefab-struct-key prefab-struct-type-key+field-count
    make-struct-field-accessor make-struct-field-mutator
    struct-type? struct-type-authentic? procedure-struct-type?
    struct-constructor-procedure? struct-predicate-procedure? struct-accessor-procedure? struct-mutator-procedure?
    struct-type-property? struct-type-property-accessor-procedure? struct-type-property-predicate-procedure?
    arity-at-least make-arity-at-least arity-at-least? arity-at-least-value
    procedure? procedure-arity? primitive? primitive-closure?
    procedure-arity procedure-arity-mask procedure-arity-includes? procedure-reduce-arity procedure-reduce-arity-mask
    compose compose1 procedure-rename procedure-realm procedure-specialize identity
    date make-date date* make-date* date? date*?
    date-second date-minute date-hour date-day date-month date-year date-week-day date-year-day
    date-dst? date-time-zone-offset date*-nanosecond date*-time-zone-name
    current-seconds current-inexact-milliseconds current-milliseconds
    current-process-milliseconds current-gc-milliseconds
    seconds->date current-date
    print-pair-curly-braces print-mpair-curly-braces print-unreadable print-graph
    print-struct print-box print-vector-length print-hash-table
    print-boolean-long-form print-reader-abbreviations print-as-expression
    read-square-bracket-as-paren read-curly-brace-as-paren read-square-bracket-with-tag read-curly-brace-with-tag
    read-accept-reader read-accept-lang read-accept-compiled read-accept-box
    read-accept-bar-quote read-accept-graph read-syntax-accept-graph read-accept-dot
    read-accept-infix-dot read-accept-quasiquote read-cdot read-single-flonum
    read-decimal-as-inexact read-case-sensitive
    error-print-source-location load-on-demand-enabled use-user-specific-search-paths
    print-syntax-width error-print-width current-print current-read-interaction current-readtable
    error-value->string-handler error-syntax->string-handler error-syntax->name-handler
    error-module-path->string-handler
    current-namespace current-compile-realm current-compile-target-machine current-directory
    current-directory-for-user current-load-relative-directory current-environment-variables
    current-pseudo-random-generator
    current-logger current-thread-group current-custodian current-security-guard
    current-parameterization parameter? parameterization?
    make-pseudo-random-generator pseudo-random-generator? random random-seed flrandom
    make-thread-group thread-group? make-thread-cell thread-cell? thread-cell-ref thread-cell-set!
    make-custodian custodian? custodian-shutdown-all custodian-shut-down?
    make-custodian-box custodian-box? custodian-box-value make-security-guard security-guard?
    make-logger logger? logger-name log-level? log-max-level log-message make-log-receiver log-receiver?
    make-channel channel? channel-put-evt? channel-put channel-get channel-try-get channel-put-evt
    make-semaphore semaphore? semaphore-peek-evt? semaphore-post semaphore-try-wait? semaphore-peek-evt
    evt? handle-evt? handle-evt
    make-will-executor will-executor? will-register
    boolean? char? null? void? eof-object? pair? string? bytes? symbol? keyword? vector? box?
    number? real? rational? integer? exact-integer?
    ;; Reviewed positional entries whose result counts agree with legacy reflection.
    box-cas! byte-pregexp? byte-regexp? bytes-close-converter bytes-converter? bytes-open-converter
    chaperone? continuation-mark-key? continuation-mark-set? continuation-prompt-tag? continuation?
    current-code-inspector current-inspector current-thread custom-print-quotable? custom-write?
    environment-variables-ref environment-variables? ephemeron-value ephemeron? exn:break:hang-up?
    exn:break:terminate? exn:break? file-size flvector flvector-length flvector-ref flvector-set!
    flvector? fprintf fx*/wraparound fx+/wraparound fxlshift/wraparound fxpopcount fxpopcount16
    fxpopcount32 fxrshift/logical fxvector? hash-placeholder? hash-weak?
    impersonator-property-accessor-procedure? impersonator-property? inspector-superior? inspector?
    instance-data instance-name instance-unset-variable! instance-variable-names instance? length list?
    make-continuation-mark-key make-ephemeron make-ephemeron-hasheq make-flvector make-hash-placeholder
    make-hashalw-placeholder make-hasheq-placeholder make-hasheqv-placeholder make-instance
    make-placeholder make-reader-graph make-weak-hash make-weak-hashalw make-weak-hasheq
    make-weak-hasheqv max mcar mcdr mcons min mpair? number->string placeholder-get placeholder-set!
    placeholder? port-display-handler port-print-handler port-write-handler pregexp?
    procedure-result-arity real->floating-point-bytes regexp? resolve-path set-box*! set-mcar!
    set-mcdr! string->unreadable-symbol struct? subprocess? system-big-endian?
    system-path-convention-type thread-dead? thread-running? thread? unbox* unquoted-printing-string
    unquoted-printing-string-value unquoted-printing-string? unsafe-box*-cas! unsafe-car unsafe-cdr
    unsafe-fl< unsafe-fl> unsafe-flabs unsafe-flatan unsafe-fllog unsafe-flround unsafe-flsingle
    unsafe-flvector-length unsafe-flvector-ref unsafe-flvector-set! unsafe-fx* unsafe-fx*/wraparound
    unsafe-fx+ unsafe-fx+/wraparound unsafe-fx- unsafe-fxabs unsafe-fxmax unsafe-fxmin unsafe-fxmodulo
    unsafe-fxnot unsafe-fxpopcount unsafe-fxpopcount16 unsafe-fxpopcount32 unsafe-fxquotient
    unsafe-fxremainder unsafe-root-continuation-prompt-tag unsafe-string-length unsafe-struct*-ref
    unsafe-struct*-set! unsafe-vector-copy unsafe-vector-length unsafe-vector-set!
    variable-reference-constant? variable-reference-from-unsafe? variable-reference? version void
    ;; Checked core calls whose normal results were unknown to legacy reflection.
    reverse string-find
    ;; Previously fell back to reflection. Review also covered exceptional
    ;; control flow and the unsupported argument counts of the unsafe helpers.
    continuation-prompt-available? error floating-point-bytes->real fx-/wraparound
    instance-set-variable-value! make-inspector raise raise-argument-error
    raise-argument-error* raise-arguments-error unsafe-fl/ unsafe-flmax unsafe-flmin
    unsafe-fx-/wraparound unsafe-fx< unsafe-fx<= unsafe-fx= unsafe-fx> unsafe-fx>=
    unsafe-fxand unsafe-fxior unsafe-fxxor))

;; These declarations establish that a normal result count may differ from one.
;; An unknown count also declines a proof and takes precedence over reflection.
(define primitive-single-result-refusal-names
  '(call-with-values print-values hash-iterate-key+value module-path-index-split
    make-impersonator-property make-struct-type make-struct-type-property partition
    port-next-location quotient/remainder split-at split-at-right split-path treelist-split-at
    unsafe-immutable-hash-iterate-key+value values vector->values vector-split-at vector-split-at-right))

(define primitive-single-result-reviewed-names
  (append primitive-single-result-pilot-names primitive-single-result-refusal-names))

;; These audited shapes either return one value or transfer control without a result.
(define primitive-single-result-nonreturn-names
  '(continuation-prompt-available? error make-inspector raise raise-argument-error
    raise-argument-error* raise-arguments-error unsafe-fl/ unsafe-fx< unsafe-fx<=
    unsafe-fx= unsafe-fx> unsafe-fx>= unsafe-fxand unsafe-fxior unsafe-fxxor))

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
       (and (member key '((core vector-ref) (core string->symbol) (core reverse) (core string-find)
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
