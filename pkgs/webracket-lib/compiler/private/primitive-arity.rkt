#lang racket/base

;; The first production consumer of primitive-semantics.rkt. This boundary
;; exposes argument counts only; no result, effect, fold, or lowering facts.
(require racket/list
         (only-in "primitive-semantics.rkt"
                  primitive-semantics-table primitive-semantics-ref primitive-semantics-arity
                  primitive-arity-only-names primitive-direct-only-arity-names))

(provide primitive-arity-pilot-names
         make-primitive-arity-table primitive-arity-ref primitive-arity-binding-key
         current-primitive-arity-mode)

;; Deliberate adoption list: adding a descriptive entry does not opt it in.
(define typed-primitive-arity-names
  '(not fixnum? vector-ref make-vector box values call-with-values current-output-port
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
    hash-clear hash-clear! hash-ref hash-ref-key
    char-alphabetic? char-lower-case? char-upper-case? char-title-case? char-numeric? char-symbolic?
    char-punctuation? char-graphic? char-whitespace? char-blank? char-iso-control? char-extended-pictographic?
    char-general-category char-grapheme-break-property char-utf-8-length char-grapheme-step
    string-grapheme-span string-utf-8-length bytes-utf-8-length
    complex? flonum? double-flonum? single-flonum? single-flonum-available?
    fixnum-for-every-system? fxzero? byte? exact-nonnegative-integer? exact-positive-integer?
    positive-integer? negative-integer? nonpositive-integer? nonnegative-integer? natural?
    positive? negative? even? odd?
    quotient remainder modulo quotient/remainder gcd lcm integer-sqrt integer-sqrt/remainder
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
    current-input-port current-error-port port-count-lines! port-next-location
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
    build-path build-path/convention-type split-path explode-path path->directory-path cleanse-path path-only
    path-replace-extension path-add-extension path-get-extension path-replace-suffix path-add-suffix
    treelist? treelist make-treelist treelist-empty? treelist-length treelist-ref treelist-first treelist-last
    treelist-add treelist-set treelist-take treelist-drop treelist-split-at treelist-append
    treelist-cons treelist-insert treelist-delete treelist-take-right treelist-drop-right treelist-sublist
    treelist-reverse treelist-rest treelist-append* treelist-flatten
    vector->treelist treelist->vector list->treelist treelist->list
    treelist-sort treelist-map treelist-for-each treelist-filter treelist-find treelist-member? treelist-index-of
    vector*-length vector*-ref vector*-set! vector->list list->vector vector->values
    vector-append vector-extend vector-set/copy vector-take vector-take-right vector-drop vector-drop-right
    vector-split-at vector-split-at-right vector-memq vector-memv
    build-vector vector-map vector-map! vector-count vector-argmin vector-argmax vector-filter vector-filter-not
    vector-member
    eq? eqv? equal? equal-always? eq-hash-code eqv-hash-code equal-hash-code equal-always-hash-code
    hash-iterate-first hash-iterate-next hash-iterate-key hash-iterate-value hash-iterate-pair hash-iterate-key+value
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
    make-struct-type make-struct-field-accessor make-struct-field-mutator
    struct-type? struct-type-authentic? procedure-struct-type?
    struct-constructor-procedure? struct-predicate-procedure? struct-accessor-procedure? struct-mutator-procedure?
    make-struct-type-property struct-type-property?
    struct-type-property-accessor-procedure? struct-type-property-predicate-procedure?
    arity-at-least make-arity-at-least arity-at-least? arity-at-least-value
    procedure? procedure-arity? primitive? primitive-closure?
    procedure-arity procedure-arity-mask procedure-arity-includes? procedure-reduce-arity procedure-reduce-arity-mask
    apply compose compose1 procedure-rename procedure-realm procedure-specialize identity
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
    current-parameterization parameter? parameterization? call-with-parameterization
    make-pseudo-random-generator pseudo-random-generator? random random-seed flrandom
    make-thread-group thread-group? make-thread-cell thread-cell? thread-cell-ref thread-cell-set!
    make-custodian custodian? custodian-shutdown-all custodian-shut-down?
    make-custodian-box custodian-box? custodian-box-value make-security-guard security-guard?
    make-logger logger? logger-name log-level? log-max-level log-message make-log-receiver log-receiver?
    make-channel channel? channel-put-evt? channel-put channel-get channel-try-get channel-put-evt
    make-semaphore semaphore? semaphore-peek-evt? semaphore-post semaphore-try-wait?
    call-with-semaphore semaphore-peek-evt
    evt? handle-evt? handle-evt sync sync/timeout
    make-will-executor will-executor? will-register will-try-execute will-execute
    boolean? char? null? void? eof-object? pair? string? bytes? symbol? keyword? vector? box?
    number? real? rational? integer? exact-integer?))

;; The arity-only catalog is an explicit opt-in for this adapter.
(define primitive-arity-pilot-names
  (append typed-primitive-arity-names primitive-arity-only-names))

;; make-primitive-arity-table : hash? -> immutable-hash?
;;   Project only the approved core arities from an ownership-keyed table.
(define (make-primitive-arity-table table)
  (for/hash ([name (in-list primitive-arity-pilot-names)])
    (define key (list 'core name))
    (define entry (primitive-semantics-ref table key))
    (unless entry (error 'primitive-arity "missing approved declaration: ~s" key))
    (values key (primitive-semantics-arity entry))))

(define pilot-arities (make-primitive-arity-table primitive-semantics-table))

;; Only these target-verified arities fill an intentional gap in the old path.
(define direct-only-arities
  (for/hash ([name (in-list primitive-direct-only-arity-names)])
    (define key (list 'core name))
    (values key (hash-ref pilot-arities key))))

;; current-primitive-arity-mode : (parameter/c (or/c 'legacy 'compare 'metadata))
;;   Select the migration path for verification; this is not a user-facing flag.
(define current-primitive-arity-mode
  (make-parameter 'metadata
    (lambda (mode)
      (unless (memq mode '(legacy compare metadata))
        (raise-argument-error 'current-primitive-arity-mode "(or/c 'legacy 'compare 'metadata)" mode))
      mode)))

;; primitive-arity-ref : any/c (-> any/c) [#:arities hash?] -> any/c
;;   Use approved arities only for verified core keys, retaining the old fallback.
;; The caller owns the provenance of an internal (core name) key. Source syntax
;; must go through primitive-arity-binding-key; a printed name is not evidence.
;; The optional arity projection defaults to the live pilot and supports tests.
(define (primitive-arity-ref key legacy #:arities [arities pilot-arities])
  (define declared (hash-ref arities key #f))
  (case (current-primitive-arity-mode)
    [(legacy) (legacy)]
    [(compare)
     (define previous (legacy))
     (when (and declared
                (not (equal? declared (or previous (hash-ref direct-only-arities key #f)))))
       (error 'primitive-arity "arity disagreement for ~s: legacy ~s, metadata ~s" key previous declared))
     previous]
    [(metadata) (or declared (legacy))]))

;; primitive-arity-binding-key : any/c (symbol? -> (or/c identifier? #f)) -> (or/c list? #f)
;;   Resolve actual binding identity, including renamed imports, for this pilot.
(define (primitive-arity-binding-key id canonical-identifier)
  (and (identifier? id)
       (pair? (identifier-binding id))
       (for/or ([name (in-list primitive-arity-pilot-names)])
         (define canonical (canonical-identifier name))
         (and canonical (free-identifier=? id canonical) (list 'core name)))))
