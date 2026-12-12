#lang racket/base

(provide padded-call-groups)

;; Independent observations from commit 0b55854d6 on Racket 9.3.0.2.
;; Each row gives public counts, first-class invoker, named Wasm type, when a
;; wrong direct arity is reported, and the primitives with those observations.
(define padded-call-groups
  '(
    [(0 1) 16 $Prim01 compile
     byte-ready? char-ready? current-compile-realm current-compile-target-machine
     current-continuation-marks current-custodian current-directory current-directory-for-user
     current-environment-variables current-error-port current-input-port
     current-load-relative-directory current-logger current-output-port current-print
     current-process-milliseconds current-pseudo-random-generator current-read-interaction
     current-readtable current-security-guard current-thread-group error-module-path->string-handler
     error-print-source-location error-print-width error-syntax->name-handler
     error-syntax->string-handler error-value->string-handler flrandom flush-output gensym
     get-installation-name load-on-demand-enabled make-continuation-mark-key make-custodian
     make-ephemeron-hasheq make-hash make-hashalw make-hasheq make-hasheqv make-immutable-hash
     make-immutable-hashalw make-immutable-hasheq make-immutable-hasheqv make-semaphore
     make-thread-group make-weak-hash make-weak-hashalw make-weak-hasheq make-weak-hasheqv newline
     open-output-bytes open-output-string port-progress-evt print-as-expression
     print-boolean-long-form print-box print-graph print-hash-table print-mpair-curly-braces
     print-pair-curly-braces print-reader-abbreviations print-struct print-syntax-width
     print-unreadable print-vector-length read-accept-bar-quote read-accept-box read-accept-compiled
     read-accept-dot read-accept-graph read-accept-infix-dot read-accept-lang read-accept-quasiquote
     read-accept-reader read-byte read-case-sensitive read-cdot read-char read-curly-brace-as-paren
     read-curly-brace-with-tag read-decimal-as-inexact read-single-flonum
     read-square-bracket-as-paren read-square-bracket-with-tag read-syntax-accept-graph system-type
     unsafe-flrandom use-user-specific-search-paths]
    [(0 1) 16 $Prim01 runtime
     current-namespace make-inspector make-syntax-introducer read]
    [(0 1 2) 17 $Prim02 compile
     directory-list make-temporary-directory peek-byte peek-char read-bytes-line read-line]
    [(0 1 2) 17 $Prim02 runtime
     read-syntax]
    [(0 1 2 3) 27 $Prim03 compile
     make-temporary-file read-byte-or-special read-char-or-special]
    [(0 1 2 3 4) 28 $Prim4 compile
     peek-char-or-special]
    [(0 1 2 3 4 5) 29 $Prim5 compile
     peek-byte-or-special]
    [(1 2) 18 $Prim12 compile
     bytes->path continuation-prompt-available? custom-print-quotable-accessor
     delete-directory/files display displayln file->bytes file->string file-or-directory-identity
     file-or-directory-permissions file-or-directory-stat file-or-directory-type log log-max-level
     make-bytes make-directory make-flvector make-string make-thread-cell make-vector normalize-path
     open-input-bytes open-input-string path->complete-path port-display-handler port-print-handler
     port-write-handler progress-evt? read-bytes read-string seconds->date simplify-path
     string->path-element struct->vector syntax-source-module variable-reference->instance
     weak-box-value will-try-execute write-byte write-char]
    [(1 2) 18 $Prim12 runtime
     custom-write-accessor namespace-undefine-variable! primitive-table syntax-local-infer-name
     webracket-impersonator-property-accessor]
    [(1 2 3) 19 $Prim13 compile
     bytes->path-element datum->correlated ephemeron-value file->bytes-lines file->lines
     file-or-directory-modify-seconds open-input-file string-utf-8-length unsafe-vector-copy
     vector->values vector-copy]
    [(1 2 3) 19 $Prim13 runtime
     find-executable-path module-path-index-resolve syntax-local-value]
    [(1 2 3 4) 20 $Prim14 compile
     bytes->string/latin-1 bytes->string/utf-8 bytes-convert-end bytes-utf-8-length
     floating-point-bytes->real get-output-bytes read-bytes! read-bytes-avail! read-bytes-avail!*
     read-string! string->bytes/locale string->bytes/utf-8 string-split write-bytes
     write-bytes-avail-evt write-bytes-avail/enable-break write-string]
    [(1 2 3 4) 20 $Prim14 runtime
     identifier-binding]
    [(1 2 3 4 5) 21 $Prim15 compile
     compile-linklet open-output-file recompile-linklet string->number string-trim]
    [(1 2 3 4 5 6 7) 37 $Prim17 compile
     make-struct-type-property unsafe-make-struct-type-property/guard-calls-no-arguments]
    [(2 3) 14 $Prim23 compile
     assoc call-with-immediate-continuation-mark call-with-input-file call-with-input-file*
     correlated-property drop-common-prefix group-by hash-ref hash-ref-key inclusive-range-proc
     index-of indexes-of list-prefix? log-level? make-temporary-directory* member
     module-path-index-join path-add-extension procedure-rename remove remove*
     rename-file-or-directory split-common-prefix string-grapheme-span subbytes substring
     take-common-prefix vector-extend with-input-from-file]
    [(2 3) 14 $Prim23 runtime
     bound-identifier=? dynamic-require hash-iterate-key hash-iterate-key+value hash-iterate-pair
     hash-iterate-value make-syntax-delta-introducer mutable-hash-iterate-key
     mutable-hash-iterate-key+value mutable-hash-iterate-pair mutable-hash-iterate-value]
    [(2 3 4) 22 $Prim24 compile
     continuation-mark-set-first copy-directory/files display-to-file make-temporary-file*
     procedure-reduce-arity procedure-reduce-arity-mask syntax-property vector-sort vector-sort!]
    [(2 3 4) 22 $Prim24 runtime
     free-identifier=?]
    [(2 3 4 5) 23 $Prim25 compile
     copy-file datum->syntax display-lines-to-file find-relative-path make-struct-field-accessor
     make-struct-field-mutator peek-bytes! peek-string! real->floating-point-bytes]
    [(2 3 4 5) 23 $Prim25 runtime
     namespace-set-variable-value!]
    [(3 4) 15 $Prim34 compile
     hash-update hash-update! make-security-guard port-commit-peeked]
    [(3 4) 15 $Prim34 runtime
     regexp-replace]
    [(3 4 5) 24 $Prim35 compile
     bytes-copy! string-copy! vector-copy!]
    [(4 5 6 7 8 9 10 11) 36 $Prim4-11 compile
     make-struct-type]
    [(6 7) 25 $Prim67 compile
     raise-read-eof-error raise-read-error]))
