#lang racket/base

;; Independent expectations from the positional-arity audit. The compiler
;; obtains positional signatures from the reviewed behavior declarations.
(require racket/list)

(provide primitive-arity-only-groups
         primitive-direct-only-arity-groups primitive-direct-only-arity-names
         primitive-repaired-dispatch-arity-groups primitive-repaired-dispatch-arity-names)

;; primitive-arity-only-groups : (listof (list* datum? symbol? (listof symbol?)))
;;   Record positional arities with the Wasm types checked by first-class dispatch.
(define primitive-arity-only-groups
  '([0 $Prim0
     current-code-inspector current-drive current-inspector current-thread filesystem-root-list
     linklet-virtual-machine-bytes make-empty-hash make-empty-hashalw make-empty-hasheqv
     make-empty-namespace make-void reset-current-error-port! reset-current-input-port!
     reset-current-output-port! stencil-vector-mask-width syntax-local-phase-level
     syntax-transforming? system-big-endian? system-path-convention-type
     unsafe-make-uninterruptible-lock unsafe-root-continuation-prompt-tag version
     webracket-debug-allocation-counters]
    [1 $Prim1
     $stencil-vector-length $stencil-vector-mask $stencil-vector? $system-stencil-vector? acosh
     asinh atanh boxed? byte-pregexp byte-pregexp? byte-regexp byte-regexp? bytes-close-converter
     bytes-converter? call-with-continuation-barrier call-with-escape-continuation
     call-with-output-string chaperone? check-duplicate-identifier check-mlist check-naturals
     check-string check-vector compiled-expression? compiled-module-expression?
     compiled-position->primitive cons? continuation-mark-key? continuation-mark-set?
     continuation-prompt-tag? continuation? correlated->datum correlated-column correlated-e
     correlated-line correlated-position correlated-property-symbol-keys correlated-source
     correlated-span correlated? cosh custom-print-quotable? custom-write? datum-intern-literal
     degrees->radians delete-directory delete-file directory-exists? eighth eleventh empty?
     environment-variables? ephemeron? eval-linklet exn:break-continuation exn:break:hang-up?
     exn:break:terminate? exn:break? external-number->flonum external-string->string external?
     false? fifteenth fifth file-exists? file-name-from-path file-position* file-size
     filename-extension find-system-path first flacosh flasinh flatanh flatten flcosh flsinh
     fltanh flvector-length flvector? fourteenth fourth fxpopcount fxpopcount16 fxpopcount32
     fxvector? generate-temporaries hash->linklet-bundle hash->linklet-directory hash-placeholder?
     hash-weak?
     impersonator-property-accessor-procedure? impersonator-property? impersonator-val
     impersonator? inspector? instance-data instance-name instance-variable-names instance?
     internal-definition-context? js-log last last-pair length liberal-define-context?
     link-exists? linklet-body-reserved-symbol? linklet-bundle->hash linklet-bundle?
     linklet-cross-machine-type linklet-directory->hash linklet-directory?
     linklet-export-variables linklet-import-variables linklet-name
     linklet-summarize-target-machine-info linklet? list?
     make-directory* make-hash-placeholder make-hashalw-placeholder make-hasheq-placeholder
     make-hasheqv-placeholder make-impersonator-property make-parent-directory* make-placeholder
     make-reader-graph make-rename-transformer make-weak-box mcar mcdr
     module-path-index-submodule module-path-index? module-path? module-variable-constance
     module-variable-initialized? module-variable-make module-variable-name module-variable-ref
     module-variable-ref/no-check module-variable-reference-instance
     module-variable-reference-variable module-variable-reference? module-variable? mpair?
     mutable-hash-iterate-first namespace? ninth non-empty-string? normal-case-path object-name
     order-of-magnitude permutations placeholder-get placeholder? port-read-handler pregexp
     pregexp? primitive->compiled-position primitive-lookup primitive-result-arity
     procedure->external procedure->method procedure-extract-target procedure-impersonator*?
     procedure-result-arity radians->degrees readtable? regexp regexp? rename-transformer?
     reparameterize resolve-path resolved-module-path-name resolved-module-path? rest reverse
     second set!-transformer-procedure set!-transformer? seventh sgn shuffle simple-form-path
     sinh sixth some-system-path->string special-comment? sqr stencil-vector-length
     stencil-vector-mask stencil-vector? string->unreadable-symbol string-downcase
     string-foldcase string-titlecase string-upcase struct? subprocess? syntax-local-introduce
     syntax-original? syntax-property-symbol-keys syntax-tainted? tanh tenth third thirteenth
     thread-dead? thread-running? thread? twelfth unbox* unquoted-printing-string
     unquoted-printing-string-value unquoted-printing-string? unsafe-bytes-length unsafe-car
     unsafe-cdr unsafe-flabs unsafe-flacos unsafe-flacosh unsafe-flasin unsafe-flasinh
     unsafe-flatan unsafe-flatanh unsafe-flceiling unsafe-flcos unsafe-flcosh unsafe-flexp
     unsafe-flfloor unsafe-fllog unsafe-flround unsafe-flsin unsafe-flsingle unsafe-flsinh
     unsafe-ffi-primitive unsafe-flsqrt unsafe-fltan unsafe-fltanh unsafe-fltruncate
     unsafe-flvector-length
     unsafe-fxabs unsafe-fxnot unsafe-fxpopcount unsafe-fxpopcount16 unsafe-fxpopcount32
     unsafe-immutable-hash-iterate-first unsafe-stencil-vector-length unsafe-stencil-vector-mask
     unsafe-string-length unsafe-uninterruptible-lock-acquire unsafe-uninterruptible-lock-release
     unsafe-vector*-length unsafe-vector-length variable-reference->module-base-phase
     variable-reference->module-path-index variable-reference->module-source
     variable-reference->module-source/submod variable-reference->namespace
     variable-reference->resolved-module-path variable-reference-constant?
     variable-reference-from-unsafe? variable-reference? weak-box?
     webracket-debug-allocation-budget! webracket-debug-invoke-budget!
     webracket-impersonator-property-predicate webracket-literal-byte-pregexp
     webracket-literal-byte-regexp webracket-literal-pregexp webracket-literal-regexp]
    [2 $Prim2
     $stencil-vector-ref $system-stencil-vector-truncate! add-between argmax argmin assf assw
     build-list build-string bytes-join bytes-open-converter cache-configuration
     call-with-exception-handler drop drop-right dropf dropf-right environment-variables-ref
     filter filter-not findf flvector-ref fx*/wraparound fx+/wraparound fxlshift/wraparound
     fxrshift/logical index-where indexes-where inspector-superior? instance-unset-variable!
     linklet-add-target-machine-info make-ephemeron make-list mcons memf memw module-name-fixup
     module-path-fixup module-variable-reference module-variable-set!
     module-variable-set!/check-undefined! module-variables-define-consistent!
     mutable-hash-iterate-next namespace-call-with-registry-lock partition placeholder-set!
     primitive-in-category? qq-append raise-binding-result-arity-error
     raise-definition-result-arity-error read-linklet-bundle-hash regexp-match
     regexp-match-positions regexp-match? remf remf* remq* remv* remw remw* reroot-path set-box*!
     set-mcar! set-mcdr! shrink-path-wrt sort split-at split-at-right splitf-at splitf-at-right
     stencil-vector-ref string->some-system-path string-contains? string-find string-prefix?
     string-suffix? take take-right takef takef-right unsafe-bytes-ref unsafe-flexpt
     unsafe-flvector-ref unsafe-fx*/wraparound unsafe-fx+/wraparound unsafe-fxlshift
     unsafe-fxlshift/wraparound unsafe-fxmodulo unsafe-fxquotient unsafe-fxremainder
     unsafe-fxrshift unsafe-fxrshift/logical unsafe-immutable-hash-iterate-key
     unsafe-immutable-hash-iterate-key+value unsafe-immutable-hash-iterate-next
     unsafe-immutable-hash-iterate-pair unsafe-immutable-hash-iterate-value unsafe-sealed-struct?
     unsafe-stencil-vector-ref unsafe-struct*-ref unsafe-struct-ref unsafe-struct?
     unsafe-vector*-ref unsafe-vector-ref webracket-directory-list-build-first
     webracket-vfs-write-file write-linklet-bundle-hash xor]
    [3 $Prim3
     $stencil-vector-set! box-cas! catch catch* check-range dynamic-wind exn:break
     exn:break:hang-up exn:break:terminate flvector-set! instance-describe-variable!
     instance-variable-box list-set list-update make-exn:break make-exn:break:hang-up
     make-exn:break:terminate match:error module-variable-define! stencil-vector-set!
     unsafe-box*-cas! unsafe-bytes-set! unsafe-flvector-set! unsafe-stencil-vector-set!
     unsafe-struct*-set! unsafe-vector*-set! unsafe-vector-set!]
    [4 $Prim4
     make-compiled-linklet unsafe-struct*-cas!]
    [5 $Prim5
     checked-procedure-check-and-extract]
    [6 $Prim6
     sort/expanded-keywords vector-sort!/expanded-keywords vector-sort/expanded-keywords]
    [8 $Prim>=2
     do-raise-syntax-error]
    [(0 1 2 3 4 5) $Prim5
     peek-byte-or-special]
    [(0 1 2 3 4) $Prim4
     peek-char-or-special]
    [(0 1 2 3) $Prim03
     make-temporary-file read-byte-or-special read-char-or-special]
    [(0 1 2) $Prim02
     directory-list make-temporary-directory read-syntax]
    [(0 1) $Prim01
     current-continuation-marks get-installation-name make-continuation-mark-key
     make-ephemeron-hasheq make-syntax-introducer make-weak-hash make-weak-hashalw
     make-weak-hasheq make-weak-hasheqv read system-type unsafe-flrandom]
    [(1 2 3 4 5 6 7) $Prim17
     unsafe-make-struct-type-property/guard-calls-no-arguments]
    [(1 2 3 4 5) $Prim15
     compile-linklet open-output-file string->number string-trim]
    [(1 2 3 4) $Prim14
     bytes-convert-end identifier-binding string-split]
    [(1 2 3) $Prim13
     datum->correlated ephemeron-value file->bytes-lines file->lines
     file-or-directory-modify-seconds find-executable-path module-path-index-resolve
     open-input-file range range-proc syntax-local-value unsafe-vector-copy]
    [(1 2) $Prim12
     check-list continuation-prompt-available? custom-print-quotable-accessor
     custom-write-accessor delete-directory/files display displayln file->bytes file->string
     file-or-directory-identity file-or-directory-permissions file-or-directory-stat
     file-or-directory-type make-directory make-flvector normalize-path number->string
     path->complete-path port-display-handler port-print-handler port-write-handler primitive-table raise
     simplify-path string-join syntax-local-infer-name syntax-source-module
     variable-reference->instance weak-box-value webracket-impersonator-property-accessor]
    [(2 3 4 5 6 7) $Prim>=2
     bytes-convert]
    [(2 3 4 5 6) $Prim>=2
     call-with-output-file call-with-output-file* with-output-to-file]
    [(2 3 4 5) $Prim25
     copy-file display-lines-to-file find-relative-path real->floating-point-bytes]
    [(2 3 4) $Prim24
     continuation-mark-set-first copy-directory/files display-to-file free-identifier=? instantiate-linklet
     make-temporary-file* syntax-property vector-sort vector-sort!]
    [(2 3) $Prim23
     bound-identifier=? call-with-immediate-continuation-mark call-with-input-file
     call-with-input-file* correlated-property drop-common-prefix dynamic-require group-by
     hash-map/copy inclusive-range-proc index-of indexes-of list-prefix?
     make-syntax-delta-introducer make-temporary-directory* module-path-index-join
     mutable-hash-iterate-key mutable-hash-iterate-key+value mutable-hash-iterate-pair
     mutable-hash-iterate-value remove* rename-file-or-directory split-common-prefix
     take-common-prefix with-input-from-file]
    [(3 4) $Prim34
     regexp-replace string-replace]
    [(6 7) $Prim67
     raise-read-eof-error raise-read-error]
    [(at-least 0) $Prim>=0
     cartesian-product flvector print-values unsafe-fx* unsafe-fx+ void]
    [(at-least 1) $Prim>=1
     $system-stencil-vector append* chaperone-struct error extend-parameterization format
     make-instance max min module-call-with-prompt path<? stencil-vector string-ci<=? string-ci<?
     string-ci>=? string-ci>? unsafe-fl< unsafe-fl> unsafe-fx- unsafe-fxmax unsafe-fxmin
     unsafe-stencil-vector]
    [(at-least 2) $Prim>=2
     andmap append-map chaperone-procedure count filter-map for-each fprintf map ormap
     raise-arguments-error unsafe-chaperone-procedure unsafe-impersonate-procedure]
    [(at-least 3) $Prim>=3
     $system-stencil-vector-update chaperone-box chaperone-vector foldl foldr
     raise-argument-error regexp-replace* stencil-vector-update unsafe-stencil-vector-update]
    [(at-least 4) $Prim>=4
     raise-argument-error*]))

;; primitive-direct-only-arity-groups : (listof (list* datum? symbol? (listof symbol?)))
;;   Record the direct entry points of helpers without a first-class descriptor.
(define primitive-direct-only-arity-groups
  '([0 $Prim0 make-empty-hasheq]
    [1 $Prim1 alt-reverse boxed fasl->s-exp raise-unbound-variable-reference unboxed webify-try-short-decimal]
    [2 $Prim2 initialize-boxed! namespace-variable-value-simple set-boxed!
     string-drop string-drop-right string-take string-take-right string-trim-left string-trim-right]
    [4 $Prim4 webify-make-parameter]
    [(1 2) $Prim2 s-exp->fasl]
    [(2 3) $Prim23 inclusive-range]))

(define primitive-direct-only-arity-names
  (append-map cddr primitive-direct-only-arity-groups))

;; primitive-repaired-dispatch-arity-groups : (listof (list* datum? symbol? (listof symbol?)))
;;   Record the reported arities and matching Wasm types for the dispatch regressions.
(define primitive-repaired-dispatch-arity-groups
  '([1 $Prim1 module-path-index-split]
    [3 $Prim3 unsafe-struct-set!]
    [4 $Prim4 check-range-generic]
    [(0 1) $Prim01 make-inspector]
    [(1 2) $Prim12 struct->list struct->vector namespace-undefine-variable!]
    [(1 2) $Prim>=1 fx-/wraparound unsafe-fx-/wraparound]
    [(1 2 3 4) $Prim14 floating-point-bytes->real]
    [(1 2 3 4 5) $Prim15 recompile-linklet]
    [(2 3) $Prim>=2 instance-variable-value]
    [(2 3 4 5) $Prim25 namespace-set-variable-value!]
    [(3 4) $Prim>=3 instance-set-variable-value!]
    [(4 5 6 7 8 9 10) $Prim>=4 make-input-port]
    [(4 5 6 7 8 9 10 11) $Prim>=4 make-output-port]
    [(at-least 0) $Prim>=0 unsafe-fxand unsafe-fxior unsafe-fxxor]
    [(at-least 1) $Prim>=1 unsafe-flmax unsafe-flmin unsafe-fl/ unsafe-fx< unsafe-fx<= unsafe-fx> unsafe-fx>= unsafe-fx=]
    [(at-least 5) $Prim>=3 chaperone-hash]))

(define primitive-repaired-dispatch-arity-names
  (append-map cddr primitive-repaired-dispatch-arity-groups))
