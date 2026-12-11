#lang racket/base

;; Syntax, validation policy, and adoption notes:
;;   docs/primitive-semantics.md (relative to the repository root).
;;
;; Restricted adapters project the reviewed facts listed in the adoption guide.
;; Other facts stay descriptive.
;; Types and results describe normal calls/returns; they do not prove that an
;; argument expression is valid, single-valued, effect-free, or initialized.
;; Rule/evaluator/lowering names below are interface declarations. Only explicit,
;; reviewed adapters can connect them to executable handlers or optimizations.

(require racket/list racket/match
         "primitive-behavior-facts.rkt"
         (for-syntax racket/base racket/syntax (only-in racket/list take)))

(provide define-primitive-semantics
         parse-primitive-semantics
         build-primitive-semantics-table
         primitive-semantics-ref
         primitive-semantics-arity
         primitive-core-positional-signature
         primitive-signature-arity
         primitive-signature-result-arity
         primitive-semantics-entries primitive-semantics-table
         primitive-arity-only-groups primitive-arity-only-names
         reviewed-primitive-behavior-names
         primitive-positional-predicate-pilot-names
         primitive-direct-only-arity-groups primitive-direct-only-arity-names
         primitive-legacy-abi-arity-groups primitive-legacy-abi-arity-names
         default-primitive-semantics-registry
         (struct-out primitive-semantics)
         (struct-out primitive-signature)
         (struct-out primitive-argument)
         (struct-out primitive-keyword)
         (struct-out primitive-behavior)
         (struct-out primitive-semantics-registry)
         (struct-out primitive-lowering-interface))

(struct primitive-semantics (name binding signatures predicate rewrites lowering notes) #:transparent)
(struct primitive-signature (arguments rest last keywords results requirements behavior) #:transparent)
(struct primitive-argument (name type) #:transparent)
(struct primitive-keyword (keyword argument required?) #:transparent)
(struct primitive-behavior (effects allocation raises termination fold) #:transparent)
(struct primitive-semantics-registry
  (types requirements result-rules evaluators fold-guards rewrites lowerings) #:transparent)
(struct primitive-lowering-interface (arity required-keywords allowed-keywords) #:transparent)

;; Explicit adoption cohort for the positional predicates with audited unary
;; entry points, Boolean results and repeatability/discard facts.
(define primitive-positional-predicate-pilot-names
  '(byte-pregexp? byte-regexp? bytes-converter?
    continuation-mark-key? continuation-mark-set? continuation-prompt-tag?
    environment-variables? ephemeron? flvector? hash-placeholder?
    impersonator-property? inspector? instance? mpair? placeholder? pregexp? regexp?
    struct? thread? unquoted-printing-string? variable-reference?))

(define default-primitive-semantics-registry
  (primitive-semantics-registry
   '(any boolean false number real rational integer exact-integer exact-nonnegative-integer fixnum flonum byte
         pair mpair list nonempty-list vector mutable-vector immutable-vector flvector
         box mutable-box immutable-box boxed placeholder weak-box ephemeron uninterruptible-lock
         procedure primitive-procedure void eof exn exn:break parameterization
         continuation-mark-set continuation-mark-key continuation-prompt-tag
         srcloc syntax identifier struct struct-type struct-type-property date date* thread unquoted-printing-string
         port input-port output-port output-string-port
         string mutable-string immutable-string symbol keyword char external regexp-value
         bytes mutable-bytes immutable-bytes bytes-converter environment-variables
         hash mutable-hash immutable-hash hash-placeholder association-list impersonator-property
         path path-for-some-system path-string path-element treelist
         variable-reference module-variable module-variable-reference module-path-index resolved-module-path module-path
         instance linklet linklet-bundle linklet-directory namespace runtime-namespace
         correlated stencil-vector system-stencil-vector)
   (hasheq 'vector-index-in-range 2 'flvector-index-in-range 2 'target-vector-length-valid 1
           'target-string-length-valid 1 'target-bytes-length-valid 1 'target-list-length-valid 1
           'string-index-in-range 2 'string-count-in-range 2 'bytes-index-in-range 2 'unicode-scalar-value 1
           'even-key-value-count 1 'nonzero 1
           'initialized-module-variable 1 'module-variable-vector 1 'same-vector-length 2
           'stencil-slot-index-in-range 2 'struct-field-index-in-range 2
           'list-index-in-range 2 'pair-prefix-length 2)
   '()
   (hasheq 'host-not 'portable 'wr-signed-fixnum? 'target
           'host-boolean? 'portable 'host-char? 'portable 'host-null? 'portable 'host-pair? 'portable
           'host-string? 'portable 'host-bytes? 'portable 'host-symbol? 'portable
           'host-vector? 'portable 'host-box? 'portable
           'host-number? 'portable 'host-real? 'portable 'host-rational? 'portable 'host-integer? 'portable
           'host-complex? 'portable 'host-flonum? 'portable
           'host-exact? 'portable 'host-inexact? 'portable
           'host-positive? 'portable 'host-negative? 'portable
           'host-regexp? 'portable 'host-pregexp? 'portable
           'host-byte-regexp? 'portable 'host-byte-pregexp? 'portable 'host-flvector? 'portable
           'host-bytes-converter? 'portable
           'host-continuation-mark-key? 'portable 'host-continuation-mark-set? 'portable
           'host-continuation-prompt-tag? 'portable 'host-security-guard? 'portable
           'host-custodian? 'portable 'host-custodian-box? 'portable
           'host-date? 'portable 'host-date*? 'portable 'host-procedure? 'portable
           'host-thread? 'portable 'host-thread-group? 'portable
           'host-treelist? 'portable 'host-will-executor? 'portable
           'host-identity 'portable 'wr-stencil-vector-mask-width 'target
           'wr-any-stencil-vector? 'target 'wr-system-stencil-vector? 'target 'wr-stencil-vector? 'target
           'wr-eq? 'target 'wr-eqv? 'target 'wr-equal? 'target
           'wr-false-on-quoted-datum 'target
           'host-add 'portable 'host-subtract 'portable 'host-multiply 'portable 'host-divide 'portable
           'host-boolean=? 'portable 'host-string=? 'portable 'host-symbol=? 'portable 'host-zero? 'portable
           'host-string<? 'portable 'host-string<=? 'portable 'host-string>? 'portable 'host-string>=? 'portable
           'host-= 'portable 'host-< 'portable 'host-<= 'portable 'host-> 'portable 'host->= 'portable)
   '()
   '(comparison-repeatability exact-integer-preserving list-result-follows-tail
     box-content-from-operand pair-fields-from-operands list-elements-from-operands
     list*-prefix-and-tail-from-operands vector-elements-from-operands
     unary-identity empty-list-search-result empty-list-removal-result
     drop-zero drop-one drop-minus-one subtract-zero divide-by-one zero-annihilator
     regroup-exact-integers regroup-bitwise-constants regroup-subtraction regroup-division
     same-typed-operands literal-accessor literal-predicate)
   (for/hasheq ([entry (in-list `((not . 1) (fixnum? . 1) (vector-ref . 2)
                                 (make-vector . (1 2)) (box . 1) (box-immutable . 1)
                                 (vector . ,(arity-at-least 0))
                                 (vector-immutable . ,(arity-at-least 0)) (vector->immutable-vector . 1)
                                 (string . ,(arity-at-least 0)) (make-string . (1 2)) (string-copy . 1)
                                 (string->immutable-string . 1) (string-append-immutable . ,(arity-at-least 0))
                                 (symbol->immutable-string . 1) (keyword->immutable-string . 1)
                                 (bytes . ,(arity-at-least 0)) (make-bytes . (1 2)) (bytes->immutable-bytes . 1)
                                 (char-upcase . 1) (char-downcase . 1) (char-foldcase . 1) (char-titlecase . 1)
                                 (integer->char . 1) (char->integer . 1) (string-ref . 2)
                                 (string-append . ,(arity-at-least 0)) (string->symbol . 1)
                                 (values . ,(arity-at-least 0))
                                 (call-with-values . 2) (current-output-port . (0 1))
                                 (boolean? . 1) (char? . 1) (null? . 1) (void? . 1) (eof-object? . 1)
                                 (pair? . 1) (string? . 1) (bytes? . 1) (symbol? . 1) (keyword? . 1)
                                 (vector? . 1) (box? . 1)
                                 (number? . 1) (real? . 1) (rational? . 1) (integer? . 1) (exact-integer? . 1)
                                 (+ . ,(arity-at-least 0)) (- . ,(arity-at-least 1))
                                 (* . ,(arity-at-least 0)) (/ . ,(arity-at-least 1))
                                 (add1 . 1) (sub1 . 1) (abs . 1)
                                 (bitwise-and . ,(arity-at-least 0)) (bitwise-ior . ,(arity-at-least 0))
                                 (bitwise-xor . ,(arity-at-least 0))
                                 (cons . 2) (list . ,(arity-at-least 0)) (list* . ,(arity-at-least 1))
                                 (car . 1) (cdr . 1) (caar . 1) (cdar . 1) (cadr . 1) (caddr . 1)
                                 (cddr . 1) (cadddr . 1) (cdddr . 1) (list-ref . 2) (list-tail . 2)
                                 (caaar . 1) (caadr . 1) (cadar . 1) (cdaar . 1) (cdadr . 1) (cddar . 1)
                                 (caaaar . 1) (caaadr . 1) (caadar . 1) (caaddr . 1) (cadaar . 1)
                                 (cadadr . 1) (caddar . 1) (cdaaar . 1) (cdaadr . 1) (cdadar . 1)
                                 (cdaddr . 1) (cddaar . 1) (cddadr . 1) (cdddar . 1) (cddddr . 1)
                                 (append . ,(arity-at-least 0))
                                 (member . (2 3)) (memq . 2) (memv . 2)
                                 (assoc . (2 3)) (assq . 2) (assv . 2)
                                 (remove . (2 3)) (remq . 2) (remv . 2)
                                 (boolean=? . 2) (symbol=? . 2) (zero? . 1)
                                 (char=? . ,(arity-at-least 1)) (string=? . ,(arity-at-least 1))
                                 (bytes=? . ,(arity-at-least 1)) (string-ci=? . ,(arity-at-least 1))
                                 (char<? . ,(arity-at-least 1)) (char<=? . ,(arity-at-least 1))
                                 (char>? . ,(arity-at-least 1)) (char>=? . ,(arity-at-least 1))
                                 (char-ci=? . ,(arity-at-least 1)) (char-ci<? . ,(arity-at-least 1))
                                 (char-ci<=? . ,(arity-at-least 1)) (char-ci>? . ,(arity-at-least 1))
                                 (char-ci>=? . ,(arity-at-least 1))
                                 (string<? . ,(arity-at-least 1)) (string<=? . ,(arity-at-least 1))
                                 (string>? . ,(arity-at-least 1)) (string>=? . ,(arity-at-least 1))
                                 (bytes<? . ,(arity-at-least 1)) (bytes>? . ,(arity-at-least 1))
                                 (= . ,(arity-at-least 1)) (< . ,(arity-at-least 1)) (<= . ,(arity-at-least 1))
                                 (> . ,(arity-at-least 1)) (>= . ,(arity-at-least 1))
                                 (unbox . 1) (set-box! . 2)
                                 (vector-length . 1) (vector-empty? . 1) (vector-set! . 3) (vector-fill! . 2)
                                 (vector-copy . (1 2 3)) (vector-copy! . (3 4 5))
                                 (string-length . 1) (string-set! . 3) (string-fill! . 2)
                                 (substring . (2 3)) (string-copy! . (3 4 5))
                                 (bytes-length . 1) (bytes-ref . 2) (bytes-set! . 3) (bytes-fill! . 2)
                                 (bytes-copy . 1) (bytes-copy! . (3 4 5)) (subbytes . (2 3))
                                 (immutable? . 1) (mutable-box? . 1) (immutable-box? . 1)
                                 (mutable-vector? . 1) (immutable-vector? . 1)
                                 (mutable-string? . 1) (immutable-string? . 1)
                                 (mutable-bytes? . 1) (immutable-bytes? . 1)
                                 (mutable-hash? . 1) (immutable-hash? . 1) (hash? . 1)
                                 (hash-eq? . 1) (hash-eqv? . 1) (hash-equal? . 1) (hash-equal-always? . 1)
                                 (hash . ,(arity-at-least 0)) (hasheq . ,(arity-at-least 0))
                                 (hasheqv . ,(arity-at-least 0)) (hashalw . ,(arity-at-least 0))
                                 (make-hash . (0 1)) (make-hasheq . (0 1))
                                 (make-hasheqv . (0 1)) (make-hashalw . (0 1))
                                 (make-immutable-hash . (0 1)) (make-immutable-hasheq . (0 1))
                                 (make-immutable-hasheqv . (0 1)) (make-immutable-hashalw . (0 1))
                                 (hash-count . 1) (hash-copy . 1) (hash-empty? . 1) (hash-has-key? . 2)
                                 (hash-set . 3) (hash-set! . 3) (hash-remove . 2) (hash-remove! . 2)
                                 (hash-clear . 1) (hash-clear! . 1) (hash-ref . (2 3)) (hash-ref-key . (2 3))
                                 (char-alphabetic? . 1) (char-lower-case? . 1) (char-upper-case? . 1)
                                 (char-title-case? . 1) (char-numeric? . 1) (char-symbolic? . 1)
                                 (char-punctuation? . 1) (char-graphic? . 1) (char-whitespace? . 1)
                                 (char-blank? . 1) (char-iso-control? . 1) (char-extended-pictographic? . 1)
                                 (char-general-category . 1) (char-grapheme-break-property . 1)
                                 (char-utf-8-length . 1) (char-grapheme-step . 2)
                                 (string-grapheme-span . (2 3)) (string-utf-8-length . (1 2 3))
                                 (bytes-utf-8-length . (1 2 3 4))
                                 (complex? . 1) (flonum? . 1) (double-flonum? . 1) (single-flonum? . 1)
                                 (single-flonum-available? . 0) (fixnum-for-every-system? . 1)
                                 (fxzero? . 1) (byte? . 1)
                                 (exact-nonnegative-integer? . 1) (exact-positive-integer? . 1)
                                 (positive-integer? . 1) (negative-integer? . 1) (nonpositive-integer? . 1)
                                 (nonnegative-integer? . 1) (natural? . 1)
                                 (positive? . 1) (negative? . 1) (even? . 1) (odd? . 1)
                                 (quotient . 2) (remainder . 2) (modulo . 2) (quotient/remainder . 2)
                                 (gcd . ,(arity-at-least 0)) (lcm . ,(arity-at-least 0))
                                 (integer-sqrt . 1) (integer-sqrt/remainder . 1)
                                 (round . 1) (floor . 1) (ceiling . 1) (truncate . 1)
                                 (exact-round . 1) (exact-floor . 1) (exact-ceiling . 1) (exact-truncate . 1)
                                 (numerator . 1) (denominator . 1)
                                 (bitwise-not . 1) (bitwise-bit-set? . 2) (bitwise-first-bit-set . 1)
                                 (bitwise-bit-field . 3) (arithmetic-shift . 2) (integer-length . 1)
                                 (exact? . 1) (inexact? . 1) (inexact-real? . 1) (nan? . 1) (infinite? . 1)
                                 (exact->inexact . 1) (inexact->exact . 1)
                                 (real->double-flonum . 1) (rationalize . 2)
                                 (make-rectangular . 2) (make-polar . 2) (real-part . 1) (imag-part . 1)
                                 (magnitude . 1) (angle . 1) (conjugate . 1)
                                 (sqrt . 1) (expt . 2) (exp . 1) (log . (1 2))
                                 (sin . 1) (cos . 1) (tan . 1) (asin . 1) (acos . 1) (atan . (1 2))
                                 (fx+ . ,(arity-at-least 0)) (fx- . ,(arity-at-least 1))
                                 (fx* . ,(arity-at-least 0))
                                 (fxabs . 1) (fxquotient . 2) (fxremainder . 2) (fxmodulo . 2)
                                 (fx= . ,(arity-at-least 1)) (fx< . ,(arity-at-least 1))
                                 (fx<= . ,(arity-at-least 1)) (fx> . ,(arity-at-least 1))
                                 (fx>= . ,(arity-at-least 1))
                                 (fxmin . ,(arity-at-least 1)) (fxmax . ,(arity-at-least 1))
                                 (fxand . ,(arity-at-least 0)) (fxior . ,(arity-at-least 0))
                                 (fxxor . ,(arity-at-least 0)) (fxnot . 1)
                                 (fxlshift . 2) (fxrshift . 2) (fx->fl . 1) (fl->fx . 1)
                                 (most-positive-fixnum . 0) (most-negative-fixnum . 0)
                                 (fl+ . ,(arity-at-least 0)) (fl- . ,(arity-at-least 1))
                                 (fl* . ,(arity-at-least 0)) (fl/ . ,(arity-at-least 1)) (flabs . 1)
                                 (fl= . ,(arity-at-least 1)) (fl< . ,(arity-at-least 1))
                                 (fl<= . ,(arity-at-least 1)) (fl> . ,(arity-at-least 1))
                                 (fl>= . ,(arity-at-least 1))
                                 (flmin . ,(arity-at-least 1)) (flmax . ,(arity-at-least 1))
                                 (flround . 1) (flfloor . 1) (flceiling . 1) (fltruncate . 1) (flsingle . 1)
                                 (fllog . 1) (flexp . 1) (flsqrt . 1)
                                 (flsin . 1) (flcos . 1) (fltan . 1) (flasin . 1) (flacos . 1) (flatan . 1)
                                 (flexpt . 2) (->fl . 1) (fl->exact-integer . 1) (flbit-field . 3)
                                 (string->list . 1) (list->string . 1)
                                 (bytes->list . 1) (list->bytes . 1)
                                 (bytes-append . ,(arity-at-least 0))
                                 (bytes-append* . ,(arity-at-least 1)) (string-append* . ,(arity-at-least 1))
                                 (string->bytes/utf-8 . (1 2 3 4)) (string->bytes/locale . (1 2 3 4))
                                 (bytes->string/utf-8 . (1 2 3 4)) (bytes->string/latin-1 . (1 2 3 4))
                                 (symbol->string . 1) (string->uninterned-symbol . 1)
                                 (symbol-interned? . 1) (symbol-unreadable? . 1) (symbol<? . ,(arity-at-least 1))
                                 (gensym . (0 1)) (keyword->string . 1) (string->keyword . 1)
                                 (keyword<? . ,(arity-at-least 1))
                                 (port? . 1) (input-port? . 1) (output-port? . 1) (string-port? . 1)
                                 (port-closed? . 1) (port-counts-lines? . 1)
                                 (byte-ready? . (0 1)) (char-ready? . (0 1))
                                 (open-input-string . (1 2)) (open-input-bytes . (1 2))
                                 (open-output-string . (0 1)) (open-output-bytes . (0 1))
                                 (get-output-string . 1) (get-output-bytes . (1 2 3 4))
                                 (close-input-port . 1) (close-output-port . 1)
                                 (current-input-port . (0 1)) (current-error-port . (0 1))
                                 (port-count-lines! . 1) (port-next-location . 1)
                                 (read-byte . (0 1)) (read-char . (0 1))
                                 (peek-byte . (0 1 2)) (peek-char . (0 1 2))
                                 (write-byte . (1 2)) (write-char . (1 2))
                                 (read-bytes . (1 2)) (read-string . (1 2))
                                 (read-bytes! . (1 2 3 4)) (read-string! . (1 2 3 4))
                                 (read-bytes-avail! . (1 2 3 4)) (read-bytes-avail!* . (1 2 3 4))
                                 (peek-bytes . (2 3)) (peek-string . (2 3))
                                 (peek-bytes! . (2 3 4 5)) (peek-string! . (2 3 4 5))
                                 (peek-bytes-avail! . (2 3 4 5 6)) (peek-bytes-avail!* . (2 3 4 5 6))
                                 (read-line . (0 1 2)) (read-bytes-line . (0 1 2))
                                 (write-bytes . (1 2 3 4)) (write-string . (1 2 3 4))
                                 (newline . (0 1)) (flush-output . (0 1))
                                 (progress-evt? . (1 2)) (port-provides-progress-evts? . 1)
                                 (port-writes-atomic? . 1) (port-writes-special? . 1)
                                 (file-stream-port? . 1) (terminal-port? . 1)
                                 (path? . 1) (path-for-some-system? . 1) (path-string? . 1) (path-element? . 1)
                                 (absolute-path? . 1) (relative-path? . 1) (complete-path? . 1)
                                 (path-has-extension? . 2)
                                 (string->path . 1) (bytes->path . (1 2)) (path->string . 1) (path->bytes . 1)
                                 (string->path-element . (1 2)) (bytes->path-element . (1 2 3))
                                 (path-element->string . 1) (path-element->bytes . 1) (path-convention-type . 1)
                                 (build-path . ,(arity-at-least 1)) (build-path/convention-type . ,(arity-at-least 2))
                                 (split-path . 1) (explode-path . 1) (path->directory-path . 1) (cleanse-path . 1)
                                 (path-only . 1) (path-replace-extension . 2) (path-add-extension . (2 3))
                                 (path-get-extension . 1) (path-replace-suffix . 2) (path-add-suffix . 2)
                                 (treelist? . 1) (treelist . ,(arity-at-least 0)) (make-treelist . (1 2))
                                 (treelist-empty? . 1) (treelist-length . 1)
                                 (treelist-ref . 2) (treelist-first . 1) (treelist-last . 1)
                                 (treelist-add . 2) (treelist-set . 3) (treelist-take . 2) (treelist-drop . 2)
                                 (treelist-split-at . 2) (treelist-append . ,(arity-at-least 0))
                                 (treelist-cons . 2) (treelist-insert . 3) (treelist-delete . 2)
                                 (treelist-take-right . 2) (treelist-drop-right . 2) (treelist-sublist . 3)
                                 (treelist-reverse . 1) (treelist-rest . 1)
                                 (treelist-append* . 1) (treelist-flatten . 1)
                                 (vector->treelist . 1) (treelist->vector . 1) (list->treelist . 1) (treelist->list . 1)
                                 (treelist-sort . 2) (treelist-map . 2) (treelist-for-each . 2)
                                 (treelist-filter . 2) (treelist-find . 2)
                                 (treelist-member? . (2 3)) (treelist-index-of . (2 3))
                                 (vector*-length . 1) (vector*-ref . 2) (vector*-set! . 3)
                                 (vector->list . 1) (list->vector . 1) (vector->values . (1 2 3))
                                 (vector-append . ,(arity-at-least 0)) (vector-extend . (2 3)) (vector-set/copy . 3)
                                 (vector-take . 2) (vector-take-right . 2) (vector-drop . 2) (vector-drop-right . 2)
                                 (vector-split-at . 2) (vector-split-at-right . 2) (vector-memq . 2) (vector-memv . 2)
                                 (build-vector . 2) (vector-map . ,(arity-at-least 2)) (vector-map! . ,(arity-at-least 2))
                                 (vector-count . ,(arity-at-least 2)) (vector-argmin . 2) (vector-argmax . 2)
                                 (vector-filter . 2) (vector-filter-not . 2) (vector-member . (2 3))
                                 (eq? . 2) (eqv? . 2) (equal? . 2) (equal-always? . 2)
                                 (eq-hash-code . 1) (eqv-hash-code . 1)
                                 (equal-hash-code . 1) (equal-always-hash-code . 1)
                                 (hash-iterate-first . 1) (hash-iterate-next . 2)
                                 (hash-iterate-key . (2 3)) (hash-iterate-value . (2 3))
                                 (hash-iterate-pair . (2 3)) (hash-iterate-key+value . (2 3))
                                 (hash->list . (1 2)) (hash-keys . (1 2)) (hash-values . (1 2))
                                 (hash-keys-subset? . 2)
                                 (hash-ref! . 3) (hash-update . (3 4)) (hash-update! . (3 4))
                                 (hash-for-each . (2 3)) (hash-map . (2 3))
                                 (hash-filter . 2) (hash-filter-keys . 2) (hash-filter-values . 2)
                                 (exn . 2) (make-exn . 2) (exn? . 1)
                                 (exn:fail . 2) (make-exn:fail . 2) (exn:fail? . 1)
                                 (exn:fail:contract . 2) (make-exn:fail:contract . 2) (exn:fail:contract? . 1)
                                 (exn:fail:contract:arity . 2) (make-exn:fail:contract:arity . 2)
                                 (exn:fail:contract:arity? . 1)
                                 (exn:fail:contract:continuation . 2) (make-exn:fail:contract:continuation . 2)
                                 (exn:fail:contract:continuation? . 1)
                                 (exn:fail:contract:divide-by-zero . 2) (make-exn:fail:contract:divide-by-zero . 2)
                                 (exn:fail:contract:divide-by-zero? . 1)
                                 (exn:fail:contract:non-fixnum-result . 2) (make-exn:fail:contract:non-fixnum-result . 2)
                                 (exn:fail:contract:non-fixnum-result? . 1)
                                 (exn:fail:contract:variable . 3) (make-exn:fail:contract:variable . 3)
                                 (exn:fail:contract:variable? . 1) (exn:fail:contract:variable-id . 1)
                                 (exn-message . 1) (exn-continuation-marks . 1)
                                 (exn:fail:read . 3) (make-exn:fail:read . 3) (exn:fail:read? . 1)
                                 (exn:fail:read:eof . 3) (make-exn:fail:read:eof . 3) (exn:fail:read:eof? . 1)
                                 (exn:fail:read:non-char . 3) (make-exn:fail:read:non-char . 3)
                                 (exn:fail:read:non-char? . 1) (exn:fail:read-srclocs . 1)
                                 (exn:fail:out-of-memory . 2) (make-exn:fail:out-of-memory . 2)
                                 (exn:fail:out-of-memory? . 1)
                                 (exn:fail:unsupported . 2) (make-exn:fail:unsupported . 2)
                                 (exn:fail:unsupported? . 1)
                                 (exn:fail:user . 2) (make-exn:fail:user . 2) (exn:fail:user? . 1)
                                 (exn:fail:filesystem . 2) (make-exn:fail:filesystem . 2)
                                 (exn:fail:filesystem? . 1)
                                 (exn:fail:filesystem:exists . 2) (make-exn:fail:filesystem:exists . 2)
                                 (exn:fail:filesystem:exists? . 1)
                                 (exn:fail:filesystem:version . 2) (make-exn:fail:filesystem:version . 2)
                                 (exn:fail:filesystem:version? . 1)
                                 (exn:fail:filesystem:errno . 3) (make-exn:fail:filesystem:errno . 3)
                                 (exn:fail:filesystem:errno? . 1)
                                 (exn:fail:filesystem:missing-module . 3)
                                 (make-exn:fail:filesystem:missing-module . 3)
                                 (exn:fail:filesystem:missing-module? . 1)
                                 (exn:fail:network . 2) (make-exn:fail:network . 2) (exn:fail:network? . 1)
                                 (exn:fail:network:errno . 3) (make-exn:fail:network:errno . 3)
                                 (exn:fail:network:errno? . 1)
                                 (exn:fail:filesystem:errno-errno . 1) (exn:fail:filesystem:missing-module-path . 1)
                                 (exn:fail:network:errno-errno . 1)
                                 (exn:fail:syntax . 3) (make-exn:fail:syntax . 3) (exn:fail:syntax? . 1)
                                 (exn:fail:syntax:missing-module . 4) (make-exn:fail:syntax:missing-module . 4)
                                 (exn:fail:syntax:missing-module? . 1)
                                 (exn:fail:syntax:unbound . 3) (make-exn:fail:syntax:unbound . 3)
                                 (exn:fail:syntax:unbound? . 1)
                                 (exn:fail:syntax-exprs . 1) (exn:fail:syntax:missing-module-path . 1)
                                 (srcloc . 5) (make-srcloc . 5) (srcloc? . 1) (srcloc-source . 1)
                                 (srcloc-line . 1) (srcloc-column . 1) (srcloc-position . 1) (srcloc-span . 1)
                                 (srcloc->string . 1)
                                 (syntax? . 1) (identifier? . 1) (datum->syntax . (2 3 4 5)) (syntax-e . 1)
                                 (syntax->datum . 1) (syntax->list . 1)
                                 (syntax-source . 1) (syntax-line . 1) (syntax-column . 1)
                                 (syntax-position . 1) (syntax-span . 1) (syntax-srcloc . 1)
                                 (syntax-srclocs . 1) (exn:srclocs? . 1) (exn:srclocs-accessor . 1)
                                 (make-prefab-struct . ,(arity-at-least 1)) (prefab-key? . 1)
                                 (prefab-struct-key . 1) (prefab-struct-type-key+field-count . 1)
                                 (make-struct-type . (4 5 6 7 8 9 10 11))
                                 (make-struct-field-accessor . (2 3 4 5)) (make-struct-field-mutator . (2 3 4 5))
                                 (struct-type? . 1) (struct-type-authentic? . 1) (procedure-struct-type? . 1)
                                 (struct-constructor-procedure? . 1) (struct-predicate-procedure? . 1)
                                 (struct-accessor-procedure? . 1) (struct-mutator-procedure? . 1)
                                 (make-struct-type-property . (1 2 3 4 5 6 7))
                                 (struct-type-property? . 1) (struct-type-property-accessor-procedure? . 1)
                                 (struct-type-property-predicate-procedure? . (1 2))
                                 (arity-at-least . 1) (make-arity-at-least . 1)
                                 (arity-at-least? . 1) (arity-at-least-value . 1)
                                 (procedure? . 1) (procedure-arity? . 1)
                                 (primitive? . 1) (primitive-closure? . 1)
                                 (procedure-arity . 1) (procedure-arity-mask . 1)
                                 (procedure-arity-includes? . (2 3))
                                 (procedure-reduce-arity . (2 3 4)) (procedure-reduce-arity-mask . (2 3 4))
                                 (apply . ,(arity-at-least 2))
                                 (compose . ,(arity-at-least 0)) (compose1 . ,(arity-at-least 0))
                                 (procedure-rename . (2 3)) (procedure-realm . 1)
                                 (procedure-specialize . 1) (identity . 1)
                                 (date . 10) (make-date . 10) (date* . 12) (make-date* . 12)
                                 (date? . 1) (date*? . 1)
                                 (date-second . 1) (date-minute . 1) (date-hour . 1)
                                 (date-day . 1) (date-month . 1) (date-year . 1)
                                 (date-week-day . 1) (date-year-day . 1) (date-dst? . 1)
                                 (date-time-zone-offset . 1) (date*-nanosecond . 1) (date*-time-zone-name . 1)
                                 (current-seconds . 0) (current-inexact-milliseconds . 0) (current-milliseconds . 0)
                                 (current-process-milliseconds . (0 1)) (current-gc-milliseconds . 0)
                                 (print-syntax-width . (0 1)) (error-print-width . (0 1)) (current-print . (0 1))
                                 (current-read-interaction . (0 1)) (current-readtable . (0 1))
                                 (error-value->string-handler . (0 1)) (error-syntax->string-handler . (0 1))
                                 (error-syntax->name-handler . (0 1)) (error-module-path->string-handler . (0 1))
                                 (current-namespace . (0 1)) (current-compile-realm . (0 1))
                                 (current-compile-target-machine . (0 1)) (current-directory . (0 1))
                                 (current-directory-for-user . (0 1)) (current-load-relative-directory . (0 1))
                                 (current-environment-variables . (0 1)) (current-pseudo-random-generator . (0 1))
                                 (current-logger . (0 1)) (current-thread-group . (0 1)) (current-custodian . (0 1))
                                 (current-security-guard . (0 1))
                                 (current-parameterization . 0) (parameter? . 1) (parameterization? . 1)
                                 (call-with-parameterization . 2)
                                 (make-pseudo-random-generator . 0) (pseudo-random-generator? . 1)
                                 (random . (0 1 2 3)) (random-seed . 1) (flrandom . (0 1))
                                 (make-thread-group . (0 1)) (thread-group? . 1) (make-thread-cell . (1 2))
                                 (thread-cell? . 1) (thread-cell-ref . 1) (thread-cell-set! . 2)
                                 (make-custodian . (0 1)) (custodian? . 1) (custodian-shutdown-all . 1)
                                 (custodian-shut-down? . 1) (make-custodian-box . 2) (custodian-box? . 1) (custodian-box-value . 1)
                                 (make-security-guard . (3 4)) (security-guard? . 1)
                                 (make-logger . ,(arity-at-least 0)) (logger? . 1) (logger-name . 1)
                                 (log-level? . (2 3)) (log-max-level . (1 2)) (log-message . (3 4 5 6))
                                 (make-log-receiver . ,(arity-at-least 2)) (log-receiver? . 1)
                                 (make-channel . 0) (channel? . 1) (channel-put-evt? . 1)
                                 (channel-put . 2) (channel-get . 1) (channel-try-get . 1) (channel-put-evt . 2)
                                 (make-semaphore . (0 1)) (semaphore? . 1) (semaphore-peek-evt? . 1)
                                 (semaphore-post . 1) (semaphore-try-wait? . 1)
                                 (call-with-semaphore . ,(arity-at-least 2)) (semaphore-peek-evt . 1)
                                 (evt? . 1) (handle-evt? . 1) (handle-evt . 2)
                                 (sync . ,(arity-at-least 0)) (sync/timeout . ,(arity-at-least 1))
                                 (make-will-executor . 0) (will-executor? . 1) (will-register . 3)
                                 (will-try-execute . (1 2)) (will-execute . 1)
                                 (seconds->date . (1 2)) (current-date . 0)
                                 (print-pair-curly-braces . (0 1)) (print-mpair-curly-braces . (0 1))
                                 (print-unreadable . (0 1)) (print-graph . (0 1))
                                 (print-struct . (0 1)) (print-box . (0 1))
                                 (print-vector-length . (0 1)) (print-hash-table . (0 1))
                                 (print-boolean-long-form . (0 1)) (print-reader-abbreviations . (0 1))
                                 (print-as-expression . (0 1)) (read-square-bracket-as-paren . (0 1))
                                 (read-curly-brace-as-paren . (0 1)) (read-square-bracket-with-tag . (0 1))
                                 (read-curly-brace-with-tag . (0 1)) (read-accept-reader . (0 1))
                                 (read-accept-lang . (0 1)) (read-accept-compiled . (0 1))
                                 (read-accept-box . (0 1)) (read-accept-bar-quote . (0 1))
                                 (read-accept-graph . (0 1)) (read-syntax-accept-graph . (0 1))
                                 (read-accept-dot . (0 1)) (read-accept-infix-dot . (0 1))
                                 (read-accept-quasiquote . (0 1)) (read-cdot . (0 1))
                                 (read-single-flonum . (0 1)) (read-decimal-as-inexact . (0 1))
                                 (read-case-sensitive . (0 1)) (error-print-source-location . (0 1))
                                 (load-on-demand-enabled . (0 1)) (use-user-specific-search-paths . (0 1))
                                 ($stencil-vector? . 1) ($system-stencil-vector? . 1)
                                 (stencil-vector? . 1) (stencil-vector-mask-width . 0)
                                 (chaperone? . 1) (continuation? . 1) (fxvector? . 1) (subprocess? . 1)
                                 ,@(for/list ([name (in-list primitive-positional-predicate-pilot-names)])
                                     (cons name 1))))])
     (values (car entry) (primitive-lowering-interface (cdr entry) '() '())))))

(define behavior-keys '(effects allocation raises termination fold))
(define entry-keys (append '(binding signatures predicate rewrites lowering notes) behavior-keys))
(define case-keys (append '(requires keywords) behavior-keys))

;; bad : symbol? string? any/c ... -> nothing
;;   Reject a malformed declaration with its entry name in the diagnostic.
(define (bad name message . args)
  (error 'primitive-semantics "~a: ~a" name (apply format message args)))

;; clause-table : symbol? list? (listof symbol?) -> immutable-hash?
;;   Index clauses while rejecting unknown and repeated fields.
(define (clause-table name clauses allowed)
  (unless (list? clauses) (bad name "expected a proper clause list"))
  (define seen (make-hasheq))
  (for/hasheq ([clause (in-list clauses)])
    (unless (and (list? clause) (pair? clause) (memq (car clause) allowed))
      (bad name "unknown or malformed clause: ~s" clause))
    (define key (car clause))
    (when (hash-ref seen key #f) (bad name "duplicate clause: ~s" key))
    (hash-set! seen key #t)
    (values key (cdr clause))))

;; one : symbol? hash? symbol? any/c -> any/c
;;   Read a singleton clause, or use its explicit conservative default.
(define (one name table key default)
  (cond
    [(hash-ref table key #f)
     => (lambda (items)
          (unless (= (length items) 1) (bad name "~s expects one value" key))
          (car items))]
    [else default]))

;; checked-member : symbol? symbol? any/c list? -> any/c
;;   Check an enumerated property without interpreting its contents as code.
(define (checked-member name kind value choices)
  (unless (member value choices) (bad name "unknown ~a: ~s" kind value))
  value)

;; copy-datum : any/c -> any/c
;;   Detach retained strings/bytes and pairs from caller-owned mutable data.
(define (copy-datum datum)
  (cond
    [(string? datum) (string->immutable-string datum)]
    [(bytes? datum) (bytes->immutable-bytes datum)]
    [(pair? datum) (cons (copy-datum (car datum)) (copy-datum (cdr datum)))]
    [else datum]))

;; parse-type : symbol? any/c primitive-semantics-registry? -> any/c
;;   Validate a registered type, nonempty union, or scalar singleton type.
(define (parse-type name type registry)
  (match type
    [(? symbol?) (checked-member name 'type type (primitive-semantics-registry-types registry))]
    [`(or ,types ...)
     (when (null? types) (bad name "empty union type"))
     `(or ,@(map (lambda (type) (parse-type name type registry)) types))]
    [`(literal ,value)
     (unless (or (boolean? value) (number? value) (char? value) (symbol? value)
                 (keyword? value) (string? value) (bytes? value) (null? value))
       (bad name "expected a scalar literal type: ~s" type))
     `(literal ,(copy-datum value))]
    [_ (bad name "unknown type: ~s" type)]))

;; binding-key? : any/c -> boolean?
;;   Recognize explicit ownership keys; never reinterpret a bare name as core.
(define (binding-key? binding)
  (match binding
    [`(core ,(? symbol?)) #t]
    [`(provider ,(? module-path?) ,(? symbol?)) #t]
    [_ #f]))

;; parse-argument : symbol? any/c primitive-semantics-registry? -> primitive-argument?
;;   Read a named argument and its target type.
(define (parse-argument name datum registry)
  (match datum
    [`(,(? symbol? id) ,type) (primitive-argument id (parse-type name type registry))]
    [_ (bad name "expected [argument type]: ~s" datum)]))

;; parse-formals : symbol? any/c primitive-semantics-registry? -> (values list? any/c any/c)
;;   Parse fixed arguments followed by optional #:rest and #:last declarations.
(define (parse-formals name formals registry)
  (unless (list? formals) (bad name "expected a proper formals list"))
  (let loop ([todo formals] [rev '()])
    (match todo
      ['() (values (reverse rev) #f #f)]
      [`(#:rest ,rest)
       (values (reverse rev) (parse-argument name rest registry) #f)]
      [`(#:rest ,rest #:last ,last)
       (values (reverse rev) (parse-argument name rest registry) (parse-argument name last registry))]
      [(cons (? keyword?) _) (bad name "malformed #:rest/last formals: ~s" formals)]
      [(cons arg more) (loop more (cons (parse-argument name arg registry) rev))])))

;; parse-keywords : symbol? list? primitive-semantics-registry? -> (listof primitive-keyword?)
;;   Record required/optional keywords without inventing default values.
(define (parse-keywords name entries registry)
  (define seen (make-hasheq))
  (for/list ([entry (in-list entries)])
    (match entry
      [`(,(? keyword? key) ,id ,type ,mode)
       (when (hash-ref seen key #f) (bad name "duplicate keyword: ~s" key))
       (hash-set! seen key #t)
       (checked-member name 'keyword-mode mode '(required optional))
       (primitive-keyword key (parse-argument name (list id type) registry) (eq? mode 'required))]
      [_ (bad name "expected [keyword name type required/optional]: ~s" entry)])))

;; parse-results : symbol? any/c any/c primitive-semantics-registry? -> any/c
;;   Keep zero values, void, nonreturn, and unknown result information distinct.
(define (parse-results name results rest registry)
  (match results
    [(or 'unknown 'never) results]
    [`(same-values ,id)
     (unless (and rest (eq? id (primitive-argument-name rest)))
       (bad name "same-values must name the #:rest argument: ~s" id))
     results]
    [`(result-rule ,id)
     (checked-member name 'result-rule id (primitive-semantics-registry-result-rules registry))
     results]
    [`(values ,types ...)
     (let loop ([todo types] [rev '()])
       (match todo
         ['() `(values ,@(reverse rev))]
         [`(#:rest ,type) `(values ,@(reverse rev) #:rest ,(parse-type name type registry))]
         [(cons (? keyword?) _) (bad name "malformed result sequence: ~s" results)]
         [(cons type more) (loop more (cons (parse-type name type registry) rev))]))]
    [_ (bad name "unknown result description: ~s" results)]))

;; parse-requirements : symbol? list? list? primitive-semantics-registry? -> list?
;;   Check requirement names, interface arities, and operand references.
(define (parse-requirements name requirements names registry)
  (for/list ([requirement (in-list requirements)])
    (unless (and (list? requirement) (pair? requirement))
      (bad name "malformed requirement: ~s" requirement))
    (define arity (hash-ref (primitive-semantics-registry-requirements registry) (car requirement) #f))
    (unless arity (bad name "unknown requirement: ~s" (car requirement)))
    (unless (= arity (length (cdr requirement)))
      (bad name "requirement arity mismatch: ~s" requirement))
    (for ([operand (in-list (cdr requirement))] [index (in-naturals)])
      (match operand
        [`(literal ,(? exact-nonnegative-integer?))
         #:when (and (= index 1) (memq (car requirement) '(list-index-in-range pair-prefix-length)))
         (void)]
        [id (unless (memq id names) (bad name "unbound requirement argument: ~s" id))]))
    requirement))

;; parse-effects : symbol? list? list? -> any/c
;;   Validate complete effect descriptions, keeping callback effects transitive.
(define (parse-effects name effects scalar-names)
  (cond
    [(member effects '((unknown) (none))) (car effects)]
    [else
     (when (null? effects) (bad name "use [effects none] for an empty effect set"))
     (when (check-duplicates effects) (bad name "duplicate effect"))
     (for ([effect (in-list effects)])
       (match effect
         [`(,(or 'read 'write 'io) ,region)
          (checked-member name 'effect-region region '(heap parameters ports external runtime-state))]
         [`(invoke ,id)
          (unless (memq id scalar-names) (bad name "unbound or repeated callback argument: ~s" id))]
         [(or '(control continuations) '(invoke-host) '(invoke-stored-procedure)) (void)]
         [_ (bad name "unknown effect: ~s" effect)]))
     effects]))

;; parse-fold : symbol? any/c primitive-semantics-registry? -> any/c
;;   Validate a symbolic evaluator reference without loading or running it.
(define (parse-fold name fold registry)
  (match fold
    ['never 'never]
    [`(,(and mode (or 'portable 'target)) ,id ,options ...)
     (unless (eq? mode (hash-ref (primitive-semantics-registry-evaluators registry) id #f))
       (bad name "unknown evaluator or wrong evaluator mode: ~s" fold))
     (match options
       ['() (void)]
       [`(#:when ,guard)
        (checked-member name 'fold-guard guard (primitive-semantics-registry-fold-guards registry))]
       [_ (bad name "malformed fold options: ~s" options)])
     fold]
    [_ (bad name "unknown fold description: ~s" fold)]))

;; parse-behavior : symbol? hash? list? primitive-semantics-registry? -> primitive-behavior?
;;   Normalize inherited/per-case facts with unknown behavior and disabled folding.
(define (parse-behavior name fields scalar-names registry)
  (primitive-behavior
   (parse-effects name (hash-ref fields 'effects '(unknown)) scalar-names)
   (checked-member name 'allocation (one name fields 'allocation 'unknown)
                   '(unknown none may (fresh mutable) (fresh immutable)))
   (checked-member name 'raises (one name fields 'raises 'unknown) '(unknown checks-only may))
   (checked-member name 'termination (one name fields 'termination 'unknown) '(unknown guaranteed may-diverge))
   (parse-fold name (one name fields 'fold 'never) registry)))

;; primitive-signature-arity : primitive-signature? -> procedure-arity?
;;   Derive positional arity; keyword requirements remain separate.
(define (primitive-signature-arity signature)
  (define minimum (+ (length (primitive-signature-arguments signature))
                     (if (primitive-signature-last signature) 1 0)))
  (if (primitive-signature-rest signature) (arity-at-least minimum) minimum))

;; arity-includes? : procedure-arity? exact-nonnegative-integer? -> boolean?
;;   Test a declared positional arity without treating unknown as permission.
(define (arity-includes? arity count)
  (cond
    [(arity-at-least? arity) (>= count (arity-at-least-value arity))]
    [(list? arity) (ormap (lambda (part) (arity-includes? part count)) arity)]
    [else (= arity count)]))

;; primitive-core-positional-signature : symbol? exact-nonnegative-integer? -> (or/c primitive-signature? #f)
;;   Find the signature for a verified core call with a positional-only interface.
(define (primitive-core-positional-signature name count)
  (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
  (and entry
       (for/first ([signature (in-list (primitive-semantics-signatures entry))]
                   #:when (and (null? (primitive-signature-keywords signature))
                               (arity-includes? (primitive-signature-arity signature) count)))
         signature)))

;; primitive-signature-result-arity : primitive-signature? exact-nonnegative-integer? -> (or/c procedure-arity? #f)
;;   Describe normal result counts conditionally, never proving that a call succeeds.
(define (primitive-signature-result-arity signature count)
  (and (arity-includes? (primitive-signature-arity signature) count)
       (match (primitive-signature-results signature)
         [`(same-values ,_)
          (- count (length (primitive-signature-arguments signature))
             (if (primitive-signature-last signature) 1 0))]
         [`(values ,types ...)
          (define tail (memq '#:rest types))
          (if tail (arity-at-least (- (length types) 2)) (length types))]
         [_ #f])))

;; normalize-arity : (listof (or/c exact-nonnegative-integer? arity-at-least?)) -> procedure-arity?
;;   Form an exact arity union without enumerating variadic ranges.
(define (normalize-arity arities)
  (define rests (filter arity-at-least? arities))
  (define fixed (sort (remove-duplicates (filter exact-nonnegative-integer? arities)) <))
  (define minimum
    (and (pair? rests)
         (for/fold ([minimum (apply min (map arity-at-least-value rests))])
                   ([arity (in-list (reverse fixed))])
           (if (= arity (sub1 minimum)) arity minimum))))
  (define exacts
    (filter (lambda (arity) (or (not minimum) (< arity minimum))) fixed))
  (define normalized (append exacts (if minimum (list (arity-at-least minimum)) '())))
  (if (= (length normalized) 1) (car normalized) normalized))

;; primitive-semantics-arity : primitive-semantics? -> procedure-arity?
;;   Derive a procedure's positional arity from all its signatures.
(define (primitive-semantics-arity entry)
  (normalize-arity (map primitive-signature-arity (primitive-semantics-signatures entry))))

;; keyword-set : primitive-signature? boolean? -> (listof keyword?)
;;   Return sorted required keywords, or all accepted keywords.
(define (keyword-set signature required-only?)
  (sort (for/list ([kw (in-list (primitive-signature-keywords signature))]
                  #:when (or (not required-only?) (primitive-keyword-required? kw)))
          (primitive-keyword-keyword kw)) keyword<?))

;; signatures-overlap? : primitive-signature? primitive-signature? -> boolean?
;;   Detect shared positional/keyword call shapes without considering argument types.
(define (signatures-overlap? a b)
  (define aa (primitive-signature-arity a))
  (define ba (primitive-signature-arity b))
  (and (cond
         [(and (arity-at-least? aa) (arity-at-least? ba)) #t]
         [(arity-at-least? aa) (arity-includes? aa ba)]
         [else (arity-includes? ba aa)])
       (andmap (lambda (key) (memq key (keyword-set b #f))) (keyword-set a #t))
       (andmap (lambda (key) (memq key (keyword-set a #f))) (keyword-set b #t))
       #t))

;; parse-signature : symbol? any/c hash? primitive-semantics-registry? -> primitive-signature?
;;   Parse a signature, merge case overrides, and validate scoped facts.
(define (parse-signature name datum common registry)
  (match datum
    [`(,formals -> ,results ,clauses ...)
     (define fields (clause-table name clauses case-keys))
     (define-values (arguments rest last) (parse-formals name formals registry))
     (define keywords (parse-keywords name (hash-ref fields 'keywords '()) registry))
     (define scalar-args (append arguments (if last (list last) '())
                                 (map primitive-keyword-argument keywords)))
     (define scalar-names (map primitive-argument-name scalar-args))
     (define names (append scalar-names (if rest (list (primitive-argument-name rest)) '())))
     (when (check-duplicates names) (bad name "duplicate argument name"))
     ;; An override must not hide a misspelled or out-of-scope common fact.
     (parse-behavior name common scalar-names registry)
     (define inherited
       (for/hasheq ([key (in-list behavior-keys)])
         (values key (hash-ref fields key (lambda () (hash-ref common key
                                                  (if (eq? key 'fold) '(never) '(unknown))))))))
     (define signature
       (primitive-signature arguments rest last keywords
                            (parse-results name results rest registry)
                            (parse-requirements name (hash-ref fields 'requires '()) names registry)
                            (parse-behavior name inherited scalar-names registry)))
     (when (pair? (primitive-behavior-allocation (primitive-signature-behavior signature)))
       ;; A rest-derived count of one at the minimum arity is insufficient.
       (match (primitive-signature-results signature)
         [`(values ,type)
          (when (or (memq type '(boolean false fixnum char void))
                    (and (pair? type) (eq? (car type) 'literal)))
            (bad name "fresh allocation conflicts with result type: ~s" type))]
         [_ (bad name "fresh allocation requires exactly one result")]))
     signature]
    [_ (bad name "expected [formals -> results clauses ...]: ~s" datum)]))

;; parse-primitive-semantics : symbol? list? [#:registry primitive-semantics-registry?] -> primitive-semantics?
;;   Validate descriptive metadata; the optional registry defaults to the pilot vocabulary.
(define (parse-primitive-semantics name clauses #:registry [registry default-primitive-semantics-registry])
  (unless (symbol? name) (raise-argument-error 'parse-primitive-semantics "symbol?" name))
  (define fields (clause-table name clauses entry-keys))
  (define binding (one name fields 'binding #f))
  (unless (binding-key? binding) (bad name "expected an explicit core/provider binding: ~s" binding))
  (define raw-signatures (hash-ref fields 'signatures '()))
  (when (null? raw-signatures) (bad name "at least one signature is required"))
  (define signatures (map (lambda (datum) (parse-signature name datum fields registry)) raw-signatures))
  (for* ([a (in-list signatures)] [b (in-list signatures)] #:when (not (eq? a b)))
    (when (signatures-overlap? a b) (bad name "overlapping call shapes")))
  (define predicate (one name fields 'predicate 'unknown))
  (unless (eq? predicate 'unknown)
    (parse-type name predicate registry)
    (for ([signature (in-list signatures)])
      (unless (and (equal? (primitive-signature-arity signature) 1)
                   (null? (primitive-signature-keywords signature))
                   (equal? (primitive-signature-results signature) '(values boolean)))
        (bad name "predicate requires unary, keyword-free, boolean signatures"))))
  (define rewrites (hash-ref fields 'rewrites '()))
  (when (check-duplicates rewrites) (bad name "duplicate rewrite rule"))
  (for ([rule (in-list rewrites)])
    (checked-member name 'rewrite rule (primitive-semantics-registry-rewrites registry)))
  (define lowering (one name fields 'lowering 'unknown))
  (define notes (hash-ref fields 'notes '()))
  (unless (andmap string? notes) (bad name "notes must be strings"))
  (define entry (primitive-semantics name (copy-datum binding) signatures (copy-datum predicate)
                                     rewrites lowering (map string->immutable-string notes)))
  (unless (eq? lowering 'unknown)
    (define interface (hash-ref (primitive-semantics-registry-lowerings registry) lowering #f))
    (unless interface (bad name "unknown lowering: ~s" lowering))
    (define arity (primitive-lowering-interface-arity interface))
    (unless (equal? (primitive-semantics-arity entry) (normalize-arity (if (list? arity) arity (list arity))))
      (bad name "lowering arity mismatch: ~s" lowering))
    (for ([signature (in-list signatures)])
      (unless (and (equal? (keyword-set signature #t) (sort (primitive-lowering-interface-required-keywords interface) keyword<?))
                   (equal? (keyword-set signature #f) (sort (primitive-lowering-interface-allowed-keywords interface) keyword<?)))
        (bad name "lowering keyword mismatch: ~s" lowering))))
  entry)

;; define-primitive-semantics : syntax -> syntax
;;   Define name:semantics, leaving the procedure name and compiler registries alone.
(define-syntax (define-primitive-semantics stx)
  (syntax-case stx ()
    [(_ name clause ...)
     (identifier? #'name)
     (with-syntax ([record-name (format-id #'name "~a:semantics" #'name)])
       #'(define record-name (parse-primitive-semantics 'name '(clause ...))))]
    [_ (raise-syntax-error 'define-primitive-semantics "expected a name and metadata clauses" stx)]))

;; build-primitive-semantics-table : (listof primitive-semantics?) -> immutable-hash?
;;   Key entries by declared ownership and reject duplicate names or owners.
(define (build-primitive-semantics-table entries)
  (define names (make-hasheq))
  (define owners (make-hash))
  (for/hash ([entry (in-list entries)])
    (define name (primitive-semantics-name entry))
    (define owner (primitive-semantics-binding entry))
    (when (hash-ref names name #f) (bad name "duplicate primitive entry"))
    (when (hash-ref owners owner #f) (bad name "duplicate binding owner: ~s" owner))
    (hash-set! names name #t)
    (hash-set! owners owner #t)
    (values owner entry)))

;; primitive-semantics-ref : hash? any/c -> (or/c primitive-semantics? #f)
;;   Look up an explicit ownership key; this does not resolve or certify bindings.
(define (primitive-semantics-ref table binding)
  (and (binding-key? binding) (hash-ref table binding #f)))

;; Pilot declarations. The compiler adopts approved arities, single-result
;; proofs, 19 boolean-result proofs, fifteen constant-fold policies and the
;; reviewed unary unused-call permissions. SCC pruning also
;; adopts values' call-specific normal result count and 19 fixed predicate counts.
;; Another adapter supplies values' existing direct unary identity rules.
;; Nineteen core predicates and thirteen character, string, and symbol
;; operations supply comparison repeatability. Twelve of the latter also
;; supply result-kind proofs for the existing typed comparisons.
;; The immutable? fold reads make-vector's mutable result and retains its call.
;; Three vector predicates also read its result type while retaining the call.
;; The box?, mutable-box?, immutable-box? and immutable? folds around box read its
;; result type with unchanged operand-only evaluation.
;; The same four folds around box-immutable use its immutable-box result.
;; The vector?, mutable-vector?, immutable-vector? and immutable? folds around
;; variadic vector use its mutable-vector result, with operand order unchanged.
;; Twelve entries describe the normal results of the remaining string, bytes and
;; immutable-vector constructor and conversion rules.
;; Other properties are not optimization permissions; omissions stay visible.

(define-primitive-semantics not
  [binding (core not)]
  [signatures [([x any]) -> (values boolean)]]
  [effects none]
  [allocation none]
  [raises checks-only]
  [termination guaranteed]
  [fold (portable host-not)]
  [lowering not])

(define-primitive-semantics fixnum?
  [binding (core fixnum?)]
  [signatures [([x any]) -> (values boolean)]]
  [effects none]
  [allocation none]
  [raises checks-only]
  [termination guaranteed]
  [predicate fixnum]
  [fold (target wr-signed-fixnum?)]
  [lowering fixnum?])

(define-primitive-semantics vector-ref
  [binding (core vector-ref)]
  [signatures
    [([v vector] [i exact-nonnegative-integer]) -> (values any)
     [requires (vector-index-in-range v i)]]]
  [effects (read heap)]
  [allocation none]
  [raises checks-only]
  [termination guaranteed]
  [rewrites literal-accessor]
  [lowering vector-ref])

(define-primitive-semantics make-vector
  [binding (core make-vector)]
  [signatures
    [([n exact-nonnegative-integer]) -> (values mutable-vector)
     [requires (target-vector-length-valid n)]]
    [([n exact-nonnegative-integer] [fill any]) -> (values mutable-vector)
     [requires (target-vector-length-valid n)]]]
  [effects none]
  [allocation may]
  [raises may]
  [lowering make-vector]
  [notes "The optional fill argument defaults to 0; length limits are target-specific."])

(define-primitive-semantics box
  [binding (core box)]
  [signatures [([value any]) -> (values mutable-box)]]
  [effects none]
  [allocation (fresh mutable)]
  [rewrites box-content-from-operand]
  [lowering box])

(define-primitive-semantics box-immutable
  [binding (core box-immutable)]
  [signatures [([value any]) -> (values immutable-box)]]
  [effects none]
  [allocation (fresh immutable)]
  [rewrites box-content-from-operand]
  [lowering box-immutable])

(define-primitive-semantics vector
  [binding (core vector)]
  [signatures [(#:rest [elements any]) -> (values mutable-vector)]]
  [effects none]
  [allocation (fresh mutable)]
  [rewrites vector-elements-from-operands]
  [lowering vector])

(define-primitive-semantics vector-immutable
  [binding (core vector-immutable)]
  [signatures [(#:rest [elements any]) -> (values immutable-vector)]]
  [effects none]
  [allocation may]
  [lowering vector-immutable])

(define-primitive-semantics vector->immutable-vector
  [binding (core vector->immutable-vector)]
  [signatures [([v vector]) -> (values immutable-vector)]]
  [effects (read heap)]
  [allocation may]
  [lowering vector->immutable-vector])

(define-primitive-semantics string
  [binding (core string)]
  [signatures [(#:rest [characters char]) -> (values mutable-string)]]
  [effects none]
  [allocation may]
  [rewrites comparison-repeatability]
  [lowering string])

(define-primitive-semantics make-string
  [binding (core make-string)]
  [signatures
    [([n exact-nonnegative-integer]) -> (values mutable-string)
     [requires (target-string-length-valid n)]]
    [([n exact-nonnegative-integer] [fill char]) -> (values mutable-string)
     [requires (target-string-length-valid n)]]]
  [effects none]
  [allocation may]
  [raises may]
  [lowering make-string]
  [notes "The optional fill defaults to the character with code point 0; the length limit is target-specific."])

(define-primitive-semantics string-copy
  [binding (core string-copy)]
  [signatures [([s string]) -> (values mutable-string)]]
  [effects (read heap)]
  [allocation may]
  [rewrites comparison-repeatability]
  [lowering string-copy])

(define-primitive-semantics string->immutable-string
  [binding (core string->immutable-string)]
  [signatures [([s string]) -> (values immutable-string)]]
  [effects (read heap)]
  [allocation may]
  [rewrites comparison-repeatability]
  [lowering string->immutable-string])

(define-primitive-semantics string-append-immutable
  [binding (core string-append-immutable)]
  [signatures [(#:rest [strings string]) -> (values immutable-string)]]
  [effects (read heap)]
  [allocation may]
  [rewrites comparison-repeatability]
  [lowering string-append-immutable])

(define-primitive-semantics symbol->immutable-string
  [binding (core symbol->immutable-string)]
  [signatures [([s symbol]) -> (values immutable-string)]]
  [effects (read heap)]
  [allocation may]
  [lowering symbol->immutable-string])

(define-primitive-semantics keyword->immutable-string
  [binding (core keyword->immutable-string)]
  [signatures [([k keyword]) -> (values immutable-string)]]
  [effects (read heap)]
  [allocation may]
  [lowering keyword->immutable-string])

(define-primitive-semantics bytes
  [binding (core bytes)]
  [signatures [(#:rest [octets byte]) -> (values mutable-bytes)]]
  [effects none]
  [allocation may]
  [lowering bytes])

(define-primitive-semantics make-bytes
  [binding (core make-bytes)]
  [signatures
    [([n exact-nonnegative-integer]) -> (values mutable-bytes)
     [requires (target-bytes-length-valid n)]]
    [([n exact-nonnegative-integer] [fill byte]) -> (values mutable-bytes)
     [requires (target-bytes-length-valid n)]]]
  [effects none]
  [allocation may]
  [raises may]
  [lowering make-bytes]
  [notes "The optional fill defaults to 0; the length limit is target-specific."])

(define-primitive-semantics bytes->immutable-bytes
  [binding (core bytes->immutable-bytes)]
  [signatures [([bs bytes]) -> (values immutable-bytes)]]
  [effects (read heap)]
  [allocation may]
  [lowering bytes->immutable-bytes])

;; Case operations return one character through the runtime's host mapping.
(define-syntax-rule (define-character-case-semantics name)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([c char]) -> (values char)]]
    [effects (read external)]
    [rewrites comparison-repeatability]
    [lowering name]))

(define-character-case-semantics char-upcase)
(define-character-case-semantics char-downcase)
(define-character-case-semantics char-foldcase)
(define-character-case-semantics char-titlecase)

(define-primitive-semantics integer->char
  [binding (core integer->char)]
  [signatures [([codepoint exact-integer]) -> (values char)
               [requires (unicode-scalar-value codepoint)]]]
  [effects none]
  [allocation none]
  [raises checks-only]
  [termination guaranteed]
  [rewrites comparison-repeatability]
  [lowering integer->char])

(define-primitive-semantics char->integer
  [binding (core char->integer)]
  [signatures [([c char]) -> (values fixnum)]]
  [effects none]
  [allocation none]
  [raises checks-only]
  [termination guaranteed]
  [rewrites comparison-repeatability]
  [lowering char->integer])

(define-primitive-semantics string-ref
  [binding (core string-ref)]
  [signatures [([s string] [i exact-nonnegative-integer]) -> (values char)
               [requires (string-index-in-range s i)]]]
  [effects (read heap)]
  [allocation none]
  [raises checks-only]
  [termination guaranteed]
  [rewrites comparison-repeatability literal-accessor]
  [lowering string-ref])

(define-primitive-semantics string-append
  [binding (core string-append)]
  [signatures [(#:rest [strings string]) -> (values string)]]
  [effects (read heap)]
  [allocation may]
  [rewrites comparison-repeatability]
  [lowering string-append])

(define-primitive-semantics string->symbol
  [binding (core string->symbol)]
  [signatures [([s string]) -> (values symbol)]]
  [effects (read heap) (read runtime-state) (write runtime-state)]
  [allocation may]
  [rewrites comparison-repeatability]
  [lowering string->symbol])

(define-primitive-semantics values
  [binding (core values)]
  [signatures [(#:rest [xs any]) -> (same-values xs)]]
  [effects none]
  ;; The runtime helper packs multiple results into temporary $Values arrays.
  ;; Identity of the returned values is preserved, but the operation allocates.
  [allocation may]
  ;; Resource failures of result packaging have not been characterized.
  [raises unknown]
  [termination guaranteed]
  [lowering values]
  [notes "Temporary result packaging may allocate; the individual values retain their identity."])

(define-primitive-semantics call-with-values
  [binding (core call-with-values)]
  [signatures
    [([producer procedure] [consumer procedure]) -> unknown
     [effects (invoke producer) (invoke consumer)]]]
  [lowering call-with-values])

(define-primitive-semantics current-output-port
  [binding (core current-output-port)]
  [signatures
    [() -> (values output-port) [effects (read parameters)] [raises checks-only]]
    [([port output-port]) -> (values void)
     [effects (read parameters) (write parameters)]]]
  ;; The setter reads the active overlay and can allocate a new binding.
  ;; Leave its resource-failure behavior unknown pending a separate review.
  [termination guaranteed]
  [lowering current-output-port]
  [notes "Omitting the optional port argument reads the active parameterization."])

;; These unary helpers check tags, immediates or immutable numeric data.
;; Their only call validation is the ordinary one-argument calling convention.
(define-syntax-rule (define-unary-predicate-semantics name evaluator)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([x any]) -> (values boolean)]]
    [effects none]
    [allocation none]
    [raises checks-only]
    [termination guaranteed]
    [fold evaluator]
    [lowering name]))

(define-unary-predicate-semantics boolean? (portable host-boolean?))
(define-unary-predicate-semantics char? (portable host-char?))
(define-unary-predicate-semantics null? (portable host-null?))
(define-unary-predicate-semantics void? never)
(define-unary-predicate-semantics eof-object? never)
(define-unary-predicate-semantics pair? (portable host-pair?))
(define-unary-predicate-semantics string? (portable host-string?))
(define-unary-predicate-semantics bytes? (portable host-bytes?))
(define-unary-predicate-semantics symbol? (portable host-symbol?))
(define-unary-predicate-semantics keyword? never)
(define-unary-predicate-semantics vector? (portable host-vector?))
(define-unary-predicate-semantics box? (portable host-box?))
(define-unary-predicate-semantics number? (portable host-number?))
(define-unary-predicate-semantics real? (portable host-real?))
(define-unary-predicate-semantics rational? (portable host-rational?))
(define-unary-predicate-semantics integer? (portable host-integer?))
(define-unary-predicate-semantics exact-integer? never)

;; Arithmetic describes normal returns. In particular, division can raise
;; after its type checks, and exact integer inputs can yield a rational result.
(define-primitive-semantics +
  [binding (core +)]
  [signatures [(#:rest [xs number]) -> (values number)]]
  [allocation may]
  [fold (portable host-add)]
  [rewrites unary-identity regroup-exact-integers drop-zero]
  [lowering +])

(define-primitive-semantics -
  [binding (core -)]
  [signatures [([x number] #:rest [xs number]) -> (values number)]]
  [allocation may]
  [fold (portable host-subtract)]
  [rewrites subtract-zero regroup-subtraction]
  [lowering -])

(define-primitive-semantics *
  [binding (core *)]
  [signatures [(#:rest [xs number]) -> (values number)]]
  [allocation may]
  [fold (portable host-multiply)]
  [rewrites unary-identity zero-annihilator regroup-exact-integers drop-one]
  [lowering *])

(define-primitive-semantics /
  [binding (core /)]
  [signatures [([x number] #:rest [xs number]) -> (values number)]]
  [allocation may]
  [raises may]
  [fold (portable host-divide)]
  [rewrites divide-by-one regroup-division]
  [lowering /])

(define-primitive-semantics add1
  [binding (core add1)]
  [signatures [([x number]) -> (values number)]]
  [allocation may]
  [rewrites exact-integer-preserving]
  [lowering add1])

(define-primitive-semantics sub1
  [binding (core sub1)]
  [signatures [([x number]) -> (values number)]]
  [allocation may]
  [rewrites exact-integer-preserving]
  [lowering sub1])

(define-primitive-semantics abs
  [binding (core abs)]
  [signatures [([x real]) -> (values real)]]
  [allocation may]
  [lowering abs])

(define-primitive-semantics bitwise-and
  [binding (core bitwise-and)]
  [signatures [(#:rest [xs exact-integer]) -> (values exact-integer)]]
  [allocation may]
  [rewrites unary-identity zero-annihilator regroup-bitwise-constants drop-minus-one]
  [lowering bitwise-and])

(define-primitive-semantics bitwise-ior
  [binding (core bitwise-ior)]
  [signatures [(#:rest [xs exact-integer]) -> (values exact-integer)]]
  [allocation may]
  [rewrites unary-identity regroup-bitwise-constants drop-zero]
  [lowering bitwise-ior])

(define-primitive-semantics bitwise-xor
  [binding (core bitwise-xor)]
  [signatures [(#:rest [xs exact-integer]) -> (values exact-integer)]]
  [allocation may]
  [rewrites unary-identity regroup-bitwise-constants drop-zero]
  [lowering bitwise-xor])

(define-primitive-semantics cons
  [binding (core cons)]
  [signatures [([head any] [tail any]) -> (values pair)]]
  [effects none]
  [allocation (fresh immutable)]
  [rewrites list-result-follows-tail pair-fields-from-operands]
  [lowering cons])

(define-primitive-semantics list
  [binding (core list)]
  [signatures
    [() -> (values (literal ()))]
    [([first any] #:rest [others any]) -> (values nonempty-list)]]
  [rewrites list-elements-from-operands]
  [lowering list])

(define-primitive-semantics list*
  [binding (core list*)]
  [signatures
    [([tail any]) -> (values any)]
    [([first any] [second any] #:rest [others any]) -> (values pair)]]
  [allocation may]
  [rewrites list-result-follows-tail list*-prefix-and-tail-from-operands unary-identity]
  [lowering list*])

(define-primitive-semantics append
  [binding (core append)]
  [signatures
    [() -> (values (literal ()))]
    [([tail any]) -> (values any)]
    [([first list] #:rest [prefix list] #:last [tail any]) -> (values any)]]
  [allocation may]
  [rewrites unary-identity]
  [lowering append])

;; Only the two-argument shape contains the reviewed empty-list rule.
;; The third operand, when supplied, must pass the runtime comparator checks.
(define-syntax-rule (define-list-operation-semantics name result rule extra ...)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([needle any] [xs list]) -> (values result)] extra ...]
    [rewrites rule]
    [lowering name]))

(define-syntax-rule (define-list-comparator-semantics name result rule)
  (define-list-operation-semantics name result rule
    [([needle any] [xs list] [same? procedure]) -> (values result)]))

(define-list-comparator-semantics member (or false pair) empty-list-search-result)
(define-list-operation-semantics memq (or false pair) empty-list-search-result)
(define-list-operation-semantics memv (or false pair) empty-list-search-result)
(define-list-comparator-semantics assoc (or false pair) empty-list-search-result)
(define-list-operation-semantics assq (or false pair) empty-list-search-result)
(define-list-operation-semantics assv (or false pair) empty-list-search-result)
(define-list-comparator-semantics remove any empty-list-removal-result)
(define-list-operation-semantics remq any empty-list-removal-result)
(define-list-operation-semantics remv any empty-list-removal-result)

;; The composed selectors can require additional pairs along the access path.
;; These declarations only describe the argument's first pair and normal result.
(define-syntax-rule (define-pair-selector-semantics name clause ...)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([xs pair]) -> (values any)]]
    [lowering name]
    clause ...))

(define-pair-selector-semantics car [rewrites literal-accessor])
(define-pair-selector-semantics cdr [rewrites literal-accessor])
(define-pair-selector-semantics caar [rewrites literal-accessor])
(define-pair-selector-semantics cdar [rewrites literal-accessor])
(define-pair-selector-semantics cadr [rewrites literal-accessor])
(define-pair-selector-semantics caddr [rewrites literal-accessor])
(define-pair-selector-semantics cddr [rewrites literal-accessor])
(define-pair-selector-semantics cadddr [rewrites literal-accessor])
(define-pair-selector-semantics cdddr [rewrites literal-accessor])

(define-pair-selector-semantics caaar)
(define-pair-selector-semantics caadr)
(define-pair-selector-semantics cadar)
(define-pair-selector-semantics cdaar)
(define-pair-selector-semantics cdadr)
(define-pair-selector-semantics cddar)

(define-pair-selector-semantics caaaar)
(define-pair-selector-semantics caaadr)
(define-pair-selector-semantics caadar)
(define-pair-selector-semantics caaddr)
(define-pair-selector-semantics cadaar)
(define-pair-selector-semantics cadadr)
(define-pair-selector-semantics caddar)
(define-pair-selector-semantics cdaaar)
(define-pair-selector-semantics cdaadr)
(define-pair-selector-semantics cdadar)
(define-pair-selector-semantics cdaddr)
(define-pair-selector-semantics cddaar)
(define-pair-selector-semantics cddadr)
(define-pair-selector-semantics cdddar)
(define-pair-selector-semantics cddddr)

(define-primitive-semantics list-ref
  [binding (core list-ref)]
  [signatures [([xs pair] [index exact-nonnegative-integer]) -> (values any)]]
  [rewrites literal-accessor]
  [lowering list-ref])

(define-primitive-semantics list-tail
  [binding (core list-tail)]
  ;; At index zero the value can be any tail, including an atomic one.
  [signatures [([xs any] [index exact-nonnegative-integer]) -> (values any)]]
  [lowering list-tail])

(define-primitive-semantics boolean=?
  [binding (core boolean=?)]
  [signatures [([left boolean] [right boolean]) -> (values boolean)]]
  [fold (portable host-boolean=?)]
  [rewrites same-typed-operands]
  [lowering boolean=?])

(define-primitive-semantics symbol=?
  [binding (core symbol=?)]
  [signatures [([left symbol] [right symbol]) -> (values boolean)]]
  [fold (portable host-symbol=?)]
  [rewrites same-typed-operands]
  [lowering symbol=?])

(define-primitive-semantics zero?
  [binding (core zero?)]
  [signatures [([value number]) -> (values boolean)]]
  [fold (portable host-zero?)]
  [lowering zero?])

(define-syntax-rule (define-variadic-comparison-semantics name type clause ...)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([first type] #:rest [rest type]) -> (values boolean)]]
    [lowering name]
    clause ...))

(define-variadic-comparison-semantics char=? char [rewrites same-typed-operands])
(define-variadic-comparison-semantics string=? string
  [fold (portable host-string=?)] [rewrites same-typed-operands])
(define-variadic-comparison-semantics bytes=? bytes)
(define-variadic-comparison-semantics string-ci=? string)
(define-variadic-comparison-semantics char<? char)
(define-variadic-comparison-semantics char<=? char)
(define-variadic-comparison-semantics char>? char)
(define-variadic-comparison-semantics char>=? char)
(define-variadic-comparison-semantics char-ci=? char)
(define-variadic-comparison-semantics char-ci<? char)
(define-variadic-comparison-semantics char-ci<=? char)
(define-variadic-comparison-semantics char-ci>? char)
(define-variadic-comparison-semantics char-ci>=? char)
(define-variadic-comparison-semantics string<? string [fold (portable host-string<?)])
(define-variadic-comparison-semantics string<=? string [fold (portable host-string<=?)])
(define-variadic-comparison-semantics string>? string [fold (portable host-string>?)])
(define-variadic-comparison-semantics string>=? string [fold (portable host-string>=?)])
(define-variadic-comparison-semantics bytes<? bytes)
(define-variadic-comparison-semantics bytes>? bytes)
(define-variadic-comparison-semantics = number [fold (portable host-=)])
(define-variadic-comparison-semantics < real [fold (portable host-<)])
(define-variadic-comparison-semantics <= real [fold (portable host-<=)])
(define-variadic-comparison-semantics > real [fold (portable host->)])
(define-variadic-comparison-semantics >= real [fold (portable host->=)])

(define-primitive-semantics unbox
  [binding (core unbox)]
  [signatures [([b box]) -> (values any)]]
  [effects (read heap)]
  [lowering unbox])

(define-primitive-semantics set-box!
  [binding (core set-box!)]
  [signatures [([b mutable-box] [value any]) -> (values void)]]
  [effects (read heap) (write heap)]
  [lowering set-box!])

(define-primitive-semantics vector-length
  [binding (core vector-length)]
  [signatures [([v vector]) -> (values exact-nonnegative-integer)]]
  [effects (read heap)]
  [rewrites literal-accessor]
  [lowering vector-length])

(define-primitive-semantics vector-empty?
  [binding (core vector-empty?)]
  [signatures [([v vector]) -> (values boolean)]]
  [effects (read heap)]
  [rewrites literal-accessor]
  [lowering vector-empty?])

(define-primitive-semantics vector-set!
  [binding (core vector-set!)]
  [signatures [([v mutable-vector] [i exact-nonnegative-integer] [value any]) -> (values void)
               [requires (vector-index-in-range v i)]]]
  [effects (read heap) (write heap)]
  [lowering vector-set!])

(define-primitive-semantics vector-fill!
  [binding (core vector-fill!)]
  [signatures [([v mutable-vector] [value any]) -> (values void)]]
  [effects (read heap) (write heap)]
  [lowering vector-fill!])

(define-primitive-semantics vector-copy
  [binding (core vector-copy)]
  [signatures [([v vector]) -> (values vector)]
              [([v vector] [start exact-nonnegative-integer]) -> (values vector)]
              [([v vector] [start exact-nonnegative-integer] [end exact-nonnegative-integer]) -> (values vector)]]
  [effects (read heap)]
  [allocation may]
  [lowering vector-copy]
  [notes "Omitted bounds default to 0 and the vector length."])

;; Optional copy bounds describe the source range. The runtime validates
;; both ranges and handles overlap when the operands share backing storage.
(define-syntax-rule (define-collection-copy!-semantics name mutable-type source-type)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures
     [([dest mutable-type] [at exact-nonnegative-integer] [src source-type]) -> (values void)]
     [([dest mutable-type] [at exact-nonnegative-integer] [src source-type]
       [start exact-nonnegative-integer]) -> (values void)]
     [([dest mutable-type] [at exact-nonnegative-integer] [src source-type]
       [start exact-nonnegative-integer] [end exact-nonnegative-integer]) -> (values void)]]
    [effects (read heap) (write heap)]
    [lowering name]
    [notes "Omitted source bounds default to 0 and the source length."]))

(define-collection-copy!-semantics vector-copy! mutable-vector vector)

(define-primitive-semantics string-length
  [binding (core string-length)]
  [signatures [([s string]) -> (values exact-nonnegative-integer)]]
  [effects (read heap)]
  [rewrites literal-accessor]
  [lowering string-length])

(define-primitive-semantics string-set!
  [binding (core string-set!)]
  [signatures [([s mutable-string] [i exact-nonnegative-integer] [value char]) -> (values void)
               [requires (string-index-in-range s i)]]]
  [effects (read heap) (write heap)]
  [lowering string-set!])

(define-primitive-semantics string-fill!
  [binding (core string-fill!)]
  [signatures [([s mutable-string] [value char]) -> (values void)]]
  [effects (read heap) (write heap)]
  [lowering string-fill!])

(define-primitive-semantics substring
  [binding (core substring)]
  [signatures [([s string] [start exact-nonnegative-integer]) -> (values string)]
              [([s string] [start exact-nonnegative-integer] [end exact-nonnegative-integer]) -> (values string)]]
  [effects (read heap)]
  [allocation may]
  [lowering substring]
  [notes "The optional end defaults to the string length in characters."])

(define-collection-copy!-semantics string-copy! mutable-string string)

(define-primitive-semantics bytes-length
  [binding (core bytes-length)]
  [signatures [([b bytes]) -> (values exact-nonnegative-integer)]]
  [effects (read heap)]
  [rewrites literal-accessor]
  [lowering bytes-length])

(define-primitive-semantics bytes-ref
  [binding (core bytes-ref)]
  [signatures [([b bytes] [i exact-nonnegative-integer]) -> (values byte)
               [requires (bytes-index-in-range b i)]]]
  [effects (read heap)]
  [rewrites literal-accessor]
  [lowering bytes-ref])

(define-primitive-semantics bytes-set!
  [binding (core bytes-set!)]
  [signatures [([b mutable-bytes] [i exact-nonnegative-integer] [value byte]) -> (values void)
               [requires (bytes-index-in-range b i)]]]
  [effects (read heap) (write heap)]
  [lowering bytes-set!])

(define-primitive-semantics bytes-fill!
  [binding (core bytes-fill!)]
  [signatures [([b mutable-bytes] [value byte]) -> (values void)]]
  [effects (read heap) (write heap)]
  [lowering bytes-fill!])

(define-primitive-semantics bytes-copy
  [binding (core bytes-copy)]
  [signatures [([b bytes]) -> (values bytes)]]
  [effects (read heap)]
  [allocation may]
  [lowering bytes-copy])

(define-collection-copy!-semantics bytes-copy! mutable-bytes bytes)

(define-primitive-semantics subbytes
  [binding (core subbytes)]
  [signatures [([b bytes] [start exact-nonnegative-integer]) -> (values bytes)]
              [([b bytes] [start exact-nonnegative-integer] [end exact-nonnegative-integer]) -> (values bytes)]]
  [effects (read heap)]
  [allocation may]
  [lowering subbytes]
  [notes "The optional end defaults to the byte-string length."])

(define-syntax-rule (define-typed-unary-predicate-semantics name type clause ...)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([v type]) -> (values boolean)]]
    [lowering name]
    clause ...))

(define-typed-unary-predicate-semantics immutable? any [rewrites literal-predicate])
(define-typed-unary-predicate-semantics mutable-box? any [rewrites literal-predicate])
(define-typed-unary-predicate-semantics immutable-box? any [rewrites literal-predicate])
(define-typed-unary-predicate-semantics mutable-vector? any [rewrites literal-predicate])
(define-typed-unary-predicate-semantics immutable-vector? any [rewrites literal-predicate])
(define-typed-unary-predicate-semantics mutable-string? any [rewrites literal-predicate])
(define-typed-unary-predicate-semantics immutable-string? any [rewrites literal-predicate])
(define-typed-unary-predicate-semantics mutable-bytes? any [rewrites literal-predicate])
(define-typed-unary-predicate-semantics immutable-bytes? any [rewrites literal-predicate])
(define-typed-unary-predicate-semantics mutable-hash? any)
(define-typed-unary-predicate-semantics immutable-hash? any)
(define-typed-unary-predicate-semantics hash? any)
(define-typed-unary-predicate-semantics hash-eq? hash)
(define-typed-unary-predicate-semantics hash-eqv? hash)
(define-typed-unary-predicate-semantics hash-equal? hash)
(define-typed-unary-predicate-semantics hash-equal-always? hash)

(define-syntax-rule (define-variadic-hash-constructor-semantics name)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [(#:rest [key-values any]) -> (values immutable-hash)
                 [requires (even-key-value-count key-values)]]]
    [lowering name]
    [notes "The entry point accepts any argument count. An unpaired key raises during the call."]))

(define-variadic-hash-constructor-semantics hash)
(define-variadic-hash-constructor-semantics hasheq)
(define-variadic-hash-constructor-semantics hasheqv)
(define-variadic-hash-constructor-semantics hashalw)

(define-syntax-rule (define-alist-hash-constructor-semantics name type)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [() -> (values type)]
                [([associations association-list]) -> (values type)]]
    [lowering name]
    [notes "The optional association list defaults to the empty list."]))

(define-alist-hash-constructor-semantics make-hash mutable-hash)
(define-alist-hash-constructor-semantics make-hasheq mutable-hash)
(define-alist-hash-constructor-semantics make-hasheqv mutable-hash)
(define-alist-hash-constructor-semantics make-hashalw mutable-hash)
(define-alist-hash-constructor-semantics make-immutable-hash immutable-hash)
(define-alist-hash-constructor-semantics make-immutable-hasheq immutable-hash)
(define-alist-hash-constructor-semantics make-immutable-hasheqv immutable-hash)
(define-alist-hash-constructor-semantics make-immutable-hashalw immutable-hash)

(define-primitive-semantics hash-count
  [binding (core hash-count)]
  [signatures [([table hash]) -> (values exact-nonnegative-integer)]]
  [lowering hash-count])

(define-primitive-semantics hash-copy
  [binding (core hash-copy)]
  [signatures [([table hash]) -> (values mutable-hash)]]
  [lowering hash-copy])

(define-typed-unary-predicate-semantics hash-empty? hash)

(define-primitive-semantics hash-has-key?
  [binding (core hash-has-key?)]
  [signatures [([table hash] [key any]) -> (values boolean)]]
  [lowering hash-has-key?])

(define-primitive-semantics hash-set
  [binding (core hash-set)]
  [signatures [([table immutable-hash] [key any] [value any]) -> (values immutable-hash)]]
  [lowering hash-set])

(define-primitive-semantics hash-set!
  [binding (core hash-set!)]
  [signatures [([table mutable-hash] [key any] [value any]) -> (values void)]]
  [lowering hash-set!])

(define-primitive-semantics hash-remove
  [binding (core hash-remove)]
  [signatures [([table immutable-hash] [key any]) -> (values immutable-hash)]]
  [lowering hash-remove])

(define-primitive-semantics hash-remove!
  [binding (core hash-remove!)]
  [signatures [([table mutable-hash] [key any]) -> (values void)]]
  [lowering hash-remove!])

(define-primitive-semantics hash-clear
  [binding (core hash-clear)]
  [signatures [([table immutable-hash]) -> (values immutable-hash)]]
  [lowering hash-clear])

(define-primitive-semantics hash-clear!
  [binding (core hash-clear!)]
  [signatures [([table mutable-hash]) -> (values void)]]
  [lowering hash-clear!])

(define-syntax-rule (define-hash-lookup-semantics name)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([table hash] [key any]) -> (values any)]
                [([table hash] [key any] [fallback any]) -> unknown]]
    [lowering name]
    [notes "Omitting the fallback raises on a miss. A fallback procedure can return any number of values."]))

(define-hash-lookup-semantics hash-ref)
(define-hash-lookup-semantics hash-ref-key)

(define-syntax-rule (define-hash-traversal-semantics name signatures clause ...)
  (define-primitive-semantics name
    [binding (core name)]
    signatures
    [lowering name]
    clause ...))

(define-syntax-rule (define-equality-semantics name clause ...)
  (define-hash-traversal-semantics name
    [signatures [([left any] [right any]) -> (values boolean)]]
    clause ...))

(define-equality-semantics eq? [fold (target wr-eq?)])
(define-equality-semantics eqv? [fold (target wr-eqv?)])
(define-equality-semantics equal? [fold (target wr-equal?)])
(define-equality-semantics equal-always?)

(define-syntax-rule (define-hash-code-semantics name)
  (define-hash-traversal-semantics name
    [signatures [([value any]) -> (values exact-integer)]]))

(define-hash-code-semantics eq-hash-code)
(define-hash-code-semantics eqv-hash-code)
(define-hash-code-semantics equal-hash-code)
(define-hash-code-semantics equal-always-hash-code)

(define-hash-traversal-semantics hash-iterate-first
  [signatures [([table hash]) -> (values (or exact-nonnegative-integer false))]])
(define-hash-traversal-semantics hash-iterate-next
  [signatures [([table hash] [position exact-nonnegative-integer]) -> (values (or exact-nonnegative-integer false))]])

(define-syntax-rule (define-hash-iterator-accessor-semantics name results)
  (define-hash-traversal-semantics name
    [signatures [([table hash] [position exact-nonnegative-integer]) -> results]
                [([table hash] [position exact-nonnegative-integer] [bad-position any]) -> results]]))

(define-hash-iterator-accessor-semantics hash-iterate-key (values any))
(define-hash-iterator-accessor-semantics hash-iterate-value (values any))
(define-hash-iterator-accessor-semantics hash-iterate-pair (values pair))
(define-hash-iterator-accessor-semantics hash-iterate-key+value (values any any))

(define-syntax-rule (define-hash-list-semantics name)
  (define-hash-traversal-semantics name
    [signatures [([table hash]) -> (values list)]
                [([table hash] [try-order? any]) -> (values list)]]))

(define-hash-list-semantics hash->list)
(define-hash-list-semantics hash-keys)
(define-hash-list-semantics hash-values)
(define-hash-traversal-semantics hash-keys-subset?
  [signatures [([left hash] [right hash]) -> (values boolean)]])

(define-hash-traversal-semantics hash-ref!
  [signatures [([table mutable-hash] [key any] [fallback any]) -> (values any)]])

(define-syntax-rule (define-hash-update-semantics name table-type result-type)
  (define-hash-traversal-semantics name
    [signatures [([table table-type] [key any] [updater procedure]) -> (values result-type)]
                [([table table-type] [key any] [updater procedure] [fallback any]) -> (values result-type)]]))

(define-hash-update-semantics hash-update immutable-hash immutable-hash)
(define-hash-update-semantics hash-update! mutable-hash void)

(define-syntax-rule (define-hash-walk-semantics name result-type)
  (define-hash-traversal-semantics name
    [signatures [([table hash] [proc procedure]) -> (values result-type)]
                [([table hash] [proc procedure] [try-order? any]) -> (values result-type)]]))

(define-hash-walk-semantics hash-for-each void)
(define-hash-walk-semantics hash-map list)

(define-syntax-rule (define-hash-filter-semantics name)
  (define-hash-traversal-semantics name
    [signatures [([table hash] [keep? procedure]) -> (values hash)]]))

(define-hash-filter-semantics hash-filter)
(define-hash-filter-semantics hash-filter-keys)
(define-hash-filter-semantics hash-filter-values)

(define-syntax-rule (define-exception-constructor-semantics name field ...)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([message string] [marks continuation-mark-set] field ...) -> (values exn)]]
    [lowering name]))

(define-syntax-rule (define-exception-family-semantics name make-name predicate field ...)
  (begin
    (define-exception-constructor-semantics name field ...)
    (define-exception-constructor-semantics make-name field ...)
    (define-typed-unary-predicate-semantics predicate any)))

(define-exception-family-semantics exn make-exn exn?)
(define-exception-family-semantics exn:fail make-exn:fail exn:fail?)
(define-exception-family-semantics exn:fail:contract make-exn:fail:contract exn:fail:contract?)
(define-exception-family-semantics exn:fail:contract:arity
  make-exn:fail:contract:arity exn:fail:contract:arity?)
(define-exception-family-semantics exn:fail:contract:continuation
  make-exn:fail:contract:continuation exn:fail:contract:continuation?)
(define-exception-family-semantics exn:fail:contract:divide-by-zero
  make-exn:fail:contract:divide-by-zero exn:fail:contract:divide-by-zero?)
(define-exception-family-semantics exn:fail:contract:non-fixnum-result
  make-exn:fail:contract:non-fixnum-result exn:fail:contract:non-fixnum-result?)
(define-exception-family-semantics exn:fail:contract:variable
  make-exn:fail:contract:variable exn:fail:contract:variable? [id symbol])
(define-exception-family-semantics exn:fail:read make-exn:fail:read exn:fail:read? [locations list])
(define-exception-family-semantics exn:fail:read:eof
  make-exn:fail:read:eof exn:fail:read:eof? [locations list])
(define-exception-family-semantics exn:fail:read:non-char
  make-exn:fail:read:non-char exn:fail:read:non-char? [locations list])

(define-exception-family-semantics exn:fail:out-of-memory
  make-exn:fail:out-of-memory exn:fail:out-of-memory?)
(define-exception-family-semantics exn:fail:unsupported
  make-exn:fail:unsupported exn:fail:unsupported?)
(define-exception-family-semantics exn:fail:user
  make-exn:fail:user exn:fail:user?)

(define-exception-family-semantics exn:fail:filesystem
  make-exn:fail:filesystem exn:fail:filesystem?)
(define-exception-family-semantics exn:fail:filesystem:exists
  make-exn:fail:filesystem:exists exn:fail:filesystem:exists?)
(define-exception-family-semantics exn:fail:filesystem:version
  make-exn:fail:filesystem:version exn:fail:filesystem:version?)
(define-exception-family-semantics exn:fail:filesystem:errno
  make-exn:fail:filesystem:errno exn:fail:filesystem:errno? [errno pair])
(define-exception-family-semantics exn:fail:filesystem:missing-module
  make-exn:fail:filesystem:missing-module exn:fail:filesystem:missing-module? [path any])
(define-exception-family-semantics exn:fail:network
  make-exn:fail:network exn:fail:network?)
(define-exception-family-semantics exn:fail:network:errno
  make-exn:fail:network:errno exn:fail:network:errno? [errno pair])

(define-exception-family-semantics exn:fail:syntax
  make-exn:fail:syntax exn:fail:syntax? [exprs list])
(define-exception-family-semantics exn:fail:syntax:missing-module
  make-exn:fail:syntax:missing-module exn:fail:syntax:missing-module? [exprs list] [path any])
(define-exception-family-semantics exn:fail:syntax:unbound
  make-exn:fail:syntax:unbound exn:fail:syntax:unbound? [exprs list])

(define-syntax-rule (define-exception-accessor-semantics name)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([exception exn]) -> (values any)]]
    [lowering name]))

(define-exception-accessor-semantics exn-message)
(define-exception-accessor-semantics exn-continuation-marks)
(define-exception-accessor-semantics exn:fail:contract:variable-id)
(define-exception-accessor-semantics exn:fail:read-srclocs)

(define-exception-accessor-semantics exn:fail:filesystem:errno-errno)
(define-exception-accessor-semantics exn:fail:filesystem:missing-module-path)
(define-exception-accessor-semantics exn:fail:network:errno-errno)

(define-exception-accessor-semantics exn:fail:syntax-exprs)
(define-exception-accessor-semantics exn:fail:syntax:missing-module-path)

(define-syntax-rule (define-srcloc-constructor-semantics name)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([source any] [line any] [column any] [position any] [span any]) -> (values srcloc)]]
    [lowering name]))

(define-syntax-rule (define-source-query-semantics name receiver)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([value receiver]) -> (values any)]]
    [lowering name]))

(define-srcloc-constructor-semantics srcloc)
(define-srcloc-constructor-semantics make-srcloc)
(define-typed-unary-predicate-semantics srcloc? any)
(define-source-query-semantics srcloc-source srcloc)
(define-source-query-semantics srcloc-line srcloc)
(define-source-query-semantics srcloc-column srcloc)
(define-source-query-semantics srcloc-position srcloc)
(define-source-query-semantics srcloc-span srcloc)
(define-source-query-semantics srcloc->string srcloc)

(define-typed-unary-predicate-semantics syntax? any)
(define-typed-unary-predicate-semantics identifier? any)

(define-primitive-semantics datum->syntax
  [binding (core datum->syntax)]
  [signatures [([context any] [datum any]) -> (values syntax)]
              [([context any] [datum any] [location any]) -> (values syntax)]
              [([context any] [datum any] [location any] [props any]) -> (values syntax)]
              [([context any] [datum any] [location any] [props any] [ignored any]) -> (values syntax)]]
  [lowering datum->syntax])

(define-source-query-semantics syntax-e syntax)
(define-source-query-semantics syntax->datum syntax)
(define-source-query-semantics syntax->list syntax)

(define-source-query-semantics syntax-source syntax)
(define-source-query-semantics syntax-line syntax)
(define-source-query-semantics syntax-column syntax)
(define-source-query-semantics syntax-position syntax)
(define-source-query-semantics syntax-span syntax)
(define-source-query-semantics syntax-srcloc syntax)
(define-source-query-semantics syntax-srclocs syntax)
(define-typed-unary-predicate-semantics exn:srclocs? any)
(define-source-query-semantics exn:srclocs-accessor any)

(define-primitive-semantics make-prefab-struct
  [binding (core make-prefab-struct)]
  [signatures [([key (or symbol list)] #:rest [fields any]) -> (values any)]]
  [lowering make-prefab-struct]
  [notes "Key validation and the required field count depend on the prefab shape."])

(define-typed-unary-predicate-semantics prefab-key? any)

(define-primitive-semantics prefab-struct-key
  [binding (core prefab-struct-key)]
  [signatures [([value any]) -> (values (or false symbol list))]]
  [lowering prefab-struct-key])

(define-primitive-semantics prefab-struct-type-key+field-count
  [binding (core prefab-struct-type-key+field-count)]
  [signatures [([type struct-type]) -> (values (or false pair))]]
  [lowering prefab-struct-type-key+field-count])

;; Each optional prefix of a factory has the same normal result tuple.
(define-syntax (define-structure-factory-semantics stx)
  (syntax-case stx ()
    [(_ name (required ...) (optional ...) (result ...) note)
     (let ()
       (define required-arguments (syntax->list #'(required ...)))
       (define optional-arguments (syntax->list #'(optional ...)))
       (define signatures
         (for/list ([count (in-range (add1 (length optional-arguments)))])
           #`[(#,@required-arguments #,@(take optional-arguments count)) -> (values result ...)]))
       #`(define-primitive-semantics name
           [binding (core name)]
           [signatures #,@signatures]
           [lowering name]
           [notes note]))]))

(define-structure-factory-semantics make-struct-type
  ([name symbol] [super (or false struct-type)] [fields exact-nonnegative-integer]
   [auto-fields exact-nonnegative-integer])
  ([auto-value any] [properties list] [inspector any] [procedure-spec (or false procedure exact-nonnegative-integer)]
   [immutables list] [guard (or false procedure)] [constructor-name (or false symbol)])
  (struct-type procedure procedure procedure procedure)
  "Property guards can run when attaching properties to the new type.")

(define-structure-factory-semantics make-struct-field-accessor
  ([accessor procedure] [index exact-nonnegative-integer])
  ([name (or false symbol)] [contract-name (or false string symbol)] [realm symbol])
  (procedure)
  "The generic accessor must accept a field index belonging to its structure type.")

(define-structure-factory-semantics make-struct-field-mutator
  ([mutator procedure] [index exact-nonnegative-integer])
  ([name (or false symbol)] [contract-name (or false string symbol)] [realm symbol])
  (procedure)
  "The generic mutator must accept a field index belonging to its structure type.")

(define-typed-unary-predicate-semantics struct-type? any)
(define-typed-unary-predicate-semantics struct-type-authentic? struct-type)
(define-typed-unary-predicate-semantics procedure-struct-type? struct-type)
(define-typed-unary-predicate-semantics struct-constructor-procedure? any)
(define-typed-unary-predicate-semantics struct-predicate-procedure? any)
(define-typed-unary-predicate-semantics struct-accessor-procedure? any)
(define-typed-unary-predicate-semantics struct-mutator-procedure? any)

(define-structure-factory-semantics make-struct-type-property
  ([name symbol])
  ([guard (or false symbol procedure)] [supers list] [can-impersonate any]
   [accessor-name (or false symbol)] [contract-name (or false string symbol)] [realm symbol])
  (struct-type-property procedure procedure)
  "The result tuple contains a descriptor, a predicate, and an accessor with optional fallback behavior.")

(define-typed-unary-predicate-semantics struct-type-property? any)
(define-typed-unary-predicate-semantics struct-type-property-accessor-procedure? any)

(define-primitive-semantics struct-type-property-predicate-procedure?
  [binding (core struct-type-property-predicate-procedure?)]
  [signatures [([value any]) -> (values boolean)]
              [([value any] [property (or false struct-type-property)]) -> (values boolean)]]
  [lowering struct-type-property-predicate-procedure?])

(define-primitive-semantics arity-at-least
  [binding (core arity-at-least)]
  [signatures [([minimum exact-nonnegative-integer]) -> (values any)]]
  [lowering arity-at-least])

(define-primitive-semantics make-arity-at-least
  [binding (core make-arity-at-least)]
  [signatures [([minimum exact-nonnegative-integer]) -> (values any)]]
  [lowering make-arity-at-least])

(define-primitive-semantics arity-at-least-value
  [binding (core arity-at-least-value)]
  [signatures [([arity any]) -> (values exact-nonnegative-integer)]]
  [lowering arity-at-least-value])

(define-typed-unary-predicate-semantics arity-at-least? any)
(define-typed-unary-predicate-semantics procedure? any [fold (portable host-procedure?)])
(define-typed-unary-predicate-semantics procedure-arity? any)
(define-typed-unary-predicate-semantics primitive? any)
(define-typed-unary-predicate-semantics primitive-closure? any)

(define-primitive-semantics procedure-arity
  [binding (core procedure-arity)]
  [signatures [([proc any]) -> (values any)]]
  [lowering procedure-arity])

(define-primitive-semantics procedure-arity-mask
  [binding (core procedure-arity-mask)]
  [signatures [([proc any]) -> (values exact-integer)]]
  [lowering procedure-arity-mask])

(define-primitive-semantics procedure-arity-includes?
  [binding (core procedure-arity-includes?)]
  [signatures [([proc any] [count exact-nonnegative-integer]) -> (values boolean)]
              [([proc any] [count exact-nonnegative-integer] [keywords-ok any]) -> (values boolean)]]
  [lowering procedure-arity-includes?])

(define-syntax-rule (define-arity-reducer-semantics name restriction-type)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures
     [([proc procedure] [restriction restriction-type]) -> (values procedure)]
     [([proc procedure] [restriction restriction-type] [name-hint (or false symbol)]) -> (values procedure)]
     [([proc procedure] [restriction restriction-type] [name-hint (or false symbol)] [realm symbol]) -> (values procedure)]]
    [lowering name]
    [notes "The requested arity must be a subset of the input procedure's arity."]))

(define-arity-reducer-semantics procedure-reduce-arity any)
(define-arity-reducer-semantics procedure-reduce-arity-mask exact-integer)

(define-primitive-semantics apply
  [binding (core apply)]
  [signatures [([proc procedure] #:rest [args any] #:last [tail list]) -> unknown
               [effects (invoke proc)]]]
  [lowering apply]
  [notes "The callee determines the number of results."])

(define-primitive-semantics compose
  [binding (core compose)]
  [signatures [(#:rest [procs procedure]) -> (values procedure)]]
  [lowering compose])

(define-primitive-semantics compose1
  [binding (core compose1)]
  [signatures [(#:rest [procs procedure]) -> (values procedure)]]
  [lowering compose1])

(define-primitive-semantics procedure-rename
  [binding (core procedure-rename)]
  [signatures [([proc procedure] [name symbol]) -> (values procedure)]
              [([proc procedure] [name symbol] [realm symbol]) -> (values procedure)]]
  [lowering procedure-rename])

(define-primitive-semantics procedure-realm
  [binding (core procedure-realm)]
  [signatures [([proc procedure]) -> (values symbol)]]
  [lowering procedure-realm])

(define-primitive-semantics procedure-specialize
  [binding (core procedure-specialize)]
  [signatures [([proc procedure]) -> (values procedure)]]
  [lowering procedure-specialize])

(define-primitive-semantics identity
  [binding (core identity)]
  [signatures [([value any]) -> (values any)]]
  [fold (portable host-identity)]
  [lowering identity])

(define-syntax-rule (define-date-constructor-semantics name result-type extra-field ...)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures
     [([second exact-nonnegative-integer] [minute exact-nonnegative-integer] [hour exact-nonnegative-integer]
       [day exact-nonnegative-integer] [month exact-nonnegative-integer] [year exact-integer]
       [week-day exact-nonnegative-integer] [year-day exact-nonnegative-integer] [dst boolean]
       [offset exact-integer] extra-field ...) -> (values result-type)]]
    [lowering name]))

(define-date-constructor-semantics date date)
(define-date-constructor-semantics make-date date)
(define-date-constructor-semantics date* date* [nanosecond exact-nonnegative-integer] [zone-name string])
(define-date-constructor-semantics make-date* date* [nanosecond exact-nonnegative-integer] [zone-name string])
(define-typed-unary-predicate-semantics date? any [fold (portable host-date?)])
(define-typed-unary-predicate-semantics date*? any [fold (portable host-date*?)])

(define-syntax-rule (define-date-field-semantics name record-type result-type)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([record record-type]) -> (values result-type)]]
    [lowering name]))

(define-date-field-semantics date-second date exact-nonnegative-integer)
(define-date-field-semantics date-minute date exact-nonnegative-integer)
(define-date-field-semantics date-hour date exact-nonnegative-integer)
(define-date-field-semantics date-day date exact-nonnegative-integer)
(define-date-field-semantics date-month date exact-nonnegative-integer)
(define-date-field-semantics date-year date exact-integer)
(define-date-field-semantics date-week-day date exact-nonnegative-integer)
(define-date-field-semantics date-year-day date exact-nonnegative-integer)
(define-date-field-semantics date-dst? date boolean)
(define-date-field-semantics date-time-zone-offset date exact-integer)
(define-date-field-semantics date*-nanosecond date* exact-nonnegative-integer)
(define-date-field-semantics date*-time-zone-name date* immutable-string)

(define-syntax-rule (define-nullary-clock-semantics name result-type)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [() -> (values result-type)]]
    [effects (read external)]
    [lowering name]))

(define-nullary-clock-semantics current-seconds exact-integer)
(define-nullary-clock-semantics current-inexact-milliseconds flonum)
(define-nullary-clock-semantics current-milliseconds exact-integer)
(define-nullary-clock-semantics current-gc-milliseconds exact-integer)
(define-nullary-clock-semantics current-date date*)

(define-primitive-semantics current-process-milliseconds
  [binding (core current-process-milliseconds)]
  [signatures [() -> (values exact-integer)]
              [([scope any]) -> (values exact-integer)]]
  [effects (read external)]
  [lowering current-process-milliseconds])

(define-primitive-semantics seconds->date
  [binding (core seconds->date)]
  [signatures [([seconds real]) -> (values date*)]
              [([seconds real] [local-time any]) -> (values date*)]]
  [effects (read external)]
  [lowering seconds->date])

(define-syntax-rule (define-boolean-parameter-semantics name)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures
     [() -> (values boolean) [effects (read parameters)]]
     [([value any]) -> (values void) [effects (read parameters) (write parameters)]]]
    [lowering name]))

(define-boolean-parameter-semantics print-pair-curly-braces)
(define-boolean-parameter-semantics print-mpair-curly-braces)
(define-boolean-parameter-semantics print-unreadable)
(define-boolean-parameter-semantics print-graph)
(define-boolean-parameter-semantics print-struct)
(define-boolean-parameter-semantics print-box)
(define-boolean-parameter-semantics print-vector-length)
(define-boolean-parameter-semantics print-hash-table)
(define-boolean-parameter-semantics print-boolean-long-form)
(define-boolean-parameter-semantics print-reader-abbreviations)
(define-boolean-parameter-semantics print-as-expression)
(define-boolean-parameter-semantics read-square-bracket-as-paren)
(define-boolean-parameter-semantics read-curly-brace-as-paren)
(define-boolean-parameter-semantics read-square-bracket-with-tag)
(define-boolean-parameter-semantics read-curly-brace-with-tag)
(define-boolean-parameter-semantics read-accept-reader)
(define-boolean-parameter-semantics read-accept-lang)
(define-boolean-parameter-semantics read-accept-compiled)
(define-boolean-parameter-semantics read-accept-box)
(define-boolean-parameter-semantics read-accept-bar-quote)
(define-boolean-parameter-semantics read-accept-graph)
(define-boolean-parameter-semantics read-syntax-accept-graph)
(define-boolean-parameter-semantics read-accept-dot)
(define-boolean-parameter-semantics read-accept-infix-dot)
(define-boolean-parameter-semantics read-accept-quasiquote)
(define-boolean-parameter-semantics read-cdot)
(define-boolean-parameter-semantics read-single-flonum)
(define-boolean-parameter-semantics read-decimal-as-inexact)
(define-boolean-parameter-semantics read-case-sensitive)
(define-boolean-parameter-semantics error-print-source-location)
(define-boolean-parameter-semantics load-on-demand-enabled)
(define-boolean-parameter-semantics use-user-specific-search-paths)

(define-syntax-rule (define-typed-parameter-semantics name result-type argument-type)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [() -> (values result-type) [effects (read parameters)]]
                [([value argument-type]) -> (values void) [effects (read parameters) (write parameters)]]]
    [lowering name]))

(define-typed-parameter-semantics print-syntax-width real real)
(define-typed-parameter-semantics error-print-width exact-nonnegative-integer exact-nonnegative-integer)
(define-typed-parameter-semantics current-print procedure procedure)
(define-typed-parameter-semantics current-read-interaction procedure procedure)
(define-typed-parameter-semantics current-readtable false false)
(define-typed-parameter-semantics error-value->string-handler procedure procedure)
(define-typed-parameter-semantics error-syntax->string-handler procedure procedure)
(define-typed-parameter-semantics error-syntax->name-handler procedure procedure)
(define-typed-parameter-semantics error-module-path->string-handler procedure procedure)

(define-typed-parameter-semantics current-namespace any any)
(define-typed-parameter-semantics current-compile-realm symbol symbol)
(define-typed-parameter-semantics current-compile-target-machine (or symbol false) (or symbol false))
(define-typed-parameter-semantics current-directory path (or path string))
(define-typed-parameter-semantics current-directory-for-user path (or path string))
(define-typed-parameter-semantics current-load-relative-directory (or path false) (or path string false))
(define-typed-parameter-semantics current-environment-variables any any)
(define-typed-parameter-semantics current-pseudo-random-generator any any)

(define-typed-parameter-semantics current-logger any any)
(define-typed-parameter-semantics current-thread-group any any)
(define-typed-parameter-semantics current-custodian any any)
(define-typed-parameter-semantics current-security-guard any any)

(define-primitive-semantics current-parameterization
  [binding (core current-parameterization)]
  [signatures [() -> (values any)]]
  [effects (read parameters)]
  [lowering current-parameterization])

(define-typed-unary-predicate-semantics parameter? any)
(define-typed-unary-predicate-semantics parameterization? any)

(define-primitive-semantics call-with-parameterization
  [binding (core call-with-parameterization)]
  [signatures [([parameterization any] [thunk procedure]) -> unknown]]
  [effects (read parameters) (write parameters) (invoke thunk)]
  [lowering call-with-parameterization])

(define-syntax-rule (define-runtime-resource-semantics name clause ...)
  (define-primitive-semantics name
    [binding (core name)]
    clause ...
    [lowering name]))

(define-runtime-resource-semantics make-pseudo-random-generator
  [signatures [() -> (values any)]]
  [allocation may])

(define-typed-unary-predicate-semantics pseudo-random-generator? any)

(define-runtime-resource-semantics random
  [signatures
   [() -> (values flonum)]
   [([count-or-generator any]) -> (values (or exact-integer flonum))]
   [([first exact-integer] [bound-or-generator any]) -> (values exact-integer)]
   [([min exact-integer] [max exact-integer] [generator any]) -> (values exact-integer)]]
  [effects (read parameters) (read heap) (write heap)]
  [allocation may]
  [notes "Explicit generators receive the state update. WebRacket uses its own generator and fixnum bounds."])

(define-runtime-resource-semantics random-seed
  [signatures [([seed exact-nonnegative-integer]) -> (values void)]]
  [effects (read parameters) (write heap)])

(define-runtime-resource-semantics flrandom
  [signatures [() -> (values flonum)]
              [([generator any]) -> (values flonum)]]
  [effects (read parameters) (read heap) (write heap)]
  [allocation may])

(define-runtime-resource-semantics make-thread-group
  [signatures [() -> (values any) [effects (read parameters)]]
              [([parent any]) -> (values any)]]
  [allocation may])

(define-typed-unary-predicate-semantics thread-group? any [fold (portable host-thread-group?)])

(define-runtime-resource-semantics make-thread-cell
  [signatures [([value any]) -> (values any)]
              [([value any] [preserved? any]) -> (values any)]]
  [allocation may])

(define-typed-unary-predicate-semantics thread-cell? any)

(define-runtime-resource-semantics thread-cell-ref
  [signatures [([cell any]) -> (values any)]]
  [effects (read heap)])

(define-runtime-resource-semantics thread-cell-set!
  [signatures [([cell any] [value any]) -> (values void)]]
  [effects (write heap)])

(define-runtime-resource-semantics make-custodian
  [signatures [() -> (values any) [effects (read parameters)]]
              [([parent any]) -> (values any)]]
  [allocation may])

(define-typed-unary-predicate-semantics custodian? any [fold (portable host-custodian?)])

(define-runtime-resource-semantics custodian-shutdown-all
  [signatures [([custodian any]) -> (values void)]]
  [effects (read heap) (write heap)]
  [notes "Marks the WebRacket custodian as shut down."])

(define-runtime-resource-semantics custodian-shut-down?
  [signatures [([custodian any]) -> (values boolean)]]
  [effects (read heap)])

(define-runtime-resource-semantics make-custodian-box
  [signatures [([custodian any] [value any]) -> (values any)]]
  [effects (read heap)]
  [allocation may])

(define-typed-unary-predicate-semantics custodian-box? any [fold (portable host-custodian-box?)])

(define-runtime-resource-semantics custodian-box-value
  [signatures [([box any]) -> (values any)]]
  [effects (read heap)])

(define-runtime-resource-semantics make-security-guard
  [signatures [([parent any] [file-check procedure] [network-check procedure]) -> (values any)]
              [([parent any] [file-check procedure] [network-check procedure]
                [link-check (or procedure false)]) -> (values any)]]
  [allocation may]
  [notes "Validates and stores hooks with the required arities."])

(define-typed-unary-predicate-semantics security-guard? any [fold (portable host-security-guard?)])

(define-runtime-resource-semantics make-logger
  [signatures [(#:rest [options any]) -> (values any)]]
  [allocation may]
  [notes "The minimal logger retains its optional name."])

(define-typed-unary-predicate-semantics logger? any)

(define-runtime-resource-semantics logger-name
  [signatures [([logger any]) -> (values (or symbol false))]]
  [effects (read heap)])

(define-runtime-resource-semantics log-level?
  [signatures [([logger any] [level symbol]) -> (values boolean)]
              [([logger any] [level symbol] [topic (or symbol false)]) -> (values boolean)]]
  [effects (read runtime-state)]
  [notes "The inert logger reports no enabled levels."])

(define-runtime-resource-semantics log-max-level
  [signatures [([logger any]) -> (values (or symbol false))]
              [([logger any] [topic (or symbol false)]) -> (values (or symbol false))]]
  [effects (read runtime-state)])

(define-runtime-resource-semantics log-message
  [signatures [([logger any] [level symbol] [message string]) -> (values void)]
              [([logger any] [level symbol] [topic-or-message (or symbol false string)]
                [message-or-data any]) -> (values void)]
              [([logger any] [level symbol] [topic-or-message (or symbol false string)]
                [message-or-data any] [data-or-prefix any]) -> (values void)]
              [([logger any] [level symbol] [topic (or symbol false)] [message string]
                [data any] [prefix-message? any]) -> (values void)]]
  [notes "Validates the level, optional topic, and message. Event delivery is inert."])

(define-runtime-resource-semantics make-log-receiver
  [signatures [([logger any] [level symbol] #:rest [filters any]) -> (values any)]]
  [allocation may])

(define-typed-unary-predicate-semantics log-receiver? any)

(define-runtime-resource-semantics make-channel
  [signatures [() -> (values any)]]
  [allocation may]
  [notes "WebRacket channels hold a single pending value."])

(define-typed-unary-predicate-semantics channel? any)
(define-typed-unary-predicate-semantics channel-put-evt? any)

(define-runtime-resource-semantics channel-put
  [signatures [([channel any] [value any]) -> (values void)]]
  [effects (write heap)]
  [notes "Replaces the pending value immediately."])

(define-runtime-resource-semantics channel-get
  [signatures [([channel any]) -> (values any)]]
  [effects (read heap) (write heap)]
  [notes "Consumes the pending value or returns false if the channel is empty."])

(define-runtime-resource-semantics channel-try-get
  [signatures [([channel any]) -> (values any)]]
  [effects (read heap) (write heap)])

(define-runtime-resource-semantics channel-put-evt
  [signatures [([channel any] [value any]) -> (values any)]]
  [allocation may])

(define-runtime-resource-semantics make-semaphore
  [signatures [() -> (values any)]
              [([count exact-nonnegative-integer]) -> (values any)]]
  [allocation may]
  [notes "The single-threaded semaphore uses a bounded counter."])

(define-typed-unary-predicate-semantics semaphore? any)
(define-typed-unary-predicate-semantics semaphore-peek-evt? any)

(define-runtime-resource-semantics semaphore-post
  [signatures [([semaphore any]) -> (values void)]]
  [effects (read heap) (write heap)])

(define-runtime-resource-semantics semaphore-try-wait?
  [signatures [([semaphore any]) -> (values boolean)]]
  [effects (read heap) (write heap)])

(define-runtime-resource-semantics call-with-semaphore
  [signatures
   [([semaphore any] [proc procedure]) -> unknown
    [effects (read heap) (write heap) (invoke proc)]]
   [([semaphore any] [proc procedure] [try-fail (or false procedure)] #:rest [args any]) -> unknown
    [effects (read heap) (write heap) (invoke proc) (invoke try-fail)]]])

(define-runtime-resource-semantics semaphore-peek-evt
  [signatures [([semaphore any]) -> (values any)]]
  [allocation may])

(define-typed-unary-predicate-semantics evt? any)
(define-typed-unary-predicate-semantics handle-evt? any)

(define-runtime-resource-semantics handle-evt
  [signatures [([event any] [handler procedure]) -> (values any)]]
  [allocation may])

(define-runtime-resource-semantics sync
  [signatures [(#:rest [events any]) -> unknown]]
  [notes "Polls the supported event kinds and can return results from an event handler."])

(define-runtime-resource-semantics sync/timeout
  [signatures [([timeout (or false real procedure)] #:rest [events any]) -> unknown]]
  [notes "Polls once. An event handler or timeout thunk can supply the results."])

(define-runtime-resource-semantics make-will-executor
  [signatures [() -> (values any)]]
  [allocation may])

(define-typed-unary-predicate-semantics will-executor? any [fold (portable host-will-executor?)])

(define-runtime-resource-semantics will-register
  [signatures [([executor any] [value any] [handler procedure]) -> (values void)]]
  [effects (read heap) (write heap)]
  [allocation may]
  [notes "The current executor retains registrations."])

(define-runtime-resource-semantics will-try-execute
  [signatures [([executor any]) -> unknown]
              [([executor any] [fallback any]) -> unknown]]
  [notes "The current inert executor returns the fallback immediately."])

(define-runtime-resource-semantics will-execute
  [signatures [([executor any]) -> unknown]]
  [notes "The current inert executor returns false immediately."])

(define-syntax-rule (define-character-query-semantics name type)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([c char]) -> (values type)]]
    [lowering name]))

(define-character-query-semantics char-alphabetic? boolean)
(define-character-query-semantics char-lower-case? boolean)
(define-character-query-semantics char-upper-case? boolean)
(define-character-query-semantics char-title-case? boolean)
(define-character-query-semantics char-numeric? boolean)
(define-character-query-semantics char-symbolic? boolean)
(define-character-query-semantics char-punctuation? boolean)
(define-character-query-semantics char-graphic? boolean)
(define-character-query-semantics char-whitespace? boolean)
(define-character-query-semantics char-blank? boolean)
(define-character-query-semantics char-iso-control? boolean)
(define-character-query-semantics char-extended-pictographic? boolean)
(define-character-query-semantics char-general-category symbol)
(define-character-query-semantics char-grapheme-break-property symbol)
(define-character-query-semantics char-utf-8-length (or (literal 1) (literal 2) (literal 3) (literal 4)))

(define-primitive-semantics char-grapheme-step
  [binding (core char-grapheme-step)]
  [signatures [([c char] [state fixnum]) -> (values boolean fixnum)]]
  [lowering char-grapheme-step]
  [notes "Start with state 0 and pass the returned state to the next call on the same runtime."])

(define-primitive-semantics string-grapheme-span
  [binding (core string-grapheme-span)]
  [signatures [([s string] [start exact-nonnegative-integer]) -> (values exact-nonnegative-integer)]
              [([s string] [start exact-nonnegative-integer] [end exact-nonnegative-integer])
               -> (values exact-nonnegative-integer)]]
  [lowering string-grapheme-span]
  [notes "The optional end defaults to the string length in characters. The result counts code points."])

(define-primitive-semantics string-utf-8-length
  [binding (core string-utf-8-length)]
  [signatures [([s string]) -> (values exact-nonnegative-integer)]
              [([s string] [start exact-nonnegative-integer]) -> (values exact-nonnegative-integer)]
              [([s string] [start exact-nonnegative-integer] [end exact-nonnegative-integer])
               -> (values exact-nonnegative-integer)]]
  [lowering string-utf-8-length]
  [notes "Start defaults to 0 and end defaults to the string length. The result counts encoded bytes."])

(define-primitive-semantics bytes-utf-8-length
  [binding (core bytes-utf-8-length)]
  [signatures [([b bytes]) -> (values (or false exact-nonnegative-integer))]
              [([b bytes] [err-char (or false char)]) -> (values (or false exact-nonnegative-integer))]
              [([b bytes] [err-char (or false char)] [start exact-nonnegative-integer])
               -> (values (or false exact-nonnegative-integer))]
              [([b bytes] [err-char (or false char)] [start exact-nonnegative-integer] [end exact-nonnegative-integer])
               -> (values (or false exact-nonnegative-integer))]]
  [lowering bytes-utf-8-length]
  [notes "Err-char defaults to #f, start to 0, and end to the byte-string length. The result is a decoded character count or #f."])

(define-typed-unary-predicate-semantics complex? any [fold (portable host-complex?)])
(define-typed-unary-predicate-semantics flonum? any [fold (portable host-flonum?)])
(define-typed-unary-predicate-semantics double-flonum? any)
(define-typed-unary-predicate-semantics single-flonum? any)
(define-primitive-semantics single-flonum-available?
  [binding (core single-flonum-available?)]
  [signatures [() -> (values boolean)]]
  [lowering single-flonum-available?])
(define-typed-unary-predicate-semantics fixnum-for-every-system? any)
(define-typed-unary-predicate-semantics fxzero? any)
(define-typed-unary-predicate-semantics byte? any)
(define-typed-unary-predicate-semantics exact-nonnegative-integer? any)
(define-typed-unary-predicate-semantics exact-positive-integer? any)
(define-typed-unary-predicate-semantics positive-integer? any)
(define-typed-unary-predicate-semantics negative-integer? any)
(define-typed-unary-predicate-semantics nonpositive-integer? any)
(define-typed-unary-predicate-semantics nonnegative-integer? any)
(define-typed-unary-predicate-semantics natural? any)
(define-typed-unary-predicate-semantics positive? real [fold (portable host-positive?)])
(define-typed-unary-predicate-semantics negative? real [fold (portable host-negative?)])
(define-typed-unary-predicate-semantics even? integer)
(define-typed-unary-predicate-semantics odd? integer)

(define-syntax-rule (define-numeric-operation-semantics name formals result ...)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [formals -> (values result ...)]]
    [lowering name]))

(define-numeric-operation-semantics quotient ([n integer] [m integer]) real)
(define-numeric-operation-semantics remainder ([n integer] [m integer]) real)
(define-numeric-operation-semantics modulo ([n integer] [m integer]) real)
(define-numeric-operation-semantics quotient/remainder ([n integer] [m integer]) real real)
(define-numeric-operation-semantics gcd (#:rest [xs rational]) real)
(define-numeric-operation-semantics lcm (#:rest [xs rational]) real)
(define-numeric-operation-semantics integer-sqrt ([n integer]) number)
(define-numeric-operation-semantics integer-sqrt/remainder ([n integer]) number number)

(define-numeric-operation-semantics round ([x real]) real)
(define-numeric-operation-semantics floor ([x real]) real)
(define-numeric-operation-semantics ceiling ([x real]) real)
(define-numeric-operation-semantics truncate ([x real]) real)
(define-numeric-operation-semantics exact-round ([x rational]) exact-integer)
(define-numeric-operation-semantics exact-floor ([x rational]) exact-integer)
(define-numeric-operation-semantics exact-ceiling ([x rational]) exact-integer)
(define-numeric-operation-semantics exact-truncate ([x rational]) exact-integer)
(define-numeric-operation-semantics numerator ([x rational]) real)
(define-numeric-operation-semantics denominator ([x rational]) real)

(define-numeric-operation-semantics bitwise-not ([n exact-integer]) exact-integer)
(define-numeric-operation-semantics bitwise-bit-set? ([n exact-integer] [index exact-nonnegative-integer]) boolean)
(define-numeric-operation-semantics bitwise-first-bit-set ([n exact-integer]) exact-integer)
(define-numeric-operation-semantics bitwise-bit-field
  ([n exact-integer] [start exact-nonnegative-integer] [end exact-nonnegative-integer]) exact-nonnegative-integer)
(define-numeric-operation-semantics arithmetic-shift ([n exact-integer] [shift exact-integer]) exact-integer)
(define-numeric-operation-semantics integer-length ([n exact-integer]) exact-nonnegative-integer)

(define-typed-unary-predicate-semantics exact? number [fold (portable host-exact?)])
(define-typed-unary-predicate-semantics inexact? number [fold (portable host-inexact?)])
(define-typed-unary-predicate-semantics inexact-real? any)
(define-typed-unary-predicate-semantics nan? real)
(define-typed-unary-predicate-semantics infinite? real)

(define-numeric-operation-semantics exact->inexact ([z number]) number)
(define-numeric-operation-semantics inexact->exact ([z number]) number)
(define-numeric-operation-semantics real->double-flonum ([x real]) flonum)
(define-numeric-operation-semantics rationalize ([x real] [tolerance real]) real)

(define-numeric-operation-semantics make-rectangular ([x real] [y real]) number)
(define-numeric-operation-semantics make-polar ([magnitude real] [angle real]) number)
(define-numeric-operation-semantics real-part ([z number]) real)
(define-numeric-operation-semantics imag-part ([z number]) real)
(define-numeric-operation-semantics magnitude ([z number]) real)
(define-numeric-operation-semantics angle ([z number]) real)
(define-numeric-operation-semantics conjugate ([z number]) number)

(define-numeric-operation-semantics sqrt ([z number]) number)
(define-numeric-operation-semantics expt ([z number] [w number]) number)
(define-numeric-operation-semantics exp ([z number]) number)
(define-primitive-semantics log
  [binding (core log)]
  [signatures [([z number]) -> (values number)]
              [([z number] [base number]) -> (values number)]]
  [lowering log]
  [notes "The optional base defaults to e. Exact zeros can raise divide-by-zero."])

(define-numeric-operation-semantics sin ([z number]) number)
(define-numeric-operation-semantics cos ([z number]) number)
(define-numeric-operation-semantics tan ([z number]) number)
(define-numeric-operation-semantics asin ([z number]) number)
(define-numeric-operation-semantics acos ([z number]) number)
(define-primitive-semantics atan
  [binding (core atan)]
  [signatures [([z number]) -> (values number)]
              [([y real] [x real]) -> (values real)]]
  [lowering atan]
  [notes "One argument computes arctangent. The two-argument quadrant angle preserves exact zero and raises at the exact origin."])

(define-numeric-operation-semantics fx+ (#:rest [xs fixnum]) fixnum)
(define-numeric-operation-semantics fx- ([x fixnum] #:rest [xs fixnum]) fixnum)
(define-numeric-operation-semantics fx* (#:rest [xs fixnum]) fixnum)
(define-numeric-operation-semantics fxabs ([x fixnum]) fixnum)
(define-numeric-operation-semantics fxquotient ([x fixnum] [y fixnum]) fixnum)
(define-numeric-operation-semantics fxremainder ([x fixnum] [y fixnum]) fixnum)
(define-numeric-operation-semantics fxmodulo ([x fixnum] [y fixnum]) fixnum)

(define-numeric-operation-semantics fx= ([x fixnum] #:rest [xs fixnum]) boolean)
(define-numeric-operation-semantics fx< ([x fixnum] #:rest [xs fixnum]) boolean)
(define-numeric-operation-semantics fx<= ([x fixnum] #:rest [xs fixnum]) boolean)
(define-numeric-operation-semantics fx> ([x fixnum] #:rest [xs fixnum]) boolean)
(define-numeric-operation-semantics fx>= ([x fixnum] #:rest [xs fixnum]) boolean)
(define-numeric-operation-semantics fxmin ([x fixnum] #:rest [xs fixnum]) fixnum)
(define-numeric-operation-semantics fxmax ([x fixnum] #:rest [xs fixnum]) fixnum)

(define-numeric-operation-semantics fxand (#:rest [xs fixnum]) fixnum)
(define-numeric-operation-semantics fxior (#:rest [xs fixnum]) fixnum)
(define-numeric-operation-semantics fxxor (#:rest [xs fixnum]) fixnum)
(define-numeric-operation-semantics fxnot ([x fixnum]) fixnum)
(define-primitive-semantics fxlshift
  [binding (core fxlshift)]
  [signatures [([x fixnum] [count fixnum]) -> (values fixnum)]]
  [lowering fxlshift]
  [notes "Checked shift counts range from zero to the target sign-bit position. A left shift can overflow."])
(define-primitive-semantics fxrshift
  [binding (core fxrshift)]
  [signatures [([x fixnum] [count fixnum]) -> (values fixnum)]]
  [lowering fxrshift]
  [notes "Checked shift counts range from zero to the target sign-bit position."])

(define-numeric-operation-semantics fx->fl ([x fixnum]) flonum)
(define-numeric-operation-semantics fl->fx ([x flonum]) fixnum)
(define-primitive-semantics most-positive-fixnum
  [binding (core most-positive-fixnum)]
  [signatures [() -> (values fixnum)]]
  [lowering most-positive-fixnum]
  [notes "Return the upper bound for the WebRacket target, whose fixnum width can differ from the host."])
(define-primitive-semantics most-negative-fixnum
  [binding (core most-negative-fixnum)]
  [signatures [() -> (values fixnum)]]
  [lowering most-negative-fixnum]
  [notes "Return the lower bound for the WebRacket target, whose fixnum width can differ from the host."])

(define-numeric-operation-semantics fl+ (#:rest [xs flonum]) flonum)
(define-numeric-operation-semantics fl- ([x flonum] #:rest [xs flonum]) flonum)
(define-numeric-operation-semantics fl* (#:rest [xs flonum]) flonum)
(define-numeric-operation-semantics fl/ ([x flonum] #:rest [xs flonum]) flonum)
(define-numeric-operation-semantics flabs ([x flonum]) flonum)

(define-numeric-operation-semantics fl= ([x flonum] #:rest [xs flonum]) boolean)
(define-numeric-operation-semantics fl< ([x flonum] #:rest [xs flonum]) boolean)
(define-numeric-operation-semantics fl<= ([x flonum] #:rest [xs flonum]) boolean)
(define-numeric-operation-semantics fl> ([x flonum] #:rest [xs flonum]) boolean)
(define-numeric-operation-semantics fl>= ([x flonum] #:rest [xs flonum]) boolean)
(define-numeric-operation-semantics flmin ([x flonum] #:rest [xs flonum]) flonum)
(define-numeric-operation-semantics flmax ([x flonum] #:rest [xs flonum]) flonum)

(define-numeric-operation-semantics flround ([x flonum]) flonum)
(define-numeric-operation-semantics flfloor ([x flonum]) flonum)
(define-numeric-operation-semantics flceiling ([x flonum]) flonum)
(define-numeric-operation-semantics fltruncate ([x flonum]) flonum)
(define-numeric-operation-semantics flsingle ([x flonum]) flonum)
(define-numeric-operation-semantics fllog ([x flonum]) flonum)
(define-numeric-operation-semantics flexp ([x flonum]) flonum)
(define-numeric-operation-semantics flsqrt ([x flonum]) flonum)
(define-numeric-operation-semantics flsin ([x flonum]) flonum)
(define-numeric-operation-semantics flcos ([x flonum]) flonum)
(define-numeric-operation-semantics fltan ([x flonum]) flonum)
(define-numeric-operation-semantics flasin ([x flonum]) flonum)
(define-numeric-operation-semantics flacos ([x flonum]) flonum)
(define-numeric-operation-semantics flatan ([x flonum]) flonum)
(define-numeric-operation-semantics flexpt ([base flonum] [power flonum]) flonum)

(define-numeric-operation-semantics ->fl ([x exact-integer]) flonum)
(define-primitive-semantics fl->exact-integer
  [binding (core fl->exact-integer)]
  [signatures [([x flonum]) -> (values exact-integer)]]
  [lowering fl->exact-integer]
  [notes "Requires a finite integral flonum. The exact integer result may be a bignum."])
(define-primitive-semantics flbit-field
  [binding (core flbit-field)]
  [signatures [([x flonum] [start exact-nonnegative-integer] [end exact-nonnegative-integer])
               -> (values exact-nonnegative-integer)]]
  [lowering flbit-field]
  [notes "The selected bit range satisfies 0 <= start <= end <= 64. Its unsigned result may be a bignum."])

(define-primitive-semantics string->list
  [binding (core string->list)]
  [signatures [([s string]) -> (values list)]]
  [effects (read heap)]
  [allocation may]
  [lowering string->list])

(define-primitive-semantics list->string
  [binding (core list->string)]
  [signatures [([characters list]) -> (values string)]]
  [allocation may]
  [lowering list->string]
  [notes "The runtime checks that every element is a character."])

(define-primitive-semantics bytes->list
  [binding (core bytes->list)]
  [signatures [([b bytes]) -> (values list)]]
  [effects (read heap)]
  [allocation may]
  [lowering bytes->list])

(define-primitive-semantics list->bytes
  [binding (core list->bytes)]
  [signatures [([octets list]) -> (values bytes)]]
  [allocation may]
  [lowering list->bytes]
  [notes "The runtime checks that every element is a byte."])

(define-primitive-semantics bytes-append
  [binding (core bytes-append)]
  [signatures [(#:rest [parts bytes]) -> (values bytes)]]
  [effects (read heap)]
  [allocation may]
  [lowering bytes-append])

(define-primitive-semantics bytes-append*
  [binding (core bytes-append*)]
  [signatures [(#:rest [prefix bytes] #:last [tail list]) -> (values bytes)]]
  [effects (read heap)]
  [allocation may]
  [lowering bytes-append*]
  [notes "The final list supplies the remaining byte strings."])

(define-primitive-semantics string-append*
  [binding (core string-append*)]
  [signatures [(#:rest [prefix string] #:last [tail list]) -> (values string)]]
  [effects (read heap)]
  [allocation may]
  [lowering string-append*]
  [notes "The final list supplies the remaining strings."])

;; The runtime checks the optional replacement and verifies the bounds against the input.
(define-syntax-rule (define-text-range-conversion-semantics name source replacement result note)
  (define-primitive-semantics name
    [binding (core name)]
    [signatures [([input source]) -> (values result)]
                [([input source] [substitute (or false replacement)]) -> (values result)]
                [([input source] [substitute (or false replacement)] [start exact-nonnegative-integer])
                 -> (values result)]
                [([input source] [substitute (or false replacement)] [start exact-nonnegative-integer]
                  [end exact-nonnegative-integer]) -> (values result)]]
    [effects (read heap)]
    [allocation may]
    [lowering name]
    [notes "The replacement defaults to #f. Start and end default to 0 and the input length." note]))

(define-text-range-conversion-semantics string->bytes/utf-8 string byte mutable-bytes
  "Bounds count characters. UTF-8 represents every character, so a valid replacement byte is unused.")
(define-text-range-conversion-semantics string->bytes/locale string byte mutable-bytes
  "The WebRacket target uses UTF-8 for locale conversion.")
(define-text-range-conversion-semantics bytes->string/utf-8 bytes char mutable-string
  "Bounds count bytes. Invalid UTF-8 raises unless a replacement character is supplied.")
(define-text-range-conversion-semantics bytes->string/latin-1 bytes char mutable-string
  "Bounds count bytes. Every byte has a Latin-1 character, so a valid replacement character is unused.")

(define-primitive-semantics symbol->string
  [binding (core symbol->string)]
  [signatures [([s symbol]) -> (values string)]]
  [effects (read heap)]
  [allocation may]
  [lowering symbol->string])

(define-primitive-semantics string->uninterned-symbol
  [binding (core string->uninterned-symbol)]
  [signatures [([name string]) -> (values symbol)]]
  [effects (read heap)]
  [allocation may]
  [lowering string->uninterned-symbol]
  [notes "Each call creates a distinct symbol whose name is independent of later input mutation."])

(define-typed-unary-predicate-semantics symbol-interned? symbol)
(define-typed-unary-predicate-semantics symbol-unreadable? symbol)
(define-variadic-comparison-semantics symbol<? symbol)

(define-primitive-semantics gensym
  [binding (core gensym)]
  [signatures [() -> (values symbol)] [([prefix (or string symbol)]) -> (values symbol)]]
  [allocation may]
  [lowering gensym]
  [notes "The default prefix is g. Generated symbols retain distinct identity across calls."])

(define-primitive-semantics keyword->string
  [binding (core keyword->string)]
  [signatures [([k keyword]) -> (values string)]]
  [effects (read heap)]
  [allocation may]
  [lowering keyword->string])

(define-primitive-semantics string->keyword
  [binding (core string->keyword)]
  [signatures [([name string]) -> (values keyword)]]
  [allocation may]
  [lowering string->keyword]
  [notes "Keywords are interned by name. Later mutation of the input does not affect the name."])

(define-variadic-comparison-semantics keyword<? keyword)

;; Port signatures describe normal returns with conservative defaults for effects,
;; allocation, exceptions and termination. Ports can consult or change state.
(define-syntax-rule (define-port-semantics name signatures extra ...)
  (define-primitive-semantics name
    [binding (core name)]
    signatures
    [lowering name]
    extra ...))

(define-port-semantics port?              [signatures [([v any]) -> (values boolean)]])
(define-port-semantics input-port?        [signatures [([v any]) -> (values boolean)]])
(define-port-semantics output-port?       [signatures [([v any]) -> (values boolean)]])
(define-port-semantics string-port?       [signatures [([v any]) -> (values boolean)]])
(define-port-semantics port-closed?       [signatures [([p port]) -> (values boolean)]])
(define-port-semantics port-counts-lines? [signatures [([p port]) -> (values boolean)]])

(define-port-semantics byte-ready?
  [signatures [() -> (values boolean)]
              [([p input-port]) -> (values boolean)]]
  [notes "The omitted port is current-input-port. EOF is ready on open in-memory ports."])

(define-port-semantics char-ready?
  [signatures [() -> (values boolean)]
              [([p input-port]) -> (values boolean)]]
  [notes "The omitted port is current-input-port. EOF is ready on open in-memory ports."])

(define-port-semantics open-input-string
  [signatures [([s string]) -> (values input-port)]
              [([s string] [name any]) -> (values input-port)]])

(define-port-semantics open-input-bytes
  [signatures [([bs bytes]) -> (values input-port)]
              [([bs bytes] [name any]) -> (values input-port)]])

(define-port-semantics open-output-string
  [signatures [() -> (values output-string-port)]
              [([name any]) -> (values output-string-port)]])

(define-port-semantics open-output-bytes
  [signatures [() -> (values output-string-port)]
              [([name any]) -> (values output-string-port)]])

(define-port-semantics get-output-string
  [signatures [([p output-string-port]) -> (values string)]])

(define-port-semantics get-output-bytes
  [signatures
    [([p output-string-port]) -> (values mutable-bytes)]
    [([p output-string-port] [reset? any]) -> (values mutable-bytes)]
    [([p output-string-port] [reset? any] [start exact-nonnegative-integer]) -> (values mutable-bytes)]
    [([p output-string-port] [reset? any] [start exact-nonnegative-integer]
      [end (or exact-nonnegative-integer false)]) -> (values mutable-bytes)]]
  [notes "The result is a snapshot. Reset clears the port, and an omitted or false end uses its current length."])

(define-port-semantics close-input-port  [signatures [([p input-port]) -> (values void)]])
(define-port-semantics close-output-port [signatures [([p output-port]) -> (values void)]])

(define-port-semantics current-input-port
  [signatures [() -> (values input-port)] [([p input-port]) -> (values void)]]
  [notes "The getter reads the active parameterization. The setter updates it."])

(define-port-semantics current-error-port
  [signatures [() -> (values output-port)] [([p output-port]) -> (values void)]]
  [notes "The getter reads the active parameterization. The setter updates it."])

(define-port-semantics port-count-lines!
  [signatures [([p port]) -> (values void)]]
  [notes "WebRacket's in-memory ports already track line locations at creation."])

(define-port-semantics port-next-location
  [signatures [([p port]) -> (values (or exact-nonnegative-integer false)
                                   (or exact-nonnegative-integer false)
                                   (or exact-nonnegative-integer false))]]
  [notes "Returns the line, column and position as three values."])

(define-port-semantics read-byte
  [signatures [() -> (values (or byte eof false))]
              [([p input-port]) -> (values (or byte eof false))]])

(define-port-semantics read-char
  [signatures [() -> (values (or char eof false))]
              [([p input-port]) -> (values (or char eof false))]])

(define-port-semantics peek-byte
  [signatures [() -> (values (or byte eof false))]
              [([p input-port]) -> (values (or byte eof false))]
              [([p input-port] [skip exact-nonnegative-integer]) -> (values (or byte eof false))]])

(define-port-semantics peek-char
  [signatures [() -> (values (or char eof false))]
              [([p input-port]) -> (values (or char eof false))]
              [([p input-port] [skip exact-nonnegative-integer]) -> (values (or char eof false))]])

(define-port-semantics write-byte
  [signatures [([b byte]) -> (values (or void false))]
              [([b byte] [p output-port]) -> (values (or void false))]])

(define-port-semantics write-char
  [signatures [([ch char]) -> (values (or void false))]
              [([ch char] [p output-port]) -> (values (or void false))]])

(define-port-semantics read-bytes
  [signatures [([count exact-nonnegative-integer]) -> (values (or bytes eof false))]
              [([count exact-nonnegative-integer] [p any]) -> (values (or bytes eof false))]]
  [notes "Positive reads require an input port. A zero count returns the shared empty byte string."])

(define-port-semantics read-string
  [signatures [([count exact-nonnegative-integer]) -> (values (or string eof false))]
              [([count exact-nonnegative-integer] [p any]) -> (values (or string eof false))]]
  [notes "Positive reads require an input port. A zero count returns the shared empty string."])

;; The mutating readers and peeks share their optional destination range.
(define-syntax-rule (define-port-buffer-semantics name buffer-type (required ...) result)
  (define-port-semantics name
    [signatures
      [([buffer buffer-type] required ...) -> (values result)]
      [([buffer buffer-type] required ... [p input-port]) -> (values result)]
      [([buffer buffer-type] required ... [p input-port] [start exact-nonnegative-integer])
       -> (values result)]
      [([buffer buffer-type] required ... [p input-port]
        [start exact-nonnegative-integer] [end exact-nonnegative-integer]) -> (values result)]]))

(define-port-buffer-semantics read-bytes!        bytes  () (or exact-nonnegative-integer eof false))
(define-port-buffer-semantics read-string!       string () (or exact-nonnegative-integer eof false))
(define-port-buffer-semantics read-bytes-avail!  bytes  () (or exact-nonnegative-integer eof false))
(define-port-buffer-semantics read-bytes-avail!* bytes  () (or exact-nonnegative-integer eof false))

(define-port-semantics peek-bytes
  [signatures
    [([count exact-nonnegative-integer] [skip exact-nonnegative-integer]) -> (values (or bytes eof false))]
    [([count exact-nonnegative-integer] [skip exact-nonnegative-integer] [p input-port])
     -> (values (or bytes eof false))]])

(define-port-semantics peek-string
  [signatures
    [([count exact-nonnegative-integer] [skip exact-nonnegative-integer]) -> (values (or string eof false))]
    [([count exact-nonnegative-integer] [skip exact-nonnegative-integer] [p input-port])
     -> (values (or string eof false))]]
  [notes "Count is in characters. Skip is in bytes."])

(define-port-buffer-semantics peek-bytes!
  bytes ([skip exact-nonnegative-integer]) (or exact-nonnegative-integer eof false))
(define-port-buffer-semantics peek-string!
  string ([skip exact-nonnegative-integer]) (or exact-nonnegative-integer eof))

(define-syntax-rule (define-available-byte-peek-semantics name)
  (define-port-semantics name
    [signatures
      [([buffer bytes] [skip exact-nonnegative-integer]) -> (values (or exact-nonnegative-integer eof false))]
      [([buffer bytes] [skip exact-nonnegative-integer] [progress false])
       -> (values (or exact-nonnegative-integer eof false))]
      [([buffer bytes] [skip exact-nonnegative-integer] [progress false] [p input-port])
       -> (values (or exact-nonnegative-integer eof false))]
      [([buffer bytes] [skip exact-nonnegative-integer] [progress false] [p input-port]
        [start exact-nonnegative-integer]) -> (values (or exact-nonnegative-integer eof false))]
      [([buffer bytes] [skip exact-nonnegative-integer] [progress false] [p input-port]
        [start exact-nonnegative-integer] [end exact-nonnegative-integer])
       -> (values (or exact-nonnegative-integer eof false))]]
    [notes "The Wasm entry packs a rest list. The public arities are 2 through 6. Progress events are unsupported."]))

(define-available-byte-peek-semantics peek-bytes-avail!)
(define-available-byte-peek-semantics peek-bytes-avail!*)

(define-syntax-rule (define-line-read-semantics name type note)
  (define-port-semantics name
    [signatures
      [() -> (values (or type eof false))]
      [([p input-port]) -> (values (or type eof false))]
      [([p input-port] [mode (or (literal linefeed) (literal return) (literal return-linefeed)
                                 (literal any) (literal any-one))]) -> (values (or type eof false))]]
    [notes note]))

(define-line-read-semantics read-line string "The omitted mode is linefeed.")
(define-line-read-semantics read-bytes-line mutable-bytes
  "Reads raw bytes with no decoding. The omitted mode is linefeed.")

(define-syntax-rule (define-port-range-write-semantics name type result note)
  (define-port-semantics name
    [signatures
      [([data type]) -> (values result)]
      [([data type] [p output-port]) -> (values result)]
      [([data type] [p output-port] [start exact-nonnegative-integer]) -> (values result)]
      [([data type] [p output-port] [start exact-nonnegative-integer]
        [end exact-nonnegative-integer]) -> (values result)]]
    [notes note]))

(define-port-range-write-semantics write-bytes bytes any
  "The in-memory path returns a byte count. Custom writers deliver one checked value.")
(define-port-range-write-semantics write-string string (or exact-nonnegative-integer false)
  "Range and result counts refer to characters.")

(define-port-semantics newline
  [signatures [() -> (values (or void false))]
              [([p output-port]) -> (values (or void false))]])
(define-port-semantics flush-output
  [signatures [() -> (values void)] [([p output-port]) -> (values void)]])

(define-port-semantics progress-evt?
  [signatures [([v any]) -> (values boolean)] [([v any] [p any]) -> (values boolean)]]
  [notes "Reports the absence of progress events in the current runtime."])
(define-port-semantics port-provides-progress-evts?
  [signatures [([p input-port]) -> (values boolean)]])
(define-port-semantics port-writes-atomic?
  [signatures [([p output-port]) -> (values boolean)]])
(define-port-semantics port-writes-special?
  [signatures [([p output-port]) -> (values boolean)]])
(define-port-semantics file-stream-port? [signatures [([v any]) -> (values boolean)]])
(define-port-semantics terminal-port?    [signatures [([v any]) -> (values boolean)]])

;; Path signatures supply normal results and retain conservative behavior defaults.
(define-syntax-rule (define-path-semantics name signatures extra ...)
  (define-primitive-semantics name
    [binding (core name)]
    signatures
    [lowering name]
    extra ...))

(define-path-semantics path?                 [signatures [([v any]) -> (values boolean)]])
(define-path-semantics path-for-some-system? [signatures [([v any]) -> (values boolean)]])
(define-path-semantics path-string?          [signatures [([v any]) -> (values boolean)]])
(define-path-semantics path-element?         [signatures [([v any]) -> (values boolean)]])
(define-path-semantics absolute-path?
  [signatures [([p (or string path-for-some-system)]) -> (values boolean)]])
(define-path-semantics relative-path?
  [signatures [([p (or string path-for-some-system)]) -> (values boolean)]])
(define-path-semantics complete-path?
  [signatures [([p (or string path-for-some-system)]) -> (values boolean)]])
(define-path-semantics path-has-extension?
  [signatures [([p (or string path)] [extension (or string bytes)]) -> (values boolean)]])

(define-path-semantics string->path [signatures [([s string]) -> (values path)]])
(define-path-semantics bytes->path
  [signatures [([b bytes]) -> (values path)]
              [([b bytes] [convention (or (literal unix) (literal windows))]) -> (values path-for-some-system)]])
(define-path-semantics path->string [signatures [([p path]) -> (values mutable-string)]])
(define-path-semantics path->bytes
  [signatures [([p path-for-some-system]) -> (values mutable-bytes)]]
  [notes "The returned byte string is a mutable snapshot."])
(define-path-semantics string->path-element
  [signatures [([s string]) -> (values path-element)]
              [([s string] [false-on-non-element any]) -> (values (or path-element false))]])
(define-path-semantics bytes->path-element
  [signatures [([b bytes]) -> (values path-element)]
              [([b bytes] [convention (or (literal unix) (literal windows))]) -> (values path-element)]
              [([b bytes] [convention (or (literal unix) (literal windows))] [false-on-non-element any])
               -> (values (or path-element false))]])
(define-path-semantics path-element->string [signatures [([p path-element]) -> (values mutable-string)]])
(define-path-semantics path-element->bytes  [signatures [([p path-element]) -> (values mutable-bytes)]])
(define-path-semantics path-convention-type
  [signatures [([p path-for-some-system]) -> (values (or (literal unix) (literal windows)))]])

(define-path-semantics build-path
  [signatures [([first (or string path-for-some-system (literal same) (literal up))]
                #:rest [parts (or string path-for-some-system (literal same) (literal up))])
               -> (values path-for-some-system)]])
(define-path-semantics build-path/convention-type
  [signatures [([convention (or (literal unix) (literal windows))]
                [first (or string path-for-some-system (literal same) (literal up))]
                #:rest [parts (or string path-for-some-system (literal same) (literal up))])
               -> (values path-for-some-system)]])
(define-path-semantics split-path
  [signatures [([p (or string path-for-some-system)])
               -> (values (or path-for-some-system (literal relative) false)
                          (or path-for-some-system (literal same) (literal up)) boolean)]])
(define-path-semantics explode-path
  [signatures [([p (or string path-for-some-system)]) -> (values list)]])
(define-path-semantics path->directory-path
  [signatures [([p (or string path-for-some-system)]) -> (values path-for-some-system)]])
(define-path-semantics cleanse-path
  [signatures [([p (or string path-for-some-system)]) -> (values path-for-some-system)]])
(define-path-semantics path-only
  [signatures [([p (or string path-for-some-system)]) -> (values (or path-for-some-system false))]])

(define-path-semantics path-replace-extension
  [signatures [([p (or string path-for-some-system)] [extension (or string bytes)]) -> (values path-for-some-system)]])
(define-path-semantics path-add-extension
  [signatures [([p (or string path-for-some-system)] [extension (or string bytes)]) -> (values path-for-some-system)]
              [([p (or string path-for-some-system)] [extension (or string bytes)] [separator (or string bytes)])
               -> (values path-for-some-system)]])
(define-path-semantics path-get-extension
  [signatures [([p (or string path-for-some-system)]) -> (values (or bytes false))]])
(define-path-semantics path-replace-suffix
  [signatures [([p (or string path-for-some-system)] [suffix (or string bytes)]) -> (values path-for-some-system)]])
(define-path-semantics path-add-suffix
  [signatures [([p (or string path-for-some-system)] [suffix (or string bytes)]) -> (values path-for-some-system)]])

;; Treelist signatures describe positional calls in WebRacket. Callback and
;; allocation behavior remains conservative, including for empty treelists.
(define-syntax-rule (define-treelist-semantics name signatures)
  (define-primitive-semantics name
    [binding (core name)]
    signatures
    [lowering name]))

(define-typed-unary-predicate-semantics treelist? any [fold (portable host-treelist?)])
(define-treelist-semantics treelist      [signatures [(#:rest [elements any]) -> (values treelist)]])
(define-treelist-semantics make-treelist
  [signatures [([size exact-nonnegative-integer]) -> (values treelist)]
              [([size exact-nonnegative-integer] [fill any]) -> (values treelist)]])
(define-treelist-semantics treelist-empty? [signatures [([tl treelist]) -> (values boolean)]])
(define-treelist-semantics treelist-length [signatures [([tl treelist]) -> (values exact-nonnegative-integer)]])
(define-treelist-semantics treelist-ref
  [signatures [([tl treelist] [index exact-nonnegative-integer]) -> (values any)]])
(define-treelist-semantics treelist-first [signatures [([tl treelist]) -> (values any)]])
(define-treelist-semantics treelist-last  [signatures [([tl treelist]) -> (values any)]])
(define-treelist-semantics treelist-add   [signatures [([tl treelist] [element any]) -> (values treelist)]])
(define-treelist-semantics treelist-set
  [signatures [([tl treelist] [index exact-nonnegative-integer] [element any]) -> (values treelist)]])
(define-treelist-semantics treelist-take
  [signatures [([tl treelist] [count exact-nonnegative-integer]) -> (values treelist)]])
(define-treelist-semantics treelist-drop
  [signatures [([tl treelist] [count exact-nonnegative-integer]) -> (values treelist)]])
(define-treelist-semantics treelist-split-at
  [signatures [([tl treelist] [index exact-nonnegative-integer]) -> (values treelist treelist)]])
(define-treelist-semantics treelist-append [signatures [(#:rest [parts treelist]) -> (values treelist)]])
(define-treelist-semantics treelist-cons   [signatures [([element any] [tl treelist]) -> (values treelist)]])
(define-treelist-semantics treelist-insert
  [signatures [([tl treelist] [index exact-nonnegative-integer] [element any]) -> (values treelist)]])
(define-treelist-semantics treelist-delete
  [signatures [([tl treelist] [index exact-nonnegative-integer]) -> (values treelist)]])
(define-treelist-semantics treelist-take-right
  [signatures [([tl treelist] [count exact-nonnegative-integer]) -> (values treelist)]])
(define-treelist-semantics treelist-drop-right
  [signatures [([tl treelist] [count exact-nonnegative-integer]) -> (values treelist)]])
(define-treelist-semantics treelist-sublist
  [signatures [([tl treelist] [start exact-nonnegative-integer] [end exact-nonnegative-integer])
               -> (values treelist)]])
(define-treelist-semantics treelist-reverse  [signatures [([tl treelist]) -> (values treelist)]])
(define-treelist-semantics treelist-rest     [signatures [([tl treelist]) -> (values treelist)]])
(define-treelist-semantics treelist-append*  [signatures [([parts treelist]) -> (values treelist)]])
(define-treelist-semantics treelist-flatten  [signatures [([v any]) -> (values treelist)]])
(define-treelist-semantics vector->treelist [signatures [([v vector]) -> (values treelist)]])
(define-treelist-semantics treelist->vector [signatures [([tl treelist]) -> (values mutable-vector)]])
(define-treelist-semantics list->treelist   [signatures [([xs list]) -> (values treelist)]])
(define-treelist-semantics treelist->list   [signatures [([tl treelist]) -> (values list)]])

(define-treelist-semantics treelist-sort
  [signatures [([tl treelist] [less-than? procedure]) -> (values treelist)]])
(define-treelist-semantics treelist-map
  [signatures [([tl treelist] [proc procedure]) -> (values treelist)]])
(define-treelist-semantics treelist-for-each
  [signatures [([tl treelist] [proc procedure]) -> (values void)]])
(define-treelist-semantics treelist-filter
  [signatures [([keep? procedure] [tl treelist]) -> (values treelist)]])
(define-treelist-semantics treelist-find
  [signatures [([tl treelist] [match? procedure]) -> (values any)]])
(define-treelist-semantics treelist-member?
  [signatures [([tl treelist] [element any]) -> (values boolean)]
              [([tl treelist] [element any] [equal? procedure]) -> (values boolean)]])
(define-treelist-semantics treelist-index-of
  [signatures [([tl treelist] [element any]) -> (values (or exact-nonnegative-integer false))]
              [([tl treelist] [element any] [equal? procedure]) -> (values (or exact-nonnegative-integer false))]])

;; Vector signatures describe normal returns with conservative behavior defaults.
(define-syntax-rule (define-vector-operation-semantics name signatures)
  (define-primitive-semantics name
    [binding (core name)]
    signatures
    [lowering name]))

(define-vector-operation-semantics vector*-length [signatures [([v vector]) -> (values exact-nonnegative-integer)]])
(define-vector-operation-semantics vector*-ref
  [signatures [([v vector] [index exact-nonnegative-integer]) -> (values any)]])
(define-vector-operation-semantics vector*-set!
  [signatures [([v mutable-vector] [index exact-nonnegative-integer] [value any]) -> (values void)]])
(define-vector-operation-semantics vector->list [signatures [([v vector]) -> (values list)]])
(define-vector-operation-semantics list->vector [signatures [([xs list]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector->values
  [signatures [([v vector]) -> (values #:rest any)]
              [([v vector] [start exact-nonnegative-integer]) -> (values #:rest any)]
              [([v vector] [start exact-nonnegative-integer] [end exact-nonnegative-integer]) -> (values #:rest any)]])
(define-vector-operation-semantics vector-append [signatures [(#:rest [parts vector]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-extend
  [signatures [([v vector] [size exact-nonnegative-integer]) -> (values mutable-vector)]
              [([v vector] [size exact-nonnegative-integer] [fill any]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-set/copy
  [signatures [([v vector] [index exact-nonnegative-integer] [value any]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-take
  [signatures [([v vector] [count exact-nonnegative-integer]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-take-right
  [signatures [([v vector] [count exact-nonnegative-integer]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-drop
  [signatures [([v vector] [count exact-nonnegative-integer]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-drop-right
  [signatures [([v vector] [count exact-nonnegative-integer]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-split-at
  [signatures [([v vector] [count exact-nonnegative-integer]) -> (values mutable-vector mutable-vector)]])
(define-vector-operation-semantics vector-split-at-right
  [signatures [([v vector] [count exact-nonnegative-integer]) -> (values mutable-vector mutable-vector)]])
(define-vector-operation-semantics vector-memq
  [signatures [([needle any] [v vector]) -> (values (or exact-nonnegative-integer false))]])
(define-vector-operation-semantics vector-memv
  [signatures [([needle any] [v vector]) -> (values (or exact-nonnegative-integer false))]])

(define-vector-operation-semantics build-vector
  [signatures [([size exact-nonnegative-integer] [proc procedure]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-map
  [signatures [([proc procedure] [first vector] #:rest [others vector]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-map!
  [signatures [([proc procedure] [first mutable-vector] #:rest [others vector]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-count
  [signatures [([proc procedure] [first vector] #:rest [others vector]) -> (values exact-nonnegative-integer)]])
(define-vector-operation-semantics vector-argmin
  [signatures [([proc procedure] [v vector]) -> (values any)]])
(define-vector-operation-semantics vector-argmax
  [signatures [([proc procedure] [v vector]) -> (values any)]])
(define-vector-operation-semantics vector-filter
  [signatures [([proc procedure] [v vector]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-filter-not
  [signatures [([proc procedure] [v vector]) -> (values mutable-vector)]])
(define-vector-operation-semantics vector-member
  [signatures [([needle any] [v vector]) -> (values (or exact-nonnegative-integer false))]
              [([needle any] [v vector] [equal? procedure]) -> (values (or exact-nonnegative-integer false))]])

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
    [1 $Prim1 alt-reverse boxed fasl->s-exp raise-unbound-variable-reference unboxed]
    [2 $Prim2 initialize-boxed! namespace-variable-value-simple set-boxed!
     string-drop string-drop-right string-take string-take-right string-trim-left string-trim-right]
    [(1 2) $Prim2 s-exp->fasl]
    [(2 3) $Prim23 inclusive-range]))

(define primitive-direct-only-arity-names
  (append-map cddr primitive-direct-only-arity-groups))

;; primitive-legacy-abi-arity-groups : (listof (list* datum? (or/c symbol? #f) (listof symbol?)))
;;   Preserve positional arities whose Wasm entry points have a dispatch gap.
;; The second field is the observed helper type, or #f when no type is declared.
(define primitive-legacy-abi-arity-groups
  '([1 #f module-path-index-split]
    [3 #f unsafe-struct-set!]
    [4 #f check-range-generic]
    [(0 1) $Prim1 make-inspector]
    [(1 2) $Prim02 struct->list struct->vector]
    [(1 2) $Prim2 namespace-undefine-variable!]
    [(1 2) $Prim>=1 fx-/wraparound unsafe-fx-/wraparound]
    [(1 2 3 4) $Prim4 floating-point-bytes->real]
    [(1 2 3 4 5) $Prim25 recompile-linklet]
    [(2 3) $Prim>=2 instance-variable-value]
    [(2 3 4 5) #f namespace-set-variable-value!]
    [(3 4) $Prim>=3 instance-set-variable-value!]
    [(4 5 6 7 8 9 10) $Prim>=4 make-input-port]
    [(4 5 6 7 8 9 10 11) $Prim>=4 make-output-port]
    [(at-least 0) $Prim>=1 unsafe-fxand unsafe-fxior unsafe-fxxor]
    [(at-least 1) #f unsafe-flmax unsafe-flmin]
    [(at-least 1) $Prim2 unsafe-fl/ unsafe-fx< unsafe-fx<= unsafe-fx= unsafe-fx> unsafe-fx>=]
    [(at-least 5) $Prim>=3 chaperone-hash]))

(define primitive-legacy-abi-arity-names
  (append-map cddr primitive-legacy-abi-arity-groups))

;; positional-signatures : datum? -> (listof list?)
;;   Describe positional call shapes while leaving result and effect facts unknown.
(define (positional-signatures arity)
  (define shapes
    (match arity
      [(or (? exact-nonnegative-integer?) (list 'at-least _)) (list arity)]
      [_ arity]))
  (for/list ([shape (in-list shapes)])
    (define-values (minimum tail)
      (match shape
        [(? exact-nonnegative-integer? n) (values n '())]
        [(list 'at-least (? exact-nonnegative-integer? n)) (values n '(#:rest (rest any)))]))
    (define arguments
      (for/list ([i (in-range minimum)])
        (list (string->symbol (format "arg~a" i)) 'any)))
    (list (append arguments tail) '-> 'unknown)))

(define reviewed-primitive-behavior-table
  (build-primitive-semantics-table
   (for*/list ([group (in-list reviewed-primitive-behavior-clauses)]
               [name (in-list (car group))])
     (define clauses (cdr group))
     (define lowering
       (if (and (memq name primitive-positional-predicate-pilot-names)
                (not (assq 'lowering clauses)))
           `([lowering ,name])
           '()))
     (parse-primitive-semantics name `([binding (core ,name)] ,@lowering ,@clauses)))))

(define reviewed-primitive-behavior-names
  (sort (map cadr (hash-keys reviewed-primitive-behavior-table)) symbol<?))

;; This catalog is the original arity-only cohort. A reviewed declaration must
;; retain the audited positional call shape.
(define primitive-arity-only-entries
  (append*
   (for/list ([group (in-list (append primitive-arity-only-groups
                                     primitive-direct-only-arity-groups
                                     primitive-legacy-abi-arity-groups))])
     (match-define (list* arity _ names) group)
     (define expected-arity
       (match arity
         [`(at-least ,minimum) (arity-at-least minimum)]
         [_ arity]))
     (for/list ([name (in-list names)])
       (define entry (primitive-semantics-ref reviewed-primitive-behavior-table `(core ,name)))
       (cond
         [entry
          (unless (equal? (primitive-semantics-arity entry) expected-arity)
            (error 'primitive-semantics "review changes the catalog arity for ~a" name))
          entry]
         [else
          (parse-primitive-semantics name
            `([binding (core ,name)] [signatures ,@(positional-signatures arity)]))])))))

(define primitive-arity-only-names (map primitive-semantics-name primitive-arity-only-entries))

(define typed-primitive-semantics-entries
  (list not:semantics fixnum?:semantics vector-ref:semantics make-vector:semantics
        box:semantics values:semantics call-with-values:semantics current-output-port:semantics
        box-immutable:semantics vector:semantics
        vector-immutable:semantics vector->immutable-vector:semantics
        string:semantics make-string:semantics string-copy:semantics string->immutable-string:semantics
        string-append-immutable:semantics symbol->immutable-string:semantics keyword->immutable-string:semantics
        bytes:semantics make-bytes:semantics bytes->immutable-bytes:semantics
        char-upcase:semantics char-downcase:semantics char-foldcase:semantics char-titlecase:semantics
        integer->char:semantics char->integer:semantics string-ref:semantics string-append:semantics string->symbol:semantics
        boolean?:semantics char?:semantics null?:semantics void?:semantics eof-object?:semantics
        pair?:semantics string?:semantics bytes?:semantics symbol?:semantics keyword?:semantics
        vector?:semantics box?:semantics
        number?:semantics real?:semantics rational?:semantics integer?:semantics exact-integer?:semantics
        +:semantics -:semantics *:semantics /:semantics add1:semantics sub1:semantics abs:semantics
        bitwise-and:semantics bitwise-ior:semantics bitwise-xor:semantics
        cons:semantics list:semantics list*:semantics
        car:semantics cdr:semantics caar:semantics cdar:semantics cadr:semantics caddr:semantics
        cddr:semantics cadddr:semantics cdddr:semantics list-ref:semantics list-tail:semantics
        caaar:semantics caadr:semantics cadar:semantics cdaar:semantics cdadr:semantics cddar:semantics
        caaaar:semantics caaadr:semantics caadar:semantics caaddr:semantics cadaar:semantics
        cadadr:semantics caddar:semantics cdaaar:semantics cdaadr:semantics cdadar:semantics
        cdaddr:semantics cddaar:semantics cddadr:semantics cdddar:semantics cddddr:semantics
        append:semantics member:semantics memq:semantics memv:semantics
        assoc:semantics assq:semantics assv:semantics remove:semantics remq:semantics remv:semantics
        boolean=?:semantics char=?:semantics string=?:semantics symbol=?:semantics
        bytes=?:semantics string-ci=?:semantics
        char<?:semantics char<=?:semantics char>?:semantics char>=?:semantics
        char-ci=?:semantics char-ci<?:semantics char-ci<=?:semantics char-ci>?:semantics char-ci>=?:semantics
        string<?:semantics string<=?:semantics string>?:semantics string>=?:semantics
        bytes<?:semantics bytes>?:semantics
        =:semantics <:semantics <=:semantics >:semantics >=:semantics zero?:semantics
        unbox:semantics set-box!:semantics
        vector-length:semantics vector-empty?:semantics vector-set!:semantics vector-fill!:semantics
        vector-copy:semantics vector-copy!:semantics string-length:semantics string-set!:semantics
        string-fill!:semantics substring:semantics string-copy!:semantics bytes-length:semantics
        bytes-ref:semantics bytes-set!:semantics bytes-fill!:semantics bytes-copy:semantics
        bytes-copy!:semantics subbytes:semantics
        immutable?:semantics mutable-box?:semantics immutable-box?:semantics
        mutable-vector?:semantics immutable-vector?:semantics mutable-string?:semantics immutable-string?:semantics
        mutable-bytes?:semantics immutable-bytes?:semantics mutable-hash?:semantics immutable-hash?:semantics
        hash?:semantics hash-eq?:semantics hash-eqv?:semantics hash-equal?:semantics hash-equal-always?:semantics
        hash:semantics hasheq:semantics hasheqv:semantics hashalw:semantics
        make-hash:semantics make-hasheq:semantics make-hasheqv:semantics make-hashalw:semantics
        make-immutable-hash:semantics make-immutable-hasheq:semantics
        make-immutable-hasheqv:semantics make-immutable-hashalw:semantics
        hash-count:semantics hash-copy:semantics hash-empty?:semantics hash-has-key?:semantics
        hash-set:semantics hash-set!:semantics hash-remove:semantics hash-remove!:semantics
        hash-clear:semantics hash-clear!:semantics hash-ref:semantics hash-ref-key:semantics
        eq?:semantics eqv?:semantics equal?:semantics equal-always?:semantics
        eq-hash-code:semantics eqv-hash-code:semantics equal-hash-code:semantics equal-always-hash-code:semantics
        hash-iterate-first:semantics hash-iterate-next:semantics hash-iterate-key:semantics hash-iterate-value:semantics
        hash-iterate-pair:semantics hash-iterate-key+value:semantics
        hash->list:semantics hash-keys:semantics hash-values:semantics hash-keys-subset?:semantics
        hash-ref!:semantics hash-update:semantics hash-update!:semantics
        hash-for-each:semantics hash-map:semantics hash-filter:semantics hash-filter-keys:semantics hash-filter-values:semantics
        exn:semantics make-exn:semantics exn?:semantics
        exn:fail:semantics make-exn:fail:semantics exn:fail?:semantics
        exn:fail:contract:semantics make-exn:fail:contract:semantics exn:fail:contract?:semantics
        exn:fail:contract:arity:semantics make-exn:fail:contract:arity:semantics exn:fail:contract:arity?:semantics
        exn:fail:contract:continuation:semantics make-exn:fail:contract:continuation:semantics
        exn:fail:contract:continuation?:semantics
        exn:fail:contract:divide-by-zero:semantics make-exn:fail:contract:divide-by-zero:semantics
        exn:fail:contract:divide-by-zero?:semantics
        exn:fail:contract:non-fixnum-result:semantics make-exn:fail:contract:non-fixnum-result:semantics
        exn:fail:contract:non-fixnum-result?:semantics
        exn:fail:contract:variable:semantics make-exn:fail:contract:variable:semantics
        exn:fail:contract:variable?:semantics exn:fail:contract:variable-id:semantics
        exn-message:semantics exn-continuation-marks:semantics
        exn:fail:read:semantics make-exn:fail:read:semantics exn:fail:read?:semantics
        exn:fail:read:eof:semantics make-exn:fail:read:eof:semantics exn:fail:read:eof?:semantics
        exn:fail:read:non-char:semantics make-exn:fail:read:non-char:semantics
        exn:fail:read:non-char?:semantics exn:fail:read-srclocs:semantics
        exn:fail:out-of-memory:semantics make-exn:fail:out-of-memory:semantics exn:fail:out-of-memory?:semantics
        exn:fail:unsupported:semantics make-exn:fail:unsupported:semantics exn:fail:unsupported?:semantics
        exn:fail:user:semantics make-exn:fail:user:semantics exn:fail:user?:semantics
        exn:fail:filesystem:semantics make-exn:fail:filesystem:semantics exn:fail:filesystem?:semantics
        exn:fail:filesystem:exists:semantics make-exn:fail:filesystem:exists:semantics
        exn:fail:filesystem:exists?:semantics
        exn:fail:filesystem:version:semantics make-exn:fail:filesystem:version:semantics
        exn:fail:filesystem:version?:semantics
        exn:fail:filesystem:errno:semantics make-exn:fail:filesystem:errno:semantics
        exn:fail:filesystem:errno?:semantics
        exn:fail:filesystem:missing-module:semantics make-exn:fail:filesystem:missing-module:semantics
        exn:fail:filesystem:missing-module?:semantics
        exn:fail:network:semantics make-exn:fail:network:semantics exn:fail:network?:semantics
        exn:fail:network:errno:semantics make-exn:fail:network:errno:semantics exn:fail:network:errno?:semantics
        exn:fail:filesystem:errno-errno:semantics exn:fail:filesystem:missing-module-path:semantics
        exn:fail:network:errno-errno:semantics
        exn:fail:syntax:semantics make-exn:fail:syntax:semantics exn:fail:syntax?:semantics
        exn:fail:syntax:missing-module:semantics make-exn:fail:syntax:missing-module:semantics
        exn:fail:syntax:missing-module?:semantics
        exn:fail:syntax:unbound:semantics make-exn:fail:syntax:unbound:semantics
        exn:fail:syntax:unbound?:semantics
        exn:fail:syntax-exprs:semantics exn:fail:syntax:missing-module-path:semantics
        srcloc:semantics make-srcloc:semantics srcloc?:semantics srcloc-source:semantics srcloc-line:semantics
        srcloc-column:semantics srcloc-position:semantics srcloc-span:semantics srcloc->string:semantics
        syntax?:semantics identifier?:semantics datum->syntax:semantics syntax-e:semantics
        syntax->datum:semantics syntax->list:semantics
        syntax-source:semantics syntax-line:semantics syntax-column:semantics syntax-position:semantics
        syntax-span:semantics syntax-srcloc:semantics syntax-srclocs:semantics exn:srclocs?:semantics
        exn:srclocs-accessor:semantics
        make-prefab-struct:semantics prefab-key?:semantics prefab-struct-key:semantics
        prefab-struct-type-key+field-count:semantics
        make-struct-type:semantics make-struct-field-accessor:semantics make-struct-field-mutator:semantics
        struct-type?:semantics struct-type-authentic?:semantics procedure-struct-type?:semantics
        struct-constructor-procedure?:semantics struct-predicate-procedure?:semantics
        struct-accessor-procedure?:semantics struct-mutator-procedure?:semantics
        make-struct-type-property:semantics struct-type-property?:semantics
        struct-type-property-accessor-procedure?:semantics struct-type-property-predicate-procedure?:semantics
        arity-at-least:semantics make-arity-at-least:semantics arity-at-least?:semantics arity-at-least-value:semantics
        procedure?:semantics procedure-arity?:semantics primitive?:semantics primitive-closure?:semantics
        procedure-arity:semantics procedure-arity-mask:semantics procedure-arity-includes?:semantics
        procedure-reduce-arity:semantics procedure-reduce-arity-mask:semantics
        apply:semantics compose:semantics compose1:semantics procedure-rename:semantics
        procedure-realm:semantics procedure-specialize:semantics identity:semantics
        date:semantics make-date:semantics date*:semantics make-date*:semantics date?:semantics date*?:semantics
        date-second:semantics date-minute:semantics date-hour:semantics date-day:semantics date-month:semantics date-year:semantics
        date-week-day:semantics date-year-day:semantics date-dst?:semantics date-time-zone-offset:semantics
        date*-nanosecond:semantics date*-time-zone-name:semantics
        current-seconds:semantics current-inexact-milliseconds:semantics current-milliseconds:semantics
        current-process-milliseconds:semantics current-gc-milliseconds:semantics seconds->date:semantics current-date:semantics
        print-pair-curly-braces:semantics print-mpair-curly-braces:semantics print-unreadable:semantics
        print-graph:semantics print-struct:semantics print-box:semantics
        print-vector-length:semantics print-hash-table:semantics print-boolean-long-form:semantics
        print-reader-abbreviations:semantics print-as-expression:semantics read-square-bracket-as-paren:semantics
        read-curly-brace-as-paren:semantics read-square-bracket-with-tag:semantics read-curly-brace-with-tag:semantics
        read-accept-reader:semantics read-accept-lang:semantics read-accept-compiled:semantics
        read-accept-box:semantics read-accept-bar-quote:semantics read-accept-graph:semantics
        read-syntax-accept-graph:semantics read-accept-dot:semantics read-accept-infix-dot:semantics
        read-accept-quasiquote:semantics read-cdot:semantics read-single-flonum:semantics
        read-decimal-as-inexact:semantics read-case-sensitive:semantics error-print-source-location:semantics
        load-on-demand-enabled:semantics use-user-specific-search-paths:semantics
        char-alphabetic?:semantics char-lower-case?:semantics char-upper-case?:semantics
        char-title-case?:semantics char-numeric?:semantics char-symbolic?:semantics
        char-punctuation?:semantics char-graphic?:semantics char-whitespace?:semantics
        char-blank?:semantics char-iso-control?:semantics char-extended-pictographic?:semantics
        char-general-category:semantics char-grapheme-break-property:semantics char-utf-8-length:semantics
        string-grapheme-span:semantics string-utf-8-length:semantics bytes-utf-8-length:semantics
        char-grapheme-step:semantics
        complex?:semantics flonum?:semantics double-flonum?:semantics single-flonum?:semantics
        single-flonum-available?:semantics fixnum-for-every-system?:semantics fxzero?:semantics byte?:semantics
        exact-nonnegative-integer?:semantics exact-positive-integer?:semantics
        positive-integer?:semantics negative-integer?:semantics nonpositive-integer?:semantics
        nonnegative-integer?:semantics natural?:semantics
        positive?:semantics negative?:semantics even?:semantics odd?:semantics
        quotient:semantics remainder:semantics modulo:semantics quotient/remainder:semantics
        gcd:semantics lcm:semantics integer-sqrt:semantics integer-sqrt/remainder:semantics
        round:semantics floor:semantics ceiling:semantics truncate:semantics
        exact-round:semantics exact-floor:semantics exact-ceiling:semantics exact-truncate:semantics
        numerator:semantics denominator:semantics
        bitwise-not:semantics bitwise-bit-set?:semantics bitwise-first-bit-set:semantics
        bitwise-bit-field:semantics arithmetic-shift:semantics integer-length:semantics
        exact?:semantics inexact?:semantics inexact-real?:semantics nan?:semantics infinite?:semantics
        exact->inexact:semantics inexact->exact:semantics real->double-flonum:semantics rationalize:semantics
        make-rectangular:semantics make-polar:semantics real-part:semantics imag-part:semantics
        magnitude:semantics angle:semantics conjugate:semantics
        sqrt:semantics expt:semantics exp:semantics log:semantics
        sin:semantics cos:semantics tan:semantics asin:semantics acos:semantics atan:semantics
        fx+:semantics fx-:semantics fx*:semantics fxabs:semantics
        fxquotient:semantics fxremainder:semantics fxmodulo:semantics
        fx=:semantics fx<:semantics fx<=:semantics fx>:semantics fx>=:semantics fxmin:semantics fxmax:semantics
        fxand:semantics fxior:semantics fxxor:semantics fxnot:semantics fxlshift:semantics fxrshift:semantics
        fx->fl:semantics fl->fx:semantics most-positive-fixnum:semantics most-negative-fixnum:semantics
        fl+:semantics fl-:semantics fl*:semantics fl/:semantics flabs:semantics
        fl=:semantics fl<:semantics fl<=:semantics fl>:semantics fl>=:semantics flmin:semantics flmax:semantics
        flround:semantics flfloor:semantics flceiling:semantics fltruncate:semantics flsingle:semantics
        fllog:semantics flexp:semantics flsqrt:semantics
        flsin:semantics flcos:semantics fltan:semantics flasin:semantics flacos:semantics flatan:semantics
        flexpt:semantics ->fl:semantics fl->exact-integer:semantics flbit-field:semantics
        string->list:semantics list->string:semantics bytes->list:semantics list->bytes:semantics
        bytes-append:semantics bytes-append*:semantics string-append*:semantics
        string->bytes/utf-8:semantics string->bytes/locale:semantics
        bytes->string/utf-8:semantics bytes->string/latin-1:semantics
        symbol->string:semantics string->uninterned-symbol:semantics
        symbol-interned?:semantics symbol-unreadable?:semantics symbol<?:semantics gensym:semantics
        keyword->string:semantics string->keyword:semantics keyword<?:semantics
        port?:semantics input-port?:semantics output-port?:semantics string-port?:semantics
        port-closed?:semantics port-counts-lines?:semantics byte-ready?:semantics char-ready?:semantics
        open-input-string:semantics open-input-bytes:semantics open-output-string:semantics open-output-bytes:semantics
        get-output-string:semantics get-output-bytes:semantics close-input-port:semantics close-output-port:semantics
        current-input-port:semantics current-error-port:semantics port-count-lines!:semantics port-next-location:semantics
        read-byte:semantics read-char:semantics peek-byte:semantics peek-char:semantics
        write-byte:semantics write-char:semantics
        read-bytes:semantics read-string:semantics read-bytes!:semantics read-string!:semantics
        read-bytes-avail!:semantics read-bytes-avail!*:semantics
        peek-bytes:semantics peek-string:semantics peek-bytes!:semantics peek-string!:semantics
        peek-bytes-avail!:semantics peek-bytes-avail!*:semantics
        read-line:semantics read-bytes-line:semantics write-bytes:semantics write-string:semantics
        newline:semantics flush-output:semantics progress-evt?:semantics
        port-provides-progress-evts?:semantics port-writes-atomic?:semantics port-writes-special?:semantics
        file-stream-port?:semantics terminal-port?:semantics
        path?:semantics path-for-some-system?:semantics path-string?:semantics path-element?:semantics
        absolute-path?:semantics relative-path?:semantics complete-path?:semantics path-has-extension?:semantics
        string->path:semantics bytes->path:semantics path->string:semantics path->bytes:semantics
        string->path-element:semantics bytes->path-element:semantics
        path-element->string:semantics path-element->bytes:semantics path-convention-type:semantics
        build-path:semantics build-path/convention-type:semantics split-path:semantics explode-path:semantics
        path->directory-path:semantics cleanse-path:semantics path-only:semantics
        path-replace-extension:semantics path-add-extension:semantics path-get-extension:semantics
        path-replace-suffix:semantics path-add-suffix:semantics
        treelist?:semantics treelist:semantics make-treelist:semantics
        treelist-empty?:semantics treelist-length:semantics treelist-ref:semantics
        treelist-first:semantics treelist-last:semantics treelist-add:semantics treelist-set:semantics
        treelist-take:semantics treelist-drop:semantics treelist-split-at:semantics treelist-append:semantics
        treelist-cons:semantics treelist-insert:semantics treelist-delete:semantics
        treelist-take-right:semantics treelist-drop-right:semantics treelist-sublist:semantics
        treelist-reverse:semantics treelist-rest:semantics treelist-append*:semantics treelist-flatten:semantics
        vector->treelist:semantics treelist->vector:semantics list->treelist:semantics treelist->list:semantics
        treelist-sort:semantics treelist-map:semantics treelist-for-each:semantics treelist-filter:semantics
        treelist-find:semantics treelist-member?:semantics treelist-index-of:semantics
        vector*-length:semantics vector*-ref:semantics vector*-set!:semantics
        vector->list:semantics list->vector:semantics vector->values:semantics
        vector-append:semantics vector-extend:semantics vector-set/copy:semantics
        vector-take:semantics vector-take-right:semantics vector-drop:semantics vector-drop-right:semantics
        vector-split-at:semantics vector-split-at-right:semantics vector-memq:semantics vector-memv:semantics
        build-vector:semantics vector-map:semantics vector-map!:semantics vector-count:semantics
        vector-argmin:semantics vector-argmax:semantics vector-filter:semantics vector-filter-not:semantics
        print-syntax-width:semantics error-print-width:semantics current-print:semantics
        current-read-interaction:semantics current-readtable:semantics error-value->string-handler:semantics
        error-syntax->string-handler:semantics error-syntax->name-handler:semantics
        error-module-path->string-handler:semantics
        current-namespace:semantics current-compile-realm:semantics current-compile-target-machine:semantics
        current-directory:semantics current-directory-for-user:semantics
        current-load-relative-directory:semantics current-environment-variables:semantics
        current-pseudo-random-generator:semantics
        current-logger:semantics current-thread-group:semantics current-custodian:semantics
        current-security-guard:semantics
        current-parameterization:semantics parameter?:semantics parameterization?:semantics
        call-with-parameterization:semantics
        make-pseudo-random-generator:semantics pseudo-random-generator?:semantics
        random:semantics random-seed:semantics flrandom:semantics
        make-thread-group:semantics thread-group?:semantics
        make-thread-cell:semantics thread-cell?:semantics thread-cell-ref:semantics thread-cell-set!:semantics
        make-custodian:semantics custodian?:semantics custodian-shutdown-all:semantics custodian-shut-down?:semantics
        make-custodian-box:semantics custodian-box?:semantics custodian-box-value:semantics
        make-security-guard:semantics security-guard?:semantics
        make-logger:semantics logger?:semantics logger-name:semantics log-level?:semantics log-max-level:semantics
        log-message:semantics make-log-receiver:semantics log-receiver?:semantics
        make-channel:semantics channel?:semantics channel-put-evt?:semantics channel-put:semantics
        channel-get:semantics channel-try-get:semantics channel-put-evt:semantics
        make-semaphore:semantics semaphore?:semantics semaphore-peek-evt?:semantics semaphore-post:semantics
        semaphore-try-wait?:semantics call-with-semaphore:semantics semaphore-peek-evt:semantics
        evt?:semantics handle-evt?:semantics handle-evt:semantics sync:semantics sync/timeout:semantics
        make-will-executor:semantics will-executor?:semantics will-register:semantics
        will-try-execute:semantics will-execute:semantics
        vector-member:semantics))
(define primitive-semantics-entries
  (append typed-primitive-semantics-entries primitive-arity-only-entries))
(define primitive-semantics-table (build-primitive-semantics-table primitive-semantics-entries))
