#lang racket/base

(require racket/match)

(provide text-arities text-arity-checks text-primitives text-boolean-primitives
         text-single-refinements text-arguments text-imports text-repro-cases text-cases-for
         text-wasm-observation)

(define text-arities
  `((string->list . 1) (list->string . 1) (bytes->list . 1) (list->bytes . 1)
    (bytes-append . ,(arity-at-least 0))
    (bytes-append* . ,(arity-at-least 1)) (string-append* . ,(arity-at-least 1))
    (string->bytes/utf-8 . (1 2 3 4)) (string->bytes/locale . (1 2 3 4))
    (bytes->string/utf-8 . (1 2 3 4)) (bytes->string/latin-1 . (1 2 3 4))
    (symbol->string . 1) (string->uninterned-symbol . 1)
    (symbol-interned? . 1) (symbol-unreadable? . 1) (symbol<? . ,(arity-at-least 1))
    (gensym . (0 1)) (keyword->string . 1) (string->keyword . 1)
    (keyword<? . ,(arity-at-least 1))))

(define text-primitives (map car text-arities))
(define text-boolean-primitives '(symbol-interned? symbol-unreadable? symbol<? keyword<?))
(define text-single-refinements '(bytes-append* string-append* string->bytes/locale string->uninterned-symbol))

(define text-arity-checks
  (for/list ([entry (in-list text-arities)])
    (define arity (cdr entry))
    (for/list ([count '(0 1 2 3 6)])
      (cond [(arity-at-least? arity) (>= count (arity-at-least-value arity))]
            [(list? arity) (and (memv count arity) #t)]
            [else (= count arity)]))))

;; text-arguments : symbol? -> (listof list?)
;;   Sample each text and identifier operation independently of its metadata.
(define (text-arguments name)
  (case name
    [(string->list) '(("") ("λa") ((string #\a)) (#f))]
    [(list->string) '(('()) ('(#\a #\λ)) ('(#\a . 3)) ('(#\a 3)) (#f))]
    [(bytes->list) '((#"") (#"\0\377") ((bytes 3)) (#f))]
    [(list->bytes) '(('()) ('(0 255)) ('(1 . 2)) ('(1 256)) ('(1 -1)) ('(1 2.0)) (#f))]
    [(bytes-append) '(() (#"a") (#"a" #"" #"\377") (#"a" #f))]
    [(bytes-append*)
     '(('()) ((list #"a" #"b")) (#"a" (list #"b" #"c"))
       (#"a" (cons #"b" #"c")) (#"a" (list 42)) (#"a" #f))]
    [(string-append*)
     '(('()) ((list "a" "β")) ("a" (list "β" "λ"))
       ("a" (cons "β" "λ")) ("a" (list 42)) ("a" #f))]
    [(string->bytes/utf-8)
     '(("") ("AéλZ") ("AéλZ" #f 1) ("AéλZ" 63 1 3) ("a" #t) ("a" 256) ("a" #f #f)
       ("a" #f 0 #f) ("a" #f 1 0) (#f))]
    [(string->bytes/locale)
     '(("") ("abcd") ("abcd" #f 1) ("abcd" 63 1 3) ("a" #t) ("a" 256) ("a" #f #f)
       ("a" #f 0 #f) ("a" #f 1 0) (#f))]
    [(bytes->string/utf-8)
     '((#"") (#"A\303\251Z") (#"A\303\251Z" #f 1) (#"A\303\251Z" #f 1 3)
       (#"\377") (#"\377" #\?) (#"a" 1) (#"a" #f 1 0) (#"a" #f #f) (#f))]
    [(bytes->string/latin-1)
     '((#"") (#"A\377Z") (#"A\377Z" #f 1) (#"A\377Z" #\? 1 2)
       (#"a" 1) (#"a" #f 1 0) (#"a" #f #f) (#f))]
    [(symbol->string symbol-interned? symbol-unreadable?)
     '(('a) ((string->uninterned-symbol "a")) ((string->unreadable-symbol "a")) (#f))]
    [(string->uninterned-symbol string->keyword) '(("") ("λ") ((string-copy "abc")) (#f))]
    [(symbol<?) '(('a) ('a 'z) ('a 'b 'z) ('z 'a 'b) ('z 'a #f) ('a #f) (#f))]
    [(keyword<?) '(('#:a) ('#:a '#:z) ('#:a '#:b '#:z) ('#:z '#:a '#:b)
                   ('#:z '#:a #f) ('#:a #f) (#f))]
    [(keyword->string) '(('#:a) ('#:λ) ((string->keyword "")) (#f))]
    [(gensym) '(() ("prefix") ('prefix) (#f))]
    [else (error 'text-arguments "missing sample inputs for ~s" name)]))

(define text-repro-cases
  '((utf8-first-class-defaults (bytes->list (runtime-apply string->bytes/utf-8 (list "é")))
      (returned (195 169)))
    (utf8-first-class-slice (bytes->list (runtime-apply string->bytes/utf-8 (list "AéλZ" #f 1 3)))
      (returned (195 169 206 187)))
    (locale-first-class-defaults (bytes->list (runtime-apply string->bytes/locale (list "ab")))
      (returned (97 98)))
    (utf8-invalid-replacement (string->bytes/utf-8 "a" #t) contract)
    (utf8-false-start (string->bytes/utf-8 "a" #f #f) contract)
    (utf8-false-end (string->bytes/utf-8 "a" #f 0 #f) contract)
    (utf8-encoder-mutable
     (let ([output (string->bytes/utf-8 "ab")]) (bytes-set! output 0 90) (bytes->list output))
     (returned (90 98)))
    (utf8-decoder-mutable
     (let ([output (bytes->string/utf-8 #"ab")])
       (string-set! output 0 #\Z)
       (map char->integer (string->list output)))
     (returned (90 98)))
    (latin1-decoder-mutable
     (let ([output (bytes->string/latin-1 #"ab")])
       (string-set! output 0 #\Z)
       (map char->integer (string->list output)))
     (returned (90 98)))
    (symbol-late-contract (symbol<? 'z 'a #f) contract)
    (symbol-late-contract-first-class (runtime-apply symbol<? (list 'z 'a #f)) contract)
    (keyword-late-contract (keyword<? '#:z '#:a #f) contract)
    (keyword-late-contract-first-class (runtime-apply keyword<? (list '#:z '#:a #f)) contract)
    (uninterned-symbol-name-snapshot
     (let ([name (string-copy "stable-symbol-name")])
       (define identifier (string->uninterned-symbol name))
       (string-set! name 0 #\Z)
       (define saved (symbol->string identifier))
       (list (char->integer (string-ref saved 0)) (string=? saved "stable-symbol-name")))
     (returned (115 #t)))
    (keyword-name-snapshot
     (let ([name (string-copy "stable-keyword-name")])
       (define identifier (string->keyword name))
       (string-set! name 0 #\Z)
       (define saved (keyword->string identifier))
       (list (char->integer (string-ref saved 0)) (string=? saved "stable-keyword-name")))
     (returned (115 #t)))))

(define text-contexts
  '((string-list-round-trip (string=? (list->string (string->list "aλ")) "aλ") (returned #t))
    (bytes-list-round-trip (bytes=? (list->bytes (bytes->list #"\0\377")) #"\0\377") (returned #t))
    (string-list-bad-tail (list->string (cons #\a #f)) contract)
    (bytes-list-bad-element (list->bytes (list 0 256)) contract)
    (bytes-nullary (bytes-length (bytes-append)) (returned 0))
    (bytes-append-forms (list (bytes->list (bytes-append #"a" #"b"))
                              (bytes->list (bytes-append* #"c" (list #"d" #"e"))))
     (returned ((97 98) (99 100 101))))
    (byte-append-forwarded (bytes->list (let ([b (bytes-append* #"a" (list #"b"))]) b)) (returned (97 98)))
    (string-append-forwarded (string=? (let ([s (string-append* "a" (list "β"))]) s) "aβ") (returned #t))
    (locale-forwarded (bytes->list (let ([b (string->bytes/locale "abc" #f 1 2)]) b)) (returned (98)))
    (uninterned-forwarded
     (string=? (symbol->string (let ([s (string->uninterned-symbol "uninterned")]) s)) "uninterned")
     (returned #t))
    (utf8-slice (bytes->list (string->bytes/utf-8 "AéλZ" 63 1 3)) (returned (195 169 206 187)))
    (utf8-decoding-contract (bytes->string/utf-8 #"\377") contract)
    (utf8-decoding-replacement (char->integer (string-ref (bytes->string/utf-8 #"\377" #\?) 0))
     (returned 63))
    (latin1-decoding-slice (char->integer (string-ref (bytes->string/latin-1 #"A\377Z" #\? 1 2) 0))
     (returned 255))
    (keyword-table-identity
     (let ([name (string-copy "stable-keyword-key")])
       (define identifier (string->keyword name))
       (string-set! name 0 #\Z)
       (list (eq? identifier (string->keyword "stable-keyword-key"))
             (eq? identifier (string->keyword name))))
     (returned (#t #f)))
    (symbol-interned-result
     (boolean=? (symbol-interned? 'interned) #t) (returned #t))
    (symbol-unreadable-result
     (boolean=? (symbol-unreadable? (string->unreadable-symbol "probe")) #t) (returned #t))
    (symbol-order-result (boolean=? (symbol<? 'z 'a 'b) #f) (returned #t))
    (keyword-order-result (boolean=? (keyword<? '#:a '#:b '#:c) #t) (returned #t))
    (symbol-order-operand-count (boolean=? (symbol<? (values 'a 'b)) #t) arity)
    (symbol-order-after-effects
     (let ([events '()])
       (define (track label value) (set! events (cons label events)) value)
       (define result
         (with-handlers ([exn:fail:contract? (lambda (_) 'contract)])
           (symbol<? (track 'first 'z) (track 'second 'a) (track 'third #f))))
       (list result (reverse events)))
     (returned (contract (first second third))))
    (gensym-freshness
     (let ([a (gensym "prefix")] [b (gensym 'prefix)])
       (list (eq? a b) (symbol-interned? a) (symbol-unreadable? b)
             (string=? (substring (symbol->string a) 0 6) "prefix")))
     (returned (#f #f #f #t)))
    (symbol-order-shadow
     (let ([symbol<? (lambda (a b) 'truthy)]) (boolean=? (symbol<? 'a 'b) #t))
     contract)
    (symbol-creation-shadow
     (let ([string->uninterned-symbol (lambda (s) (values s s))])
       (let ([v (string->uninterned-symbol "a")]) v))
     arity)))

(define text-imports
  '((require (only-in racket/base [string->bytes/utf-8 renamed-encode]
                      [keyword<? renamed-keyword<?] [string->uninterned-symbol renamed-uninterned])
             (only-in racket/string string-append*)
             (only-in racket/bytes bytes-append*))))

;; text-cases-for : boolean? -> list?
;;   Add renamed imports in module builds and retain the runtime reproductions.
(define (text-cases-for module?)
  (append
   text-repro-cases
   text-contexts
   (if module?
       '((renamed-encoder (bytes->list (runtime-apply renamed-encode (list "é"))) (returned (195 169)))
         (renamed-keyword<? (renamed-keyword<? '#:z '#:a #f) contract)
         (renamed-uninterned (string=? (symbol->string (renamed-uninterned "renamed")) "renamed") (returned #t)))
       '())))

;; text-wasm-observation : datum? -> datum?
;;   Model the target's shared empty concatenations in the native reference observations.
(define (text-wasm-observation observation)
  (match observation
    [(list 'observation id name style before after port? events
           (list 'returned (list (list '(any bytes mutable-bytes) '(bytes))) identities))
     #:when (or (and (eq? name 'bytes-append) (null? before))
                (and (eq? name 'bytes-append*) (equal? before '(((any list) null)))))
     (list 'observation id name style before after port? events
           (list 'returned '(((any bytes immutable-bytes) (bytes))) identities))]
    [(list 'observation id 'string-append* style '(((any list) null)) after port? events
           (list 'returned (list (list '(any string mutable-string) '(string))) identities))
     (list 'observation id 'string-append* style '(((any list) null)) after port? events
           (list 'returned '(((any string immutable-string) (string))) identities))]
    [_ observation]))
