#lang racket

;; Test-only generation and interpretation. The compiler does not import this
;; module. Observers classify runtime values independently of the metadata, and
;; native Racket supplies a second oracle for the finite, resource-bounded probes.
(require (only-in racket/treelist list->treelist)
         "../../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "typed-count-cases.rkt" typed-count-primitives)
         (only-in "primitive-arithmetic-cases.rkt" arithmetic-primitives)
         (only-in "primitive-pair-list-cases.rkt" pair-list-primitives)
         (only-in "primitive-list-call-cases.rkt" list-call-primitives)
         (only-in "primitive-comparison-call-cases.rkt"
                  comparison-primitives ordered-comparison-primitives ordered-comparison-arguments)
         (only-in "primitive-collection-cases.rkt" collection-primitives)
         (only-in "primitive-pair-selector-cases.rkt" pair-selector-primitives pair-selector-arguments)
         (only-in "primitive-mutability-predicate-cases.rkt"
                  mutability-predicate-primitives mutability-predicate-arguments)
         (only-in "primitive-hash-cases.rkt" hash-operation-primitives hash-operation-arguments)
         (only-in "primitive-unicode-cases.rkt" unicode-primitives unicode-arguments)
         (only-in "primitive-numeric-predicate-cases.rkt"
                  numeric-predicate-primitives numeric-predicate-arguments numeric-predicate-available?)
         (only-in "primitive-numeric-operation-cases.rkt"
                  numeric-operation-primitives numeric-operation-arguments)
         (only-in "primitive-elementary-math-cases.rkt"
                  elementary-math-primitives elementary-math-arguments)
         (only-in "primitive-fixnum-cases.rkt" fixnum-primitives fixnum-arguments)
         (only-in "primitive-flonum-cases.rkt" flonum-primitives flonum-arguments)
         (only-in "primitive-text-cases.rkt" text-primitives text-arguments)
         (only-in "primitive-port-cases.rkt" port-primitives port-arguments)
         (only-in "primitive-bulk-port-cases.rkt" bulk-port-primitives bulk-port-arguments)
         (only-in "primitive-path-cases.rkt" path-primitives path-arguments)
         (only-in "primitive-treelist-cases.rkt" treelist-primitives treelist-arguments)
         (only-in "primitive-vector-operation-cases.rkt" vector-operation-primitives vector-operation-arguments)
         (only-in "primitive-hash-traversal-cases.rkt" hash-traversal-primitives hash-traversal-arguments)
         (only-in "primitive-exception-cases.rkt" exception-primitives exception-arguments)
         (only-in "primitive-source-location-cases.rkt" source-location-primitives source-location-arguments)
         (only-in "primitive-structure-cases.rkt" structure-primitives structure-arguments)
         (only-in "primitive-procedure-cases.rkt" procedure-primitives procedure-arguments)
         (only-in "primitive-date-time-cases.rkt" date-time-primitives date-time-arguments)
         (only-in "primitive-boolean-parameter-cases.rkt"
                  boolean-parameter-primitives boolean-parameter-arguments boolean-parameter-core-names)
         (only-in "primitive-dynamic-parameter-cases.rkt"
                  dynamic-parameter-primitives dynamic-parameter-names dynamic-parameter-core-names dynamic-parameter-operation-names
                  dynamic-parameter-arguments
                  dynamic-parameter-scope-value)
         (only-in "primitive-runtime-resource-cases.rkt"
                  runtime-resource-names runtime-resource-arguments)
         (only-in "primitive-synchronization-cases.rkt"
                  synchronization-names synchronization-arguments)
         "unary-predicate-cases.rkt"
         "vector-ref-single-result-cases.rkt")

(provide (struct-out semantic-probe) (struct-out semantic-failure)
         make-semantic-probes observation-definitions probe-expression
         witness-expression bootstrap-binding-expression module-binding-expression arity-expression
         single-result-cases
         validate-semantic-observations descriptor-has-type? descriptor-value)

(struct semantic-probe (id name style arguments) #:transparent)
(struct semantic-failure (name case property detail) #:transparent)

;; These inputs are independent of declarations being validated. Large vector
;; requests are deliberately beyond representable allocation sizes: never try to
;; allocate a near-limit vector just to test its length requirement.
(define scalar-inputs
  '(#f #t 0 1 -1 -536870913 -536870912 536870911 536870912
       18446744073709551616 0.0 -0.0 1.5 +nan.0 +inf.0
       (quote token) (quote ()) #\a "text" #"ab" (void)
       (vector 11 22) (box 7) (lambda () 8) (open-output-string)))

;; argument-lists : symbol? -> (listof list?)
;;   Supply valid, wrong-type, and boundary inputs independently of metadata.
(define (argument-lists name)
  (case name
    [(not fixnum? box box-immutable) (map list scalar-inputs)]
    [(values vector) (append (map list scalar-inputs) '(() (1 2) (#f (box 7) (vector 11)) (1 2 3 4 5 6)))]
    [(vector-ref)
     (for*/list ([v '((vector) (vector 11 22) (quote #(11 22)) #f (quote (11 22)))]
                 [i '(-1 0 1 2 #f 0.0 18446744073709551616)]) (list v i))]
    [(make-vector)
     (append* (for/list ([n '(-1 0 1 3 #f 1.0 18446744073709551616)])
                (list (list n) (list n '(box 7)) (list n #f))))]
    [(vector-immutable)
     '(() (#f) ((box 7) (quote ())) (1 2 3 4 5 6))]
    [(vector->immutable-vector)
     '(((vector)) ((vector 1 2)) ((quote #(7 8))) (#f))]
    [(string)
     '(() (#\nul) (#\a #\λ) (#\a #\b #\c #\d #\e #\f) (#\a #f))]
    [(make-string)
     '((0) (2) (2 #\λ) (0 #f) (-1) (#f) (1.0) (18446744073709551616))]
    [(string-copy string->immutable-string)
     '(("") ("abc") ((string #\λ)) (#f))]
    [(string-append)
     '(() ("λ") ((string #\a) "β" "") ("a" "b" "c" "d" "e" "f") ("ok" #f))]
    [(string-append-immutable)
     '(() ("λ") ((string)) ((string #\a) "β" "") ("a" "b" "c" "d" "e" "f") ("ok" #f))]
    [(string-ref)
     '(("λβ" 0) ((string #\λ #\β) 1) ("" 0) ("λ" -1) ("λ" 1)
       ("λ" 0.0) ("λ" #f) ("λ" 18446744073709551616) (#f 0))]
    [(integer->char)
     '((0) (65) (#xD7FF) (#xE000) (#x10FFFF) (-1) (#xD800) (#xDFFF) (#x110000)
       (65.0) (18446744073709551616) (#f))]
    [(char->integer) '((#\nul) (#\λ) (#\U00010400) (65) (#f))]
    [(char-upcase char-downcase char-foldcase char-titlecase)
     '((#\a) (#\A) (#\λ) (#\Λ) (#\nul) (65) (#f))]
    [(string->symbol) '(("typed") ((string #\λ)) (#f) (42))]
    [(symbol->immutable-string)
     '(((quote λ)) ((string->uninterned-symbol "probe")) (#f))]
    [(keyword->immutable-string)
     '(((quote #:κ)) ((quote #:plain)) (#f))]
    [(bytes)
     '(() (0) (0 255) (1 2 3 4 5 6) (0 256) (-1) (1.0))]
    [(make-bytes)
     '((0) (2) (2 255) (0 256) (-1) (#f) (1.0) (18446744073709551616))]
    [(bytes->immutable-bytes)
     '((#"") (#"abc") ((bytes 0 255)) (#f))]
    [(unbox) '(((box #f)) ((box-immutable 42)) (#f))]
    [(set-box!) '(((box 0) #f) ((box-immutable 1) 2) (#f 2))]
    [(unbox*) '(((box 7)) ((box-immutable 'saved)) (#f))]
    [(set-box*!) '(((box 'before) 'after) ((box-immutable 7) 8) (#f 8))]
    [(mcons) '((7 8) (#f '()))]
    [(mpair? mcar mcdr) '(((mcons 7 8)) ((cons 7 8)) (#f))]
    [(set-mcar! set-mcdr!) '(((mcons 7 8) 'changed) ((cons 7 8) 'changed) (#f 'changed))]
    [(make-placeholder) '((7) (#f))]
    [(placeholder? placeholder-get) '(((make-placeholder 7)) (#f))]
    [(placeholder-set!) '(((make-placeholder 7) 8) (#f 8))]
    [(void) '(() (7) (1 2 3))]
    [(raise)
     '(((exn:fail "review" (current-continuation-marks)))
       ((exn:fail "review" (current-continuation-marks)) #f))]
    [(box-cas!) '(((box 'before) 'before 'after) ((box 1) 2 3) ((box-immutable 1) 1 2))]
    [(flvector) '(() (1.5) (1.0 -0.0) (#f))]
    [(make-flvector) '((0) (2) (2 3.5) (-1) (#f) (1 #f))]
    [(flvector-length) '(((flvector)) ((flvector 1.0 2.0)) (#f))]
    [(flvector-ref) '(((flvector 1.0 2.0) 1) ((flvector) 0) ((flvector 1.0) -1) (#f 0))]
    [(flvector-set!) '(((flvector 1.0 2.0) 1 4.5) ((flvector) 0 7.0) ((flvector 1.0) 0 #f) (#f 0 7.0))]
    [(vector-length vector-empty?) '(((vector)) ((vector 1 2)) ('#(1)) (#f))]
    [(vector-set!)
     '(((vector 3 4) 1 #f) ('#(1) 0 7) ((vector) 0 7) ((vector 1) -1 7) (#f 0 7))]
    [(vector-fill!) '(((vector 1 2) #f) ((vector) 3) ('#(1) 7) (#f 7))]
    [(vector-copy)
     '(('#(1 2 3)) ('#(1 2 3) 1) ('#(1 2 3) 1 2) ('#(1 2 3) 3 3)
       ('#(1 2 3) 2 1) ('#(1) 0 2) (#f))]
    [(vector-copy!)
     '(((vector 0 0) 0 '#(1 2)) ((vector 0) 0 '#(1 2) 1)
       ((vector 0) 0 '#(1 2) 0 1) ('#(0) 0 '#(1)) ((vector 0) 0 '#(1 2)))]
    [(string-length) '(("") ("λ🙂") ((string #\a)) (#f))]
    [(string-set!)
     '(((string #\a #\b) 1 #\λ) ("a" 0 #\x) ((string) 0 #\x)
       ((string #\a) 0.0 #\x) ((string #\a) 0 120))]
    [(string-fill!) '(((string #\a #\b) #\λ) ((string) #\nul) ("a" #\x) ((string) #f) (#f #\x))]
    [(substring) '(("λ🙂b" 1) ("λ🙂b" 0 1) ("λ🙂b" 3 3) ("a" -1) ("a" 0 2) (#f 0))]
    [(string-copy!)
     '(((string #\0 #\0) 0 "λ🙂") ((string #\0) 0 "ab" 1)
       ((string #\0) 0 "ab" 0 1) ("0" 0 "a") ((string #\0) 0 "ab"))]
    [(bytes-length) '((#"") (#"ab") ((bytes 0 255)) (#f))]
    [(bytes-ref)
     '((#"ab" 0) ((bytes 0 255) 1) (#"" 0) (#"a" -1)
       (#"a" 0.0) (#"a" 18446744073709551616) (#f 0))]
    [(bytes-set!)
     '(((bytes 0 0) 1 255) (#"a" 0 0) ((bytes) 0 0)
       ((bytes 0) 0 256) ((bytes 0) 0 -1) (#f 0 1))]
    [(bytes-fill!) '(((bytes 1 2) 255) ((bytes) 0) (#"a" 0) ((bytes) 256) (#f 1))]
    [(bytes-copy) '((#"") (#"ab") ((bytes 0 255)) (#f))]
    [(bytes-copy!)
     '(((bytes 0 0) 0 #"ab") ((bytes 0) 0 #"ab" 1)
       ((bytes 0) 0 #"ab" 0 1) (#"0" 0 #"a") ((bytes 0) 0 #"ab"))]
    [(subbytes) '((#"abc" 1) (#"abc" 1 2) (#"abc" 3 3) (#"a" -1) (#"a" 0 2) (#f 0))]
    [(+ - *)
     '(() (7) (1/3 2/3) (536870911 2) (2+3i 5-2i) (+nan.0 2)
       (1 2 3 4 5 6) (2 #f))]
    [(/)
     '((7) (5 2) (120 2 3 5) (536870912 2) (5 0) (1.0 -0.0) (2 #f))]
    [(add1 sub1)
     '((536870911) (-536870912) (18446744073709551616) (1/3) (0.0) (2+3i) (+inf.0) (#f))]
    [(abs)
     '((-536870912) (-18446744073709551616) (-5/2) (-0.0) (-inf.0) (2+3i) (#f))]
    [(bitwise-and bitwise-ior bitwise-xor)
     '(() (7) (7 3) (18446744073709551616 -1) (1 2 3 4 5 6)
       (2.0) (#f 7) (7 #f))]
    [(cons) '((7 '()) (1 2) (#f (list #t)) (0 1))]
    [(list) '(() (7) (1 2 3) (1 2 3 4 5 6))]
    [(list*) '((7) ((list 7 9)) (1 7) (1 2 (list 3 4)) (1 2 3 4 5 6))]
    [(car cdr) '(((quote (1 . 2))) ((quote (1 2))) ((quote ())) (#f))]
    [(caar cdar) '(((quote ((1 . 2) . 3))) ((quote ((1 2) 3))) ((quote (1 2))) (#f))]
    [(cadr caddr cddr cadddr cdddr)
     '(((quote (1 2 3 4 . 5))) ((quote (1 2 3 4 5))) ((quote (1 . 2))) ((quote ())) (#f))]
    [(list-ref list-tail)
     '(((quote (1 2 3)) 0) ((quote (1 2 3)) 2) ((quote (1 2 3)) 3)
       ((quote (1 . 7)) 0) ((quote (1 . 7)) 1) ((quote ()) 0) (#f 0)
       ((quote (1 2)) -1) ((quote (1 2)) 1.0))]
    [(append) '(() (7) ((list 7 9)) ((list 7) (list 9))
                 ((list 7) (box 9)) ((list 7) (list 9) (list 11)) (#f '()))]
    [(member remove)
     '((7 '()) (7 '(8 7 9)) (7 '(8 9)) (7 #f)
       (7 '(8 7 9) (lambda (needle element) (= needle element)))
       (7 '() #f) (7 '() (lambda (x) #t)))]
    [(memq memv remq remv)
     '((7 '()) (7 '(8 7 9)) (7 '(8 9)) (7 #f))]
    [(assoc)
     '((7 '()) (7 '((8 . a) (7 . b))) (7 '((8 . a))) (7 '(bad))
       (7 '((8 . a) (7 . b)) (lambda (needle key) (= needle key)))
       (7 '() #f) (7 '() (lambda (x) #t)))]
    [(assq assv)
     '((7 '()) (7 '((8 . a) (7 . b))) (7 '((8 . a))) (7 '(bad)))]
    [(boolean=?) '((#t #t) (#f #f) (#t #f) (#f 7))]
    [(symbol=?) '(( 'same 'same) ('left 'right) ('value 7))]
    [(char=?) '((#\λ) (#\λ #\λ) (#\a #\a #\a) (#\a #\b) (#\a #\b #f) (#f))]
    [(string=?) '(("") ("λ" "λ") ("a" "a" "a") ("a" "b") ("a" "b" #f) (#f))]
    [(string-ci=?) '(("") ("λ" "Λ") ("a" "A" "a") ("a" "b") ("a" "b" #f) (#f))]
    [(bytes=?) '((#"") (#"a" #"a") (#"a" #"a" #"a") (#"a" #"b") (#"a" #"b" #f) (#f))]
    [(=) '((7) (1+2i) (1+2i 1+2i) (1+2i 1+3i) (-0.0 0) (+nan.0 +nan.0)
           (9007199254740993 9007199254740992.0) (1 2 'bad) (#f))]
    [(< <= > >=)
     '((7) (1.0 -0.0) (1/10 0.1) (+nan.0 1) (9007199254740993 9007199254740992.0)
       (1 2 3) (3 2 1) (2 1 'bad) (2 1 1+2i) (1+2i) (#f))]
    [(zero?) '((0) (1) (0.0) (-0.0) (1/3) (0.0+0.0i) (1+2i) (+nan.0) (+inf.0) (#f))]
    [(call-with-values)
     '(((lambda () (values)) list)
       ((lambda () 7) list)
       ((lambda () (values 3 4)) list)
       ((lambda () (values 3 4)) (lambda (x y) (values y x)))
       ((lambda () (set! probe-events (cons (quote producer) probe-events)) (values 3 4))
        (lambda (x y) (set! probe-events (cons (quote consumer) probe-events)) (+ x y)))
       ((lambda () (raise-argument-error (quote producer) "probe value" #f)) list)
       (#f list) ((lambda () 7) #f) ((lambda (x) x) list)
       ((lambda () (values 1 2)) (lambda (x) x)))]
    [(current-output-port) '(() ((open-output-string)) (#f) (7) ("port") ((open-input-string "")))]
    [else
     (cond
       [(memq name ordered-comparison-primitives) (ordered-comparison-arguments name)]
       [(memq name pair-selector-primitives) (pair-selector-arguments name)]
       [(memq name mutability-predicate-primitives) (mutability-predicate-arguments name)]
       [(memq name hash-operation-primitives) (hash-operation-arguments name)]
       [(memq name unicode-primitives) (unicode-arguments name)]
       [(memq name numeric-predicate-primitives) (numeric-predicate-arguments name)]
       [(memq name numeric-operation-primitives) (numeric-operation-arguments name)]
       [(memq name elementary-math-primitives) (elementary-math-arguments name)]
       [(memq name fixnum-primitives) (fixnum-arguments name)]
       [(memq name flonum-primitives) (flonum-arguments name)]
       [(memq name text-primitives) (text-arguments name)]
       [(memq name port-primitives) (port-arguments name)]
       [(memq name bulk-port-primitives) (bulk-port-arguments name)]
       [(memq name path-primitives) (path-arguments name)]
       [(memq name treelist-primitives) (treelist-arguments name)]
       [(memq name vector-operation-primitives) (vector-operation-arguments name)]
       [(memq name hash-traversal-primitives) (hash-traversal-arguments name)]
       [(memq name exception-primitives) (exception-arguments name)]
       [(memq name source-location-primitives) (source-location-arguments name)]
       [(memq name structure-primitives) (structure-arguments name)]
       [(memq name procedure-primitives) (procedure-arguments name)]
       [(memq name date-time-primitives) (date-time-arguments name)]
       [(memq name boolean-parameter-primitives) boolean-parameter-arguments]
       [(memq name dynamic-parameter-primitives) (dynamic-parameter-arguments name)]
       [(memq name runtime-resource-names) (runtime-resource-arguments name)]
       [(memq name synchronization-names) (synchronization-arguments name)]
       [else
        (define example (assq name unary-predicate-examples))
        (unless example (error 'argument-lists "no independent input pool for ~s" name))
        (define extra
          (if (memq name '(number? real? rational? integer? exact-integer?))
              '(0 536870912 1/2 -0.0 +nan.0 +inf.0 2+3i)
              '(#f 0 (quote ()))))
        (map list (append (cdr example) extra))])]))

;; accepts-count? : procedure-arity? exact-nonnegative-integer? -> boolean?
;;   Interpret an arity for probe generation, independently of the schema helpers.
(define (accepts-count? arity n)
  (cond [(arity-at-least? arity) (<= (arity-at-least-value arity) n)]
        [(list? arity) (ormap (lambda (a) (accepts-count? a n)) arity)]
        [else (= arity n)]))

;; make-semantic-probes : (listof primitive-semantics?) -> (listof semantic-probe?)
;;   Enumerate calls for every entry, adding rejected arities from its signatures.
(define (make-semantic-probes entries)
  (append*
   (for/list ([entry (in-list entries)])
     (define name (primitive-semantics-name entry))
     (define arity (primitive-semantics-arity entry))
     (define inputs
       (remove-duplicates
        (append (argument-lists name)
                (for/list ([n '(0 1 2 3 6)] #:unless (accepts-count? arity n)) (make-list n 0)))))
     (append*
      (for/list ([args (in-list inputs)] [i (in-naturals)])
        ;; Invalid direct arities can be rejected during lowering; exercise
        ;; runtime rejection through a procedure argument instead. Valid arities
        ;; (including wrong types/bounds) take both direct and first-class paths.
        (for/list ([style (if (accepts-count? arity (length args)) '(direct indirect) '(indirect))])
          (semantic-probe (string->symbol (format "~a-~a-~a" name i style)) name style args)))))))

;; The generated observer knows no metadata types/signatures. Its fixed type
;; predicates and state snapshots are the evidence checked by the host validator.
(define observation-definitions
  '((define probe-events '())
    (define (describe value)
      (define tags
        (append '(any)
                (if (boolean? value) '(boolean) '())
                (if (eq? value #f) '(false) '())
                (if (number? value) '(number) '())
                (if (real? value) '(real) '())
                (if (exact-integer? value) '(exact-integer) '())
                (if (and (exact-integer? value) (>= value 0)) '(exact-nonnegative-integer) '())
                (if (and (exact-integer? value) (<= 0 value 255)) '(byte) '())
                (if (target-fixnum-under-test value) '(fixnum) '())
                (if (flonum? value) '(flonum) '())
                (if (pair? value) '(pair) '())
                (if (mpair? value) '(mpair) '())
                (if (list? value) '(list) '())
                (if (vector? value) '(vector) '())
                (if (and (vector? value) (not (immutable? value))) '(mutable-vector) '())
                (if (and (vector? value) (immutable? value)) '(immutable-vector) '())
                (if (flvector? value) '(flvector) '())
                (if (box? value) '(box) '())
                (if (and (box? value) (not (immutable? value))) '(mutable-box) '())
                (if (and (box? value) (immutable? value)) '(immutable-box) '())
                (if (placeholder? value) '(placeholder) '())
                (if (procedure? value) '(procedure) '())
                (if (void? value) '(void) '())
                (if (eof-object? value) '(eof) '())
                (if (exn? value) '(exn) '())
                (if (continuation-mark-set? value) '(continuation-mark-set) '())
                (if (srcloc? value) '(srcloc) '())
                (if (date? value) '(date) '())
                (if (date*? value) '(date*) '())
                (if (syntax? value) '(syntax) '())
                (if (struct-type? value) '(struct-type) '())
                (if (struct-type-property? value) '(struct-type-property) '())
                (if (port? value) '(port) '())
                (if (output-port? value) '(output-port) '())
                (if (and (output-port? value) (string-port? value)) '(output-string-port) '())
                (if (input-port? value) '(input-port) '())
                (if (string? value) '(string) '())
                (if (and (string? value) (not (immutable? value))) '(mutable-string) '())
                (if (and (string? value) (immutable? value)) '(immutable-string) '())
                (if (symbol? value) '(symbol) '())
                (if (keyword? value) '(keyword) '())
                (if (char? value) '(char) '())
                (if (bytes? value) '(bytes) '())
                (if (and (bytes? value) (not (immutable? value))) '(mutable-bytes) '())
                (if (and (bytes? value) (immutable? value)) '(immutable-bytes) '())
                (if (path-for-some-system? value) '(path-for-some-system) '())
                (if (path? value) '(path) '())
                (if (path-element? value) '(path-element) '())
                (if (treelist? value) '(treelist) '())
                (cond [(not (hash? value)) '()]
                      [(immutable? value) '(hash immutable-hash)]
                      [else '(hash mutable-hash)])))
      (define payload
        (cond [(boolean? value) value]
              [(and (flonum? value) (not (= value value))) '(flonum nan)]
              [(number? value) value]
              [(or (symbol? value) (keyword? value)) value]
              [(void? value) 'void]
              [(eof-object? value) 'eof]
              [(null? value) 'null]
              [(char? value) (list 'char (char->integer value))]
              [(string? value) (cons 'string (map char->integer (string->list value)))]
              [(bytes? value) (cons 'bytes (bytes->list value))]
              [(path-for-some-system? value)
               (cons (path-convention-type value) (bytes->list (path->bytes value)))]
              [(treelist? value) (cons 'treelist (map describe (treelist->list value)))]
              [(vector? value) (list 'vector (immutable? value) (map describe (vector->list value)))]
              [(flvector? value)
               (cons 'flvector (for/list ([i (in-range (flvector-length value))])
                                (describe (flvector-ref value i))))]
              [(box? value) (list 'box (immutable? value) (describe (unbox value)))]
              [(pair? value) (list 'pair (describe (car value)) (describe (cdr value)))]
              [(mpair? value) (list 'mpair (describe (mcar value)) (describe (mcdr value)))]
              [(placeholder? value) (list 'placeholder (describe (placeholder-get value)))]
              [(hash? value) (list 'hash (hash-count value))]
              [(output-port? value) 'output-port]
              [(input-port? value) 'input-port]
              [(procedure? value) 'procedure]
              [else 'opaque]))
      (list tags payload))
    (define (runtime-apply proc args) (apply proc args))
    (define (identity-observation primitive result arg)
      ;; Numeric/character eq? is not a portable identity oracle. Payloads
      ;; still check values; boxes, vectors, procedures and ports check identity.
      ;; hash-clear may reuse an empty hash. Separate probes check its contents.
      ;; Hash filters may reuse an unchanged immutable table. Named probes check
      ;; content, comparison mode, and mutability, including for mutable inputs.
      ;; Racket CS can share empty mutable vectors even across vector-map calls.
      ;; Check vector-map identity on nonempty results and vector-map! at every size.
      (if (or (and (number? result) (number? arg))
              (and (char? result) (char? arg))
              (and (eq? primitive 'hash-clear) (hash? result) (hash? arg))
              (and (memq primitive '(hash-filter hash-filter-keys hash-filter-values))
                   (hash? result) (immutable? result) (hash? arg) (immutable? arg))
              (and (eq? primitive 'vector-map)
                   (vector? result) (vector? arg)
                   (zero? (vector-length result)) (zero? (vector-length arg))))
          'unspecified
          (eq? result arg)))
    (define (observe id primitive style args thunk)
      ;; Hash codes and iterator positions are runtime-specific integers.
      ;; Check the type here and exercise the positions against their own table.
      (define (describe-arguments)
        (for/list ([arg (in-list args)] [i (in-naturals)])
          (if (and (= i 1) (exact-nonnegative-integer? arg)
                   (memq primitive '(hash-iterate-next hash-iterate-key hash-iterate-value
                                      hash-iterate-pair hash-iterate-key+value)))
              '((any number real exact-integer exact-nonnegative-integer) iteration-position)
              (describe arg))))
      (define saved-port (current-output-port))
      (define before (describe-arguments))
      (set! probe-events '())
      (define result
        (with-handlers ([exn:fail:contract:arity? (lambda (e) '(raised arity))]
                        [exn:fail:contract? (lambda (e) '(raised contract))]
                        [exn:fail? (lambda (e) '(raised failure))])
          (call-with-values thunk
            (lambda results
              (list 'returned
                    (for/list ([value (in-list results)])
                      (define description (describe value))
                      (cond
                        [(and (exact-integer? value)
                              (memq primitive '(eq-hash-code eqv-hash-code equal-hash-code equal-always-hash-code)))
                         '((any number real exact-integer) hash-code)]
                        [(and (exact-nonnegative-integer? value)
                              (memq primitive '(hash-iterate-first hash-iterate-next)))
                         '((any number real exact-integer exact-nonnegative-integer) iteration-position)]
                        ;; Generated names vary, but their type and identity are observable.
                        [(and (eq? primitive 'gensym) (symbol? value))
                         (list (car description) 'generated-symbol)]
                        ;; Live clocks vary between hosts and between calls.
                        [(and (exact-integer? value)
                              (memq primitive '(current-seconds current-milliseconds
                                                current-process-milliseconds current-gc-milliseconds)))
                         '((any number real exact-integer) clock-sample)]
                        [(and (eq? primitive 'current-inexact-milliseconds) (flonum? value))
                         (list (car description) 'clock-sample)]
                        ;; Compare the range of floating draws across generator algorithms.
                        [(and (memq primitive '(random flrandom)) (flonum? value))
                         (list (car description) (list 'random-sample (< 0.0 value 1.0)))]
                        ;; The initial stdout is an output port in either runtime.
                        ;; WebRacket backs it with a string port.
                        [(and (eq? primitive 'current-output-port) (null? args))
                         (list (remq 'output-string-port (car description)) (cadr description))]
                        [else description]))
                    (map (lambda (result)
                           (map (lambda (arg) (identity-observation primitive result arg)) args))
                         results))))))
      (define after (describe-arguments))
      (define same-port? (eq? saved-port (current-output-port)))
      (define events (reverse probe-events))
      (current-output-port saved-port)
      (list 'observation id primitive style before after same-port? events result))
    ;; observe-single-result : (-> any) -> any/c
    ;;   Capture result counts/errors and restore output after setter probes.
    (define (observe-single-result thunk)
      (define original (current-output-port))
      (define result
        (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity)]
                        [exn:fail:contract? (lambda (e) 'contract)]
                        [exn:fail? (lambda (e) 'failure)])
          (call-with-values thunk (lambda results (cons 'returned results)))))
      (current-output-port original)
      result)))

;; probe-expression : semantic-probe? boolean? -> datum?
;;   Emit one call, using only the native control's explicit target-range oracle.
(define (probe-expression probe native?)
  (define name (semantic-probe-name probe))
  (define operator
    (cond
      [(eq? name 'apply) 'core-apply]
      [(eq? name 'compose) 'core-compose]
      [(eq? name 'compose1) 'core-compose1]
      [(not native?) name]
      [(eq? name 'fixnum?) 'target-fixnum-under-test]
      [(eq? name 'most-positive-fixnum) '(lambda () (sub1 (expt 2 29)))]
      [(eq? name 'most-negative-fixnum) '(lambda () (- (expt 2 29)))]
      [else name]))
  (define names (for/list ([arg (in-list (semantic-probe-arguments probe))] [i (in-naturals)])
                  (string->symbol (format "arg~a" i))))
  (define expression
    ;; An iterator position argument can refer to the table bound before it.
    `(let* ,(map list names (semantic-probe-arguments probe))
       (observe ',(semantic-probe-id probe) ',name ',(semantic-probe-style probe) (list ,@names)
                (lambda () ,(if (eq? (semantic-probe-style probe) 'direct)
                                `(,operator ,@names)
                                `(runtime-apply ,operator (list ,@names)))))))
  ;; Isolate default input and writes and give parameter setters a fresh scope.
  (case name
    [(current-input-port byte-ready? char-ready? read-byte read-char peek-byte peek-char)
     `(parameterize ([current-input-port (open-input-string "")]) ,expression)]
    [(read-bytes read-string read-bytes! read-string! read-bytes-avail! read-bytes-avail!*
      peek-bytes peek-string peek-bytes! peek-string! peek-bytes-avail! peek-bytes-avail!*
      read-line read-bytes-line port-progress-evt port-commit-peeked)
     `(parameterize ([current-input-port (open-input-string "AB")]) ,expression)]
    [(current-error-port)
     `(parameterize ([current-error-port (open-output-string)]) ,expression)]
    [(write-byte write-char write-bytes write-string newline flush-output
      write-bytes-avail-evt write-bytes-avail/enable-break)
     `(parameterize ([current-output-port (open-output-bytes)]) ,expression)]
    [else
     (cond
       [(memq name boolean-parameter-primitives)
        `(parameterize ([,operator #f]) ,expression)]
       [(memq name dynamic-parameter-names)
        `(parameterize ([,operator ,(dynamic-parameter-scope-value name)]) ,expression)]
       [else expression])]))

(define witness-expression
  '(list
    (list 'vector-read
          (let ([v (vector 11)])
            (define before (vector-ref v 0))
            (vector-set! v 0 22)
            (list before (vector-ref v 0))))
    (list 'box-fresh
          (let ([a (box 7)] [b (box 7)])
            (set-box! a 8)
            (list (eq? a b) (immutable? a) (unbox a) (unbox b))))
    (list 'port-read
          (let ([original (current-output-port)] [p (open-output-string)])
            (list (eq? original p)
                  (parameterize ([current-output-port p]) (eq? (current-output-port) p))
                  (eq? (current-output-port) original))))
    (list 'port-setter-scope
          (let ([original (current-output-port)] [p (open-output-string)] [q (open-output-string)])
            (define inside
              (parameterize ([current-output-port p])
                (let ([result (current-output-port q)])
                  (display "scoped")
                  (list (void? result) (eq? (current-output-port) q)))))
            (list inside (eq? (current-output-port) original)
                  (string=? (get-output-string p) "") (string=? (get-output-string q) "scoped"))))))

(define bootstrap-binding-expression
  '(list
    (let ([not (lambda () 'local-not)]) (not))
    (let ([fixnum? (lambda (x y) 'local-fixnum)]) (fixnum? 0 1))
    (let ([values (lambda (x) (list x x))]) (values 7))
    (let ([saved-not not]) (let ([not (lambda (x) 'shadow)]) (list (saved-not #f) (not #f))))))

;; In module fixtures these are actual renamed imports and a local provider's
;; distinct, same-spelled exports, not fabricated metadata ownership keys.
(define module-binding-expression
  '(list (renamed-not #f) (renamed-fixnum? 0)
         (call-with-values (lambda () (renamed-values 1 2)) list)
         (foreign:not #f 'second) (foreign:fixnum? 0) (foreign:values 7)
         (observe-single-result (lambda () (let ([x (foreign:box 7)]) x)))
         (observe-single-result (lambda () (let ([x (renamed-vector-ref (vector 17) 0)]) x)))
         (observe-single-result (lambda () (let ([x (foreign:vector-ref #f 0)]) x)))
         (observe-single-result (lambda () (boolean=? (renamed-not #f) (renamed-not #f))))
         (observe-single-result (lambda () (boolean=? (renamed-fixnum? 7) (renamed-fixnum? 7))))
         (observe-single-result (lambda () (boolean=? (foreign:not #f 'second) (foreign:not #f 'second))))
         (observe-single-result (lambda () (boolean=? (foreign:fixnum? 7) (foreign:fixnum? 7))))))

;; Observe first-class procedure arities, including optional and variadic cases.
;; arity-expression : boolean? -> datum?
;;   Generate first-class arity queries for the available bindings.
(define (arity-expression ordinary-module?)
  `(map (lambda (proc)
          (map (lambda (count) (procedure-arity-includes? proc count)) '(0 1 2 3 6)))
        (list not fixnum? vector-ref make-vector box values call-with-values current-output-port box-immutable vector
              vector-immutable vector->immutable-vector
              string make-string string-copy string->immutable-string string-append-immutable
              symbol->immutable-string keyword->immutable-string
              bytes make-bytes bytes->immutable-bytes
              ,@unary-predicate-names
              ,@typed-count-primitives
              ,@arithmetic-primitives
              ,@pair-list-primitives
              ,@list-call-primitives
              ,@comparison-primitives
              ,@collection-primitives
              ,@pair-selector-primitives
              ,@mutability-predicate-primitives
              ,@hash-operation-primitives
              ,@unicode-primitives
              ,@(filter (lambda (name) (numeric-predicate-available? name ordinary-module?))
                        numeric-predicate-primitives)
              ,@numeric-operation-primitives
              ,@elementary-math-primitives
              ,@fixnum-primitives
              ,@flonum-primitives
              ,@text-primitives
              ,@port-primitives
              ,@bulk-port-primitives
              ,@path-primitives
              ,@treelist-primitives
              ,@vector-operation-primitives
              ,@hash-traversal-primitives
              ,@exception-primitives
              ,@source-location-primitives
              ,@structure-primitives
              ,@(for/list ([name (in-list procedure-primitives)])
                  (case name
                    [(apply) 'core-apply]
                    [(compose) 'core-compose]
                    [(compose1) 'core-compose1]
                    [else name]))
              ,@date-time-primitives ,@(boolean-parameter-core-names ordinary-module?)
              ,@(dynamic-parameter-core-names ordinary-module?) ,@dynamic-parameter-operation-names
              ,@runtime-resource-names ,@synchronization-names)))

;; Each row supplies a name, expression and independent expected observation.
;; These deliberately put the adopted calls in the trivial-let consumer's path.
(define single-result-cases
  (append
   '((not-result (let ([x (not #f)]) x) (returned #t))
     (fixnum-result (let ([x (fixnum? 7)]) x) (returned #t))
     (vector-result (vector->list (let ([x (make-vector 2 7)]) x)) (returned (7 7)))
     (box-result (unbox (let ([x (box 9)]) x)) (returned 9))
     (port-getter (output-port? (let ([x (current-output-port)]) x)) (returned #t))
     (port-setter
      (let ([p (open-output-string)])
        (define result (let ([x (current-output-port p)]) x))
        (display "ok")
        (list (void? result) (eq? (current-output-port) p) (string=? (get-output-string p) "ok")))
      (returned (#t #t #t)))
     (vector-contract (let ([x (make-vector -1)]) x) contract)
     (vector-size (let ([x (make-vector 18446744073709551616)]) x) failure)
     (port-contract (let ([x (current-output-port #f)]) x) contract)
     (unused-constructor-error (begin (let ([x (make-vector -1)]) x) 'done) contract)
     (box-effects
      (let ([events '()])
        (define b (let ([x (box (begin (set! events '(operand)) 9))])
                    (set! events (cons 'body events)) x))
        (list (unbox b) (reverse events)))
      (returned (9 (operand body))))
     (port-unused-result
      (let ([p (open-output-string)])
        (let ([x (current-output-port p)]) x)
        (display "kept")
        (string=? (get-output-string p) "kept"))
      (returned #t))
     (shadow-not (let ([not (lambda (x) (values x x))]) (let ([x (not #f)]) x)) arity)
     (shadow-box (let ([box (lambda (x) (values))]) (let ([x (box 7)]) x)) arity)
     (deferred-values-zero (let ([x (values)]) x) arity)
     (deferred-values-many (let ([x (values 1 2)]) x) arity))
   (for*/list ([name '(not fixnum? make-vector box current-output-port)] [count '(0 2)])
     (list (string->symbol (format "~a-argument-values-~a" name count))
           `(let ([x (,name (values ,@(make-list count 0)))]) x)
           'arity))
   vector-ref-single-result-cases))

;; descriptor-has-type? : datum? datum? -> boolean?
;;   Interpret metadata types against independent runtime type observations.
(define (descriptor-has-type? type descriptor)
  (match type
    [`(or ,types ...) (ormap (lambda (type) (descriptor-has-type? type descriptor)) types)]
    [`(literal ,value) (equal? value (descriptor-value descriptor))]
    ['rational (rational? (cadr descriptor))]
    ['integer (integer? (cadr descriptor))]
    ['nonempty-list (and (memq 'pair (car descriptor)) (memq 'list (car descriptor)) #t)]
    ['association-list
     (match (cadr descriptor)
       ['null #t]
       [(list 'pair head tail)
        (and (descriptor-has-type? 'pair head) (descriptor-has-type? 'association-list tail))]
       [_ #f])]
    [(? symbol?) (and (memq type (car descriptor)) #t)]
    [_ #f]))

;; descriptor-value : datum? -> any/c
;;   Reconstruct a finite probe value for evaluator-agreement checks only.
(define (descriptor-value descriptor)
  (define tags (car descriptor))
  (define payload (cadr descriptor))
  (cond
    [(or (memq 'boolean tags) (memq 'symbol tags) (memq 'keyword tags)) payload]
    [(equal? payload '(flonum nan)) +nan.0]
    [(memq 'number tags) payload]
    [(memq 'void tags) (void)]
    [(memq 'eof tags) eof]
    [(eq? payload 'null) '()]
    [(memq 'char tags) (integer->char (cadr payload))]
    [(memq 'string tags) (list->string (map integer->char (cdr payload)))]
    [(memq 'bytes tags) (apply bytes (cdr payload))]
    [(memq 'vector tags)
     (define v (list->vector (map descriptor-value (caddr payload))))
     (if (cadr payload) (vector->immutable-vector v) v)]
    [(memq 'box tags)
     ((if (cadr payload) box-immutable box) (descriptor-value (caddr payload)))]
    [(memq 'pair tags) (cons (descriptor-value (cadr payload)) (descriptor-value (caddr payload)))]
    [(memq 'treelist tags) (list->treelist (map descriptor-value (cdr payload)))]
    [(memq 'output-port tags) (open-output-string)]
    [(memq 'input-port tags) (open-input-string "")]
    [(memq 'procedure tags) (lambda args (void))]
    [else (error 'descriptor-value "unhandled probe value: ~s" descriptor)]))

;; requirements-hold? : primitive-signature? list? -> boolean?
;;   Check the pilot requirements using independent mathematical definitions.
(define (requirements-hold? signature args)
  (define environment
    (for/hasheq ([arg (in-list (primitive-signature-arguments signature))] [value (in-list args)])
      (values (primitive-argument-name arg) value)))
  (for/and ([requirement (in-list (primitive-signature-requirements signature))])
    (match requirement
      [`(vector-index-in-range ,v ,i)
       (define vector (hash-ref environment v))
       (define index (descriptor-value (hash-ref environment i)))
       (and (descriptor-has-type? 'vector vector) (exact-nonnegative-integer? index)
            (< index (length (caddr (cadr vector)))))]
      [`(flvector-index-in-range ,v ,i)
       (define vector (hash-ref environment v))
       (define index (descriptor-value (hash-ref environment i)))
       (and (descriptor-has-type? 'flvector vector) (exact-nonnegative-integer? index)
            (< index (length (cdr (cadr vector)))))]
      [(list (and rule (or 'string-index-in-range 'string-count-in-range)) s i)
       (define str (hash-ref environment s))
       (define index (descriptor-value (hash-ref environment i)))
       (and (descriptor-has-type? 'string str) (exact-nonnegative-integer? index)
            ((if (eq? rule 'string-index-in-range) < <=) index (length (cdr (cadr str)))))]
      [`(bytes-index-in-range ,b ,i)
       (define bs (hash-ref environment b))
       (define index (descriptor-value (hash-ref environment i)))
       (and (descriptor-has-type? 'bytes bs) (exact-nonnegative-integer? index)
            (< index (length (cdr (cadr bs)))))]
      [`(unicode-scalar-value ,n)
       (define cp (descriptor-value (hash-ref environment n)))
       (and (exact-integer? cp) (or (<= 0 cp #xD7FF) (<= #xE000 cp #x10FFFF)))]
      [`(nonzero ,n) (not (zero? (descriptor-value (hash-ref environment n))))]
      [`(initialized-module-variable ,v)
       (equal? (cadr (hash-ref environment v)) '(module-variable initialized))]
      [`(module-variable-vector ,v)
       (match (cadr (hash-ref environment v))
         [`(vector ,_ ,elements)
          (andmap (lambda (item) (descriptor-has-type? 'module-variable item)) elements)]
         [_ #f])]
      [`(same-vector-length ,a ,b)
       (match* ((cadr (hash-ref environment a)) (cadr (hash-ref environment b)))
         [(`(vector ,_ ,xs) `(vector ,_ ,ys)) (= (length xs) (length ys))]
         [(_ _) #f])]
      [`(stencil-slot-index-in-range ,v ,i)
       (match (cadr (hash-ref environment v))
         [`(stencil-slots ,slot-count)
          (define index (descriptor-value (hash-ref environment i)))
          (and (exact-nonnegative-integer? index) (< index slot-count))]
         [_ #f])]
      [`(struct-field-index-in-range ,v ,i)
       (match (cadr (hash-ref environment v))
         [`(struct-fields ,field-count)
          (define index (descriptor-value (hash-ref environment i)))
          (and (exact-nonnegative-integer? index) (< index field-count))]
         [_ #f])]
      [(list (and rule (or 'list-index-in-range 'pair-prefix-length)) xs count)
       (define n
         (match count
           [`(literal ,n) n]
           [name (descriptor-value (hash-ref environment name))]))
       (and (exact-nonnegative-integer? n)
            (let loop ([value (hash-ref environment xs)]
                       [needed (+ n (if (eq? rule 'list-index-in-range) 1 0))])
              (or (zero? needed)
                  (match (cadr value)
                    [`(pair ,_ ,tail) (loop tail (sub1 needed))]
                    [_ #f]))))]
      [`(even-key-value-count ,key-values)
       (define rest (primitive-signature-rest signature))
       (unless (and rest (eq? key-values (primitive-argument-name rest)))
         (error 'requirements-hold? "expected an alternating key/value rest argument: ~s" key-values))
       (define fixed-count (+ (length (primitive-signature-arguments signature))
                              (if (primitive-signature-last signature) 1 0)))
       (even? (- (length args) fixed-count))]
      [(list (or 'target-vector-length-valid 'target-string-length-valid
                 'target-bytes-length-valid 'target-list-length-valid) n)
       (define length (descriptor-value (hash-ref environment n)))
       (and (exact-integer? length) (<= 0 length (- (expt 2 29) 1)))]
      [_ (error 'requirements-hold? "unreviewed requirement: ~s" requirement)])))

;; valid-inputs? : primitive-signature? list? -> boolean?
;;   Require known types and dependent conditions before checking failure guarantees.
(define (valid-inputs? signature args)
  (define fixed (primitive-signature-arguments signature))
  (define rest (primitive-signature-rest signature))
  (define final (primitive-signature-last signature))
  (define remaining (drop args (length fixed)))
  (and (for/and ([arg (in-list fixed)] [value (in-list args)])
         (descriptor-has-type? (primitive-argument-type arg) value))
       (or (not rest)
           (andmap (lambda (value) (descriptor-has-type? (primitive-argument-type rest) value))
                   (if final (drop-right remaining 1) remaining)))
       (or (not final) (descriptor-has-type? (primitive-argument-type final) (last remaining)))
       (requirements-hold? signature args)))

;; validate-semantic-observations : list? list? list? hash? -> (listof semantic-failure?)
;;   Check declared claims against captured observations, never changing compilation.
;; Evaluators are a test-only whitelist of procedures, supplied by the caller.
(define (validate-semantic-observations entries observations witnesses evaluators)
  (define table (build-primitive-semantics-table entries))
  (define failures '())
  ;; fail! : symbol? symbol? symbol? any/c -> void?
  ;;   Retain a precise counterexample rather than accepting an unexplained mismatch.
  (define (fail! name id property detail)
    (set! failures (cons (semantic-failure name id property detail) failures)))
  (for ([row (in-list observations)])
    (match-define `(observation ,id ,name ,style ,args ,after ,same-port? ,events ,outcome) row)
    (define entry (primitive-semantics-ref table `(core ,name)))
    (unless entry (error 'validate-semantic-observations "missing entry: ~s" name))
    (define signature
      (findf (lambda (signature) (accepts-count? (primitive-signature-arity signature) (length args)))
             (primitive-semantics-signatures entry)))
    (cond
      [(not signature)
       (unless (equal? outcome '(raised arity)) (fail! name id 'arity outcome))]
      [else
       (define behavior (primitive-signature-behavior signature))
       (define effects (primitive-behavior-effects behavior))
       (define invokes-implicit?
         (and (list? effects)
              (ormap (lambda (effect) (memq (car effect) '(invoke-host invoke-stored-procedure))) effects)))
       (define invokes?
         (or invokes-implicit?
             (and (list? effects) (ormap (lambda (effect) (eq? (car effect) 'invoke)) effects))))
       ;; permits? : datum? -> boolean?
       ;;   Unknown effects and invoked callbacks cannot establish an absence guarantee.
       (define (permits? effect)
         (or (eq? effects 'unknown) invokes? (and (list? effects) (member effect effects))))
       (unless (or (equal? args after) (permits? '(write heap)))
         (fail! name id 'effects 'argument-mutation))
       (unless (or same-port? (permits? '(write parameters)))
         (fail! name id 'effects 'parameter-mutation))
       (for ([event (in-list events)])
         (unless (or (eq? effects 'unknown) invokes-implicit?
                     (and (list? effects) (member `(invoke ,event) effects)))
           (fail! name id 'effects `(callback ,event))))
       (define valid? (valid-inputs? signature args))
       (match outcome
         [`(raised ,category)
          (when (and valid? (eq? (primitive-behavior-raises behavior) 'checks-only))
            (fail! name id 'raises category))]
         [`(returned ,results ,aliases)
          (unless valid? (fail! name id 'inputs 'returned-outside-signature))
          (define arity (primitive-signature-result-arity signature (length args)))
          (when (and arity (not (accepts-count? arity (length results))))
            (fail! name id 'results `(count ,(length results) expected ,arity)))
          (match (primitive-signature-results signature)
            ['never (fail! name id 'results 'unexpected-normal-return)]
            [`(values ,types ...)
             (for ([type (in-list types)] [value (in-list results)] #:break (eq? type '#:rest))
               (unless (descriptor-has-type? type value) (fail! name id 'result-type `(,type ,value))))]
            [`(same-values ,_)
             (define offset (length (primitive-signature-arguments signature)))
             (for ([row (in-list aliases)] [result (in-list results)] [i (in-naturals offset)])
               (unless (and (< i (length row))
                            (equal? result (list-ref args i))
                            (memq (list-ref row i) '(#t unspecified)))
                 (fail! name id 'identity 'rest-result-not-original-argument)))]
            [_ (void)])
          (unless (eq? (primitive-semantics-predicate entry) 'unknown)
            (define expected (descriptor-has-type? (primitive-semantics-predicate entry) (car args)))
            (unless (and (= (length results) 1) (equal? (cadar results) expected))
              (fail! name id 'predicate expected)))
          (match (primitive-behavior-fold behavior)
            ['(portable host-identity)
             (unless (and (equal? results args) (member aliases '(((#t)) ((unspecified)))))
               (fail! name id 'fold 'identity-did-not-return-its-operand))]
            [`(,mode ,evaluator)
             (define oracle (hash-ref evaluators evaluator))
             ;; Serialized observations retain scalar identity but omit the
             ;; contents and identity of opaque objects such as hash tables.
             ;; Dedicated equality regressions exercise those original values.
             (when (and (for/and ([argument (in-list args)]) (not (eq? (cadr argument) 'opaque)))
                        (or (not (memq evaluator '(wr-eq? wr-eqv? wr-equal?)))
                            (for/and ([argument (in-list args)])
                              (for/or ([type (in-list '(fixnum boolean symbol char keyword))])
                                (memq type (car argument))))))
               (define result (apply oracle (map descriptor-value args)))
               (unless (and (= (length results) 1) (equal? result (descriptor-value (car results))))
                 (fail! name id 'fold `(,mode ,evaluator ,result))))]
            ['never (void)]
            [_ (fail! name id 'fold 'unreviewed-evaluator-shape)])])]))
  ;; These positive witnesses establish particular reads/freshness properties.
  ;; They do not purport to prove the absence of all other effects.
  (for ([witness (in-list witnesses)])
    (match witness
      [`(vector-read (11 22))
       (define entry (primitive-semantics-ref table '(core vector-ref)))
       (define effects (primitive-behavior-effects
                        (primitive-signature-behavior (car (primitive-semantics-signatures entry)))))
       (unless (or (eq? effects 'unknown) (and (list? effects) (member '(read heap) effects)))
         (fail! 'vector-ref 'vector-read 'effects 'observed-heap-read))]
      [`(box-fresh (#f #f 8 7))
       (define entry (primitive-semantics-ref table '(core box)))
       (define allocation (primitive-behavior-allocation
                           (primitive-signature-behavior (car (primitive-semantics-signatures entry)))))
       (when (equal? allocation '(fresh immutable))
         (fail! 'box 'box-fresh 'allocation 'observed-mutable-result))]
      [`(port-read (#f #t #t))
       (define getter (car (primitive-semantics-signatures (primitive-semantics-ref table '(core current-output-port)))))
       (define effects (primitive-behavior-effects (primitive-signature-behavior getter)))
       (unless (or (eq? effects 'unknown) (and (list? effects) (member '(read parameters) effects)))
         (fail! 'current-output-port 'port-read 'effects 'observed-parameter-read))]
      [`(port-setter-scope ((#t #t) #t #t #t))
       (define setter (cadr (primitive-semantics-signatures (primitive-semantics-ref table '(core current-output-port)))))
       (define effects (primitive-behavior-effects (primitive-signature-behavior setter)))
       (for ([effect '((read parameters) (write parameters))])
         (unless (or (eq? effects 'unknown) (and (list? effects) (member effect effects)))
           (fail! 'current-output-port 'port-setter-scope 'effects effect)))]
      [_ (fail! 'witness (car witness) 'behavior witness)]))
  (reverse failures))
