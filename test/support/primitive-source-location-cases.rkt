#lang racket/base

(provide source-location-repros source-location-cases-for
         source-location-arities source-location-arity-checks source-location-primitives source-location-arguments
         source-location-boolean-primitives source-location-single-refinements
         source-location-imports native-source-location-imports
         source-location-library-definition source-location-consumer-check source-location-consumer-expected)

(define source-location-arities
  '((srcloc . 5) (make-srcloc . 5) (srcloc? . 1)
    (srcloc-source . 1) (srcloc-line . 1) (srcloc-column . 1)
    (srcloc-position . 1) (srcloc-span . 1) (srcloc->string . 1)
    (syntax? . 1) (identifier? . 1) (datum->syntax . (2 3 4 5))
    (syntax-e . 1) (syntax->datum . 1) (syntax->list . 1)
    (syntax-source . 1) (syntax-line . 1) (syntax-column . 1) (syntax-position . 1) (syntax-span . 1)
    (syntax-srcloc . 1) (syntax-srclocs . 1) (exn:srclocs? . 1) (exn:srclocs-accessor . 1)))
(define source-location-primitives (map car source-location-arities))
(define source-location-boolean-primitives '(srcloc? syntax? identifier? exn:srclocs?))
(define source-location-single-refinements (remq* '(srcloc? exn:srclocs?) source-location-primitives))
(define source-location-arity-checks
  (for/list ([spec (in-list source-location-arities)])
    (define arity (cdr spec))
    (for/list ([n '(0 1 2 3 6)])
      (if (list? arity) (and (memv n arity) #t) (= n arity)))))

;; source-location-arguments : symbol? -> (listof list?)
;;   Supply independent positive and rejected inputs for each operation.
(define (source-location-arguments name)
  (case name
    [(srcloc make-srcloc)
     '((#f #f #f #f #f) ('subject 2 0 7 3) ('subject #f #f 7 0)
       ('subject 2147483648 0 2147483654 2) ('subject 0 0 1 0) ('subject 1 -1 1 0)
       ('subject 1 0 0 0) ('subject 1 0 1 -1))]
    [(srcloc? srcloc-source srcloc-line srcloc-column srcloc-position srcloc-span srcloc->string)
     '(((srcloc #f #f #f #f #f)) ((srcloc #f 2 0 7 3)) ((srcloc 'subject 2 0 7 3))
       ((make-srcloc "subject" 1 #f 4 1)) ((srcloc 'subject #f #f 2147483654 0))
       ((srcloc 'subject #f 3 #f #f)) ((box 1)) (#f))]
    [(datum->syntax)
     '((#f 'subject) (#f '(a b)) (#f '(a . b)) (#f (vector 'a 'b)) (#f (box 'a))
       (#f (string-copy "text")) (#f (bytes-copy #"ab")) (#f (datum->syntax #f 'original))
       (#f 'subject '(src 2 0 5 1)) (#f 'subject #(src 2 0 5 1))
       ((datum->syntax #f 'context (srcloc 'src 2 0 5 1)) 'subject)
       (#f 'subject (srcloc 'src 2 0 5 1) (syntax-property (datum->syntax #f 'donor) 'color 'blue))
       (#f 'subject #f #f 'ignored) (#f 'subject '(src 0 0 1 1)) (#f 'subject #(src 1))
       (#f 'subject #f 7) ('bad-context 'subject))]
    [(syntax? identifier? syntax-e syntax->datum syntax->list
      syntax-source syntax-line syntax-column syntax-position syntax-span syntax-srcloc syntax-srclocs)
     '(((datum->syntax #f 'subject)) ((datum->syntax #f '()))
       ((datum->syntax #f '(a b))) ((datum->syntax #f '(a . b)))
       ((datum->syntax #f 'subject (srcloc 'src 2 0 5 1)))
       ((datum->syntax #f 'subject (srcloc 'src #f #f 5 0)))
       ((datum->syntax #f (string-copy "text"))) ((datum->syntax #f (bytes-copy #"ab")))
       ('subject) (#f))]
    [(exn:srclocs? exn:srclocs-accessor)
     '(((exn:fail:read "read" (current-continuation-marks) (list (srcloc 'src 1 0 1 1))))
       ((exn:fail:read:eof "read" (current-continuation-marks) '()))
       ((exn:fail "plain" (current-continuation-marks))) ((box 1)) (#f))]))

(define source-location-repros
  '((format-location-without-source
     (let ([formatted (srcloc->string (srcloc #f 2 0 7 3))])
       (and formatted (bytes->list (string->bytes/utf-8 formatted))))
     (returned #f))
    (format-location-with-position
     (let ([formatted (srcloc->string (srcloc 'subject 1 #f 4 1))])
       (and formatted (bytes->list (string->bytes/utf-8 formatted))))
     (returned (115 117 98 106 101 99 116 58 58 52)))
    (syntax-context-defaults
     (let* ([loc (srcloc 'subject 2 3 6 1)]
            [context (syntax-property (datum->syntax #f 'parent loc) 'probe 'copied)]
            [default (datum->syntax context 'child)]
            [explicit (datum->syntax context 'child context context)])
       (list (syntax-source default) (syntax-line default) (syntax-property default 'probe)
             (syntax-source explicit) (syntax-line explicit) (syntax-property explicit 'probe)))
     (returned (#f #f #f subject 2 copied)))
    (syntax-snapshots-mutable-data
     (let* ([text (string-copy "before")]
            [bytes (bytes-copy #"ab")]
            [stx (datum->syntax #f (vector text bytes))]
            [payload (syntax-e stx)]
            [stored-text (syntax-e (vector-ref payload 0))]
            [stored-bytes (syntax-e (vector-ref payload 1))])
       (string-set! text 0 #\X)
       (bytes-set! bytes 0 122)
       (list (immutable? stored-text) (string->symbol stored-text) (string->symbol text)
             (immutable? stored-bytes) (bytes->list stored-bytes) (bytes->list bytes)))
     (returned (#t before Xefore #t (97 98) (122 98))))
    (syntax-e-proper-list
     (let* ([proper (syntax-e (datum->syntax #f '(a b)))]
            [dotted (syntax-e (datum->syntax #f '(a . b)))])
       (list (list? proper) (syntax? (cdr proper))
             (and (list? proper) (list (syntax-e (car proper)) (syntax-e (cadr proper))))
             (syntax? (cdr dotted)) (syntax-e (cdr dotted))))
     (returned (#t #f (a b) #t b)))))

(define source-location-context-cases
  '((format-location-coordinate-precedence
     (let ([complete (srcloc->string (srcloc 'subject 2 0 7 3))]
           [partial (srcloc->string (srcloc 'subject #f 3 #f #f))])
       (list (string->symbol complete) (string->symbol partial)))
     (returned (subject:2:0 subject)))
    (source-location-single-value-guard
     (let ([loc (srcloc 'src (values 1 2) 0 1 0)]) loc)
     arity)
    (source-location-contract-survives-unused-value
     (begin (make-srcloc 'src 0 0 1 0) 'unreachable)
     contract)
    (datum-to-syntax-first-class-arity
     (let* ([make runtime-apply]
            [stx (make datum->syntax (list #f 'subject '(src 1 0 7 1) #f 'ignored))])
       (list (procedure-arity-includes? datum->syntax 1) (procedure-arity-includes? datum->syntax 2)
             (procedure-arity-includes? datum->syntax 3) (procedure-arity-includes? datum->syntax 4)
             (procedure-arity-includes? datum->syntax 5) (procedure-arity-includes? datum->syntax 6)
             (syntax-e stx) (syntax-position stx)))
     (returned (#f #t #t #t #t #f subject 7)))
    (syntax-spine-preserves-syntax-tail
     (let* ([tail (datum->syntax #f '(b c))]
            [stx (datum->syntax #f (cons 'a tail))]
            [raw (syntax-e stx)])
       (list (eq? (cdr raw) tail) (syntax->datum stx) (length (syntax->list stx))))
     (returned (#t (a b c) 3)))
    (runtime-syntax-location-views
     (let* ([no-location (datum->syntax #f 'x)]
            [locator (datum->syntax #f 'ctx #(src 2 0 7 1))]
            [stx (datum->syntax locator '(x) locator)]
            [loc (syntax-srcloc stx)]
            [unknown (car (syntax-srclocs no-location))])
       (list (syntax-srcloc no-location) (srcloc? unknown) (srcloc-source unknown)
             (syntax-source stx) (syntax-line stx) (syntax-column stx) (syntax-position stx) (syntax-span stx)
             (srcloc-source loc) (srcloc-position (car (syntax-srclocs stx)))))
     (returned (#f #t #f src 2 0 7 1 src 7)))
    (custom-exception-location-property
     (let ([loc (srcloc 'custom 2 0 7 1)])
       (struct located (value) #:property prop:exn:srclocs (lambda (_) (list loc)))
       (struct child located ())
       (define value (child 'detail))
       (define get-locations (exn:srclocs-accessor value))
       (list (exn:srclocs? value) (exn:srclocs? (box 1)) (procedure? get-locations)
             (eq? (car (get-locations value)) loc)))
     (returned (#t #f #t #t)))
    (source-location-shadowed-constructor
     (let ([make-srcloc (lambda (a b c d e) (values a b))])
       (let ([loc (make-srcloc 'src 1 0 1 0)]) loc))
     arity)))

(define source-location-module-cases
  '((renamed-source-location-and-syntax
     (let* ([loc (renamed-make-srcloc 'renamed 2 0 7 1)]
            [stx (runtime-apply renamed-datum-to-syntax (list #f 'form loc))])
       (list (srcloc? loc) (renamed-syntax-e stx) (renamed-syntax-source stx)
             (renamed-exn-srclocs? (exn:fail:read "read" (current-continuation-marks) (list loc)))))
     (returned (#t form renamed #t)))))

;; source-location-cases-for : boolean? -> list?
;;   Include binding renames only in programs with modules.
(define (source-location-cases-for module?)
  (append source-location-repros source-location-context-cases
          (if module? source-location-module-cases '())))

(define source-location-aliases
  '([make-srcloc renamed-make-srcloc] [datum->syntax renamed-datum-to-syntax]
    [syntax-e renamed-syntax-e] [syntax-source renamed-syntax-source] [exn:srclocs? renamed-exn-srclocs?]))

(define source-location-imports
  `((require (only-in webracket/primitives syntax-srcloc syntax-srclocs ,@source-location-aliases))))

(define native-source-location-imports
  `((require (only-in racket/base ,@source-location-aliases)
             (only-in racket/syntax-srcloc syntax-srcloc)
             (only-in racket/match/runtime syntax-srclocs))))

(define source-location-library-definition
  '(define (published-located-syntax)
     (datum->syntax #f '(published form) (make-srcloc 'published-source #f #f 34 1))))

(define source-location-consumer-check
  '(let* ([stx (published-located-syntax)]
          [loc (syntax-srcloc stx)])
     (list (syntax? stx) (srcloc? loc) (srcloc-source loc)
           (string->symbol (srcloc->string loc)) (srcloc-position loc)
           (list? (syntax-e stx)) (syntax->datum stx))))

(define source-location-consumer-expected
  '(#t #t published-source published-source::34 34 #t (published form)))
