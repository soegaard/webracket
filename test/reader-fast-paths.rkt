#lang racket/base
(require rackunit
         (only-in "../racket-src/expander/read/main.rkt" [read staged:read])
         (prefix-in staged: "../racket-src/expander/read/config.rkt")
         (prefix-in staged: "../racket-src/expander/read/delimiter.rkt")
         (prefix-in staged: "../racket-src/expander/read/parameter.rkt")
         (prefix-in staged: "../racket-src/expander/read/readtable.rkt")
         (prefix-in staged: "../racket-src/expander/read/number.rkt")
         "../racket-src/expander/read/webracket-fast.rkt")

(module+ test
  (test-case "short decimals have the same rounding and zero sign as Racket"
    (for ([s '("0.0" "+0.0" "-0.00000" "-0.000001" "+999999.9" "513.871"
               "-175.726" "1.25" "99.00001" "0.1" "00000.00")])
      (check-eqv? (short-decimal s) (string->number s) s)
      (check-eqv? (staged:string->number s) (string->number s) s)))

  (test-case "rejected tokens reach the original parser intact"
    (for ([s '("" "+" "-" "." "1." ".1" "+.1" "1..0" "1.23x" "1.0#"
               "12345678" "99999999" "1234567.8" "-1234567.8" "1e-2"
               "1.0+2i" "3/4" "#i3" "#e0.125" "#xFF" "+inf.0" "Ａ.１")])
      (check-false (short-decimal s) s)
      (check-equal? (staged:string->number s) (string->number s) s)))

  (test-case "radix and exactness still control conversion"
    (check-equal? (staged:string->number "1.25" 10 'read 'decimal-as-exact) 5/4)
    (for* ([radix '(2 8 10 16)] [mode '(decimal-as-exact decimal-as-inexact)]
           [precision '(single double)])
      (check-equal? (staged:string->number "1.1" radix 'read mode precision)
                    (string->number "1.1" radix 'read mode precision)))))

(module+ test
  (test-case "only ASCII letters at the beginning rule out a decimal number"
    (for ([i (in-range 128)])
      (define s (string (integer->char i) #\1))
      (check-equal? (ascii-letter-start? s) (char-alphabetic? (integer->char i)))
      (check-equal? (staged:string->number s 10 'read) (string->number s 10 'read)))
    (for ([s '("" "λ" "i" "Inf.0" "NaN.0" "a1" "#xdead" "+inf.0" "-i" "1e2")])
      (check-equal? (staged:string->number s 10 'read) (string->number s 10 'read) s))
    (check-equal? (staged:string->number "dead" 16 'read) #xdead)
    (check-equal? (staged:string->number "Face" 16 'read) #xface)))

(module+ test
  (test-case "fixed delimiters, read-cdot and readtable overrides"
    (define rt
      (staged:make-readtable #f #\a #\( #f #\; #\a #f #\b #\. #f
                             #\! 'terminating-macro void
                             #\) 'non-terminating-macro void))
    (for ([cdot '(#f #t)])
      (define cfg (staged:override-parameter staged:read-cdot (staged:make-read-config) cdot))
      (for ([i (in-range 128)])
        (check-equal? (staged:char-delimiter? (integer->char i) cfg)
                      (or (and cdot (= i 46))
                          (and (memv i '(9 10 11 12 13 32 34 39 40 41 44 59 91 93 96 123 125)) #t))
                      (number->string i)))
      (for ([c (list #\uFEFF #\u2003 eof)])
        (check-true (staged:char-delimiter? c cfg)))
      (check-false (staged:char-delimiter? #\λ cfg))
      (check-true (staged:readtable-char-delimiter? rt #\a cfg))
      (check-false (staged:readtable-char-delimiter? rt #\; cfg))
      (check-equal? (staged:readtable-char-delimiter? rt #\b cfg) cdot)
      (check-true (staged:readtable-char-delimiter? rt #\! cfg))
      (check-false (staged:readtable-char-delimiter? rt #\) cfg)))))

(module+ test
  (test-case "datum positions discard comments without changing the enclosing read"
    (for* ([keep? '(#f #t)] [loc '((7 0 42) (#f #f #f))])
      (define original (staged:make-read-config #:source 'file #:keep-comment? keep?))
      (define actual (apply staged:reading-at/discard original loc))
      (define expected (apply staged:reading-at (staged:discard-comment original) loc))
      (for ([get (list staged:read-config-keep-comment? staged:read-config-source
                       staged:read-config-line staged:read-config-col staged:read-config-pos
                       staged:read-config-parameter-cache staged:read-config-st)])
        (check-eq? (get actual) (get expected)))
      (check-eq? (staged:read-config-keep-comment? original) keep?)
      (check-false (staged:read-config-pos original))))

  (test-case "share only default callbacks and preserve overrides"
    (define a (staged:make-read-config))
    (define b (staged:make-read-config))
    (define hooks (list staged:read-config-read-compiled staged:read-config-call-with-root-namespace
                        staged:read-config-dynamic-require staged:read-config-module-declared?
                        staged:read-config-coerce staged:read-config-coerce-key))
    (define custom
      (staged:make-read-config #:read-compiled read #:call-with-root-namespace values
                               #:dynamic-require dynamic-require #:module-declared? module-declared?
                               #:coerce list #:coerce-key cons))
    (for ([get hooks] [proc (list read values dynamic-require module-declared? list cons)])
      (check-eq? (get a) (get b))
      (check-eq? (get custom) proc))
    (check-not-eq? (staged:read-config-parameter-cache a) (staged:read-config-parameter-cache b))
    (check-not-eq? (staged:read-config-st a) (staged:read-config-st b))
    (check-eq? ((staged:read-config-coerce a) #f 'datum #f) 'datum)
    (check-eq? ((staged:read-config-coerce-key a) #f 'key) 'key)))

(module+ test
  (test-case "a readtable macro recursively reads a sequence and preserves the outer position"
    (define input (open-input-string "(#;skip ![1 2] |a b| . x\\ y)"))
    (port-count-lines! input)
    (define seen '())
    (define table
      (staged:make-readtable #f #\! 'terminating-macro
                             (lambda (c in source line col pos)
                               (staged:read in #:recursive? #t))))
    (define value
      (staged:read input #:readtable table #:next-readtable table #:source 'source
                   #:wrap (lambda (v loc rep)
                            (set! seen (cons (list v loc) seen))
                            v)))
    (check-equal? value '((1 2) |a b| . |x y|))
    (check-equal? (cadar seen) (srcloc 'source 1 0 1 28))
    (check-equal? (cadr (assq '|a b| seen)) (srcloc 'source 1 15 16 5))))
