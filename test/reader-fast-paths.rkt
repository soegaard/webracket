#lang racket/base
(require rackunit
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
