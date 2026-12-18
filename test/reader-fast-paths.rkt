#lang racket/base
(require rackunit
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
