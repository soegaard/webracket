;; Combining the exact constants must not change rounding across an inexact operand.
(displayln (+ 10000000000000000
              (begin (display 'evaluated) -10000000000000000.0)
              1))
