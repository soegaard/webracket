;; Unused bindings must still receive the declared number of values.
(displayln (letrec-values ([(x y) 1]) 42))
