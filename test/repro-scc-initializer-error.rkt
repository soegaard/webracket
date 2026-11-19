;; An unused initializer must still report its contract error.
(displayln (letrec ([unused (+ #f 1)]) 42))
