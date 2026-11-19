;; Ordinary compilation must not include procedure-debug symbols or probes.
(let ([make-adder (lambda (x) (lambda (y) (+ x y)))])
  ((make-adder 40) 2))
