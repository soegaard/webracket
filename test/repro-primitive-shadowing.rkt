;; Local functions must retain their meaning when simplification is enabled.
(displayln (let ([+ (lambda (a b) (- a b))]) (+ 7 3)))
(displayln (let ([not (lambda (x) #t)]) (if (not 1) 'yes 'no)))
