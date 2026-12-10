(displayln
 (list (eq? 536870912 536870912)
       (eqv? #"same" #"same")
       (equal? '#hasheq((#"same" . 1)) '#hasheq((#"same" . 1)))))
