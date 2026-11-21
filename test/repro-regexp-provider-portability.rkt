;; A cold regexp-provider cache used to require ../racket/racket/bin/racket
;; and its bootstrap-run.rkt. These operations must compile with installed
;; Racket, the staged sources, and no sibling checkout.
(format "~s"
        (list
         (list "string regexp"
               (equal? (regexp-match (regexp "(a+)") "baa") '("aa" "aa")))
         (list "byte regexp"
               (equal? (regexp-match (byte-regexp #"(a+)") #"baa") '(#"aa" #"aa")))
         (list "pregexp" (regexp-match? (pregexp "(?<=x)y") "xy"))
         (list "byte pregexp" (regexp-match? (byte-pregexp #"(?<=x)y") #"xy"))
         (list "positions"
               (equal? (regexp-match-positions (regexp "a+") "baa") '((1 . 3))))
         (list "replacement"
               (equal? (regexp-replace* (regexp "a") "banana" "X") "bXnXnX"))
         (list "literal identity"
               (let ()
                 (define (get) #rx"a+")
                 (eq? (get) (get))))))
