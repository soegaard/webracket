;; Compile with --no-stdlib --no-io-format-provider --expander-read-syntax-provider.
;; A cold provider cache used to require a sibling Racket source checkout.
(define input (open-input-string "(1 2)\n#(a b)\n\"λ\"" 'syntax-src))
(define count-lines-result (port-count-lines! input))
(define s1 (webify-expander-read-syntax 'syntax-src input))
(define s2 (webify-expander-read-syntax 'syntax-src input))
(define s3 (webify-expander-read-syntax 'syntax-src input))
;; location : any/c -> list?
;;   Collect the source coordinates through the private provider aliases.
(define (location stx)
  (list (webify-expander-syntax-source stx)
        (webify-expander-syntax-line stx)
        (webify-expander-syntax-column stx)
        (webify-expander-syntax-position stx)))
(define other (open-input-string "[1] {2}"))
(format "~s"
        (list
         (list "list" (equal? (webify-expander-syntax->datum s1) '(1 2)))
         (list "vector" (equal? (webify-expander-syntax->datum s2) '#(a b)))
         (list "unicode" (equal? (webify-expander-syntax->datum s3) "λ"))
         (list "first location" (equal? (location s1) '(syntax-src 1 0 1)))
         (list "second location" (equal? (location s2) '(syntax-src 2 0 7)))
         (list "third location" (equal? (location s3) '(syntax-src 3 0 14)))
         (list "eof" (eof-object? (webify-expander-read-syntax 'syntax-src input)))
         (list "second port and square brackets"
               (equal? (webify-expander-syntax->datum
                        (webify-expander-read-syntax 'other other)) '(1)))
         (list "curly brackets"
               (equal? (webify-expander-syntax->datum
                        (webify-expander-read-syntax 'other other)) '(2)))
         (list "recursive reader"
               (= (webify-expander-syntax->datum
                   (webify-expander-read-syntax/recursive 'recursive (open-input-string "9"))) 9))))
