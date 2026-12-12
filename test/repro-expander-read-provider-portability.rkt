;; Compile with --no-stdlib --no-io-format-provider --expander-read-provider.
;; A cold provider cache used to require a sibling Racket source checkout.
(define input (open-input-string "(1 2) 42"))

(format "~s"
        (list
         (list "list" (equal? (read input) '(1 2)))
         (list "number" (= (read input) 42))
         (list "eof" (eof-object? (read input)))
         (list "current input port"
               (parameterize ([current-input-port (open-input-string "17")])
                 (and (equal? (procedure-arity read) '(0 1))
                      (= (read) 17)
                      (eof-object? (read)))))
         (list "number conversion" (= (string->number "#x2a") 42))
         (list "unicode string" (equal? (read (open-input-string "\"λ\"")) "λ"))
         (list "vector" (equal? (read (open-input-string "#(a b)")) '#(a b)))
         (list "hash" (= (hash-ref (read (open-input-string "#hash((a . 41))")) 'a) 41))
         (list "regexp" (regexp-match? (read (open-input-string "#rx\"a+\"")) "cat"))
         (list "parameter initialization"
               (and (not (current-readtable)) (read-accept-dot) (not (read-accept-reader))))
         (list "parameter mutation"
               (let ([old (read-accept-dot)])
                 (read-accept-dot #f)
                 (define disabled? (not (read-accept-dot)))
                 (read-accept-dot old)
                 (and disabled? (read-accept-dot))))))
