;; Integration coverage requiring both formatting and regexp providers.
;; Run through test-provider-result-tree-runner.rkt.

(list
 (list "format renders regexp values without traps"
       (and (equal? (format "~a" (webracket-literal-regexp "a")) "#rx\"a\"")
            (equal? (format "~a" (webracket-literal-pregexp "a")) "#px\"a\"")
            (equal? (format "~a" (webracket-literal-byte-regexp #"a")) "#rx#\"a\"")
            (equal? (format "~a" (webracket-literal-byte-pregexp #"a")) "#px#\"a\""))))
