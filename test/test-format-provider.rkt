;; Full formatting-provider behavior, outside the bootstrap-only basics suite.
;; Run through test-provider-result-tree-runner.rkt with --io-format-provider.

(list
 (list "procedure printing names"
       (let ([out (open-output-string)])
         (fprintf out "~a~n~s~n~v" string string? string-append)
         (equal? (get-output-string out)
                 "#<procedure:string>\n#<procedure:string?>\n#<procedure:string-append>")))
 (list "format provider consumes whitespace after a tilde newline"
       (and (equal? (format "a~\n    b") "ab")
            (equal? (format "a~\r\n\t b") "ab")))
 (list "printf provider writes to the current output port"
       (let ([out (open-output-string)])
         (and (void? (parameterize ([current-output-port out])
                       (printf "value=~a/~s~n" 'ok '(1 2))))
              (equal? (get-output-string out) "value=ok/(1 2)\n"))))
 (list "eprintf provider writes to the current error port"
       (let ([out (open-output-string)])
         (and (void? (parameterize ([current-error-port out])
                       (eprintf "value=~a~n" 42)))
              (equal? (get-output-string out) "value=42\n")))))
