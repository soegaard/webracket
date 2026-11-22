#lang webracket/base

(define out (open-output-string))
(for ([rx (in-list (list #rx"x" #px"x" #rx#"x" #px#"x"
                         #rx"a\"b\nc" #rx#"a\"b\nc"))])
  (write rx out)
  (newline out))
(unless (equal? (get-output-string out)
                "#rx\"x\"\n#px\"x\"\n#rx#\"x\"\n#px#\"x\"\n#rx\"a\\\"b\\nc\"\n#rx#\"a\\\"b\\nc\"\n")
  (error 'regexp-printing "unexpected output: ~s" (get-output-string out)))

;; The supplied port's handler must remain in control of public write calls.
(define handled-out (open-output-string))
(port-write-handler handled-out
                    (lambda (value port)
                      (write-string "handled:" port)
                      (write-string (object-name value) port)))
(write #rx"custom" handled-out)
(unless (equal? (get-output-string handled-out) "handled:custom")
  (error 'regexp-printing "output-port handler was bypassed"))
(js-log "regexp-printing-ok")
