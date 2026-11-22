;; Provider-only checks: the error formatter must reach the regexp custom
;; printer without a user-level write import. Keep these out of test-basics.
(define regexp-print-cases
  (list (list "regexp" #rx"x" "#rx\"x\"")
        (list "pregexp" #px"x" "#px\"x\"")
        (list "byte-regexp" #rx#"x" "#rx#\"x\"")
        (list "byte-pregexp" #px#"x" "#px#\"x\"")
        (list "escaped regexp" #rx"a\"b\nc" "#rx\"a\\\"b\\nc\"")
        (list "escaped byte regexp" #rx#"a\"b\nc" "#rx#\"a\\\"b\\nc\"")))

(append
 (for/list ([row (in-list regexp-print-cases)])
   (list (string-append "print " (car row))
         (equal? (format "~s" (cadr row)) (caddr row))))
 (for/list ([row (in-list regexp-print-cases)])
   (list (string-append "contract " (car row))
         (with-handlers ([exn:fail?
                          (lambda (e)
                            (and (exn:fail:contract? e)
                                 (not (exn:fail:contract:variable? e))
                                 (equal? (exn-message e)
                                         (string-append
                                          "probe: contract violation\n  expected: string?\n  given: "
                                          (caddr row)))))])
           (raise-argument-error 'probe "string?" (cadr row))))))
