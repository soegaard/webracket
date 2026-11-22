#lang webracket/base

;; Repro: rendering a rejected regexp must not replace the contract error with
;; an unbound-variable error. No explicit printing import supplies `write` here.
(define caught
  (with-handlers ([exn:fail? values])
    (raise-argument-error 'probe "string?" #rx#"x")))
(unless (and (exn:fail:contract? caught)
             (not (exn:fail:contract:variable? caught))
             (equal? (exn-message caught)
                     "probe: contract violation\n  expected: string?\n  given: #rx#\"x\""))
  (error 'byte-regexp-error "unexpected exception: ~s"
         (if (exn? caught) (exn-message caught) caught)))
(js-log "byte-regexp-error-ok")
