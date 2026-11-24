#lang racket/base
(require (only-in racket/private/kw-file
                  [-call-with-output-file native-output-file]
                  [-copy-file native-copy-file]
                  [-raise-syntax-error native-syntax-error]))
(provide store syntax-probe)

;; store : path-string? -> list?
;;   Exercise native keyword wrappers and exchange permission metadata across modules.
(define (store path)
  (native-output-file path (lambda (out) (display "one" out))
                      #:mode 'binary #:exists 'replace
                      #:permissions #o600 #:replace-permissions? #t)
  (define copy (string-append path ".copy"))
  (native-copy-file path copy #:exists-ok? #t
                    #:permissions #o640 #:replace-permissions? #t)
  (list (call-with-input-file path (lambda (in) (read-string 3 in)))
        (bitwise-and (file-or-directory-permissions path 'bits) #o777)
        (bitwise-and (file-or-directory-permissions copy 'bits) #o777)))

;; syntax-probe : -> boolean?
;;   Exercise the keyword provider's custom-constructor path after publication.
(define (syntax-probe)
  (with-handlers ([exn:fail:syntax:unbound?
                   (lambda (e) (and (equal? (exn-message e) "probe: bad syntax")
                                    (null? (exn:fail:syntax-exprs e))))])
    (native-syntax-error 'probe "bad syntax" #:exn exn:fail:syntax:unbound)))
