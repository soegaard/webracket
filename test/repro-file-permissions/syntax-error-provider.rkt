#lang webracket/base

(require (only-in racket/private/kw-file [-raise-syntax-error native-raise-syntax-error]))

(displayln
 (with-handlers ([exn:fail:syntax:unbound?
                  (lambda (e) (equal? (exn-message e) "probe: bad syntax"))])
   (native-raise-syntax-error 'probe "bad syntax" #:exn exn:fail:syntax:unbound)
   #f))
