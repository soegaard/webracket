#lang webracket/base
(require (only-in '#%kernel do-raise-syntax-error))
(displayln
 (with-handlers ([exn:fail:syntax? (lambda (e) (equal? (exn-message e) "probe: bad syntax"))])
   (do-raise-syntax-error 'probe exn:fail:syntax 'probe "bad syntax" #f #f '() "")))
