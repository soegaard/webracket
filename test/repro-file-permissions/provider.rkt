#lang webracket/base
(require (only-in racket/private/kw-file
                  [-call-with-output-file native-output-file]))

(displayln (procedure? native-output-file))
