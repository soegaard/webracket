#lang webracket/base
(require (only-in webracket/primitives normalize-path find-relative-path))

(displayln (list (procedure? normalize-path) (procedure-arity find-relative-path)))
(displayln (path->string (find-relative-path "/a" "/a/b")))
