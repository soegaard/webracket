#lang webracket/base

;; Select the installed exception-handler helpers for the prepared runtime.
;; The profile body is never linked into an application.
(with-handlers ([exn:fail? (lambda (_exn) (void))]) (void))
