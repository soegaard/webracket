#lang webracket/base

;; Original DOM startup repro: import the provider without performing DOM work.
(require (only-in webracket/unsafe/dom js-document))
(displayln (list 'dom-startup-ok (procedure? js-document)))
