#lang webracket/base

;;;
;;; web-easy Tests
;;;

;; Run the same mock-backend assertions on host Racket and compiled WebRacket.

(require "mock-web-easy.rkt"
         (only-in racket/include include)
         racket/list
         racket/string
         webracket/define-key
         (for-syntax racket/base))

(include "test-web-easy-body.rkt")
(include "test-html-elements-body.rkt")
(displayln "web-easy HTML element tests passed")
