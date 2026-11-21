#lang racket/base

;;;
;;; web-easy Mock Backend Module
;;;

;; Assemble the public components with the in-memory backend for host and Wasm checks.
;; Export the included component definitions for the shared assertion bodies.

(require (only-in racket/include include/reader)
         racket/match
         racket/path
         racket/string
         (only-in webracket/primitives js-log)
         webracket/define-key
         (for-syntax racket/base))

;; Test-only module entry point: use the same components as `web-easy`,
;; with the in-memory backend so node and event assertions need no browser.
(provide (all-defined-out))

(begin-for-syntax
  ;; read-syntax/skip-first-line : any/c input-port? -> any/c
  ;;   Read a component after its language declaration.
  (define (read-syntax/skip-first-line source in)
    (read-line in)
    (read-syntax source in)))

(include/reader "../../../pkgs/web-easy/observable.rkt"       read-syntax/skip-first-line)
(include/reader "../../../pkgs/web-easy/define-element.rkt"   read-syntax/skip-first-line)
(include/reader "../../../pkgs/web-easy/operator.rkt"         read-syntax/skip-first-line)
(include/reader "../../../pkgs/web-easy/view.rkt"             read-syntax/skip-first-line)
(include/reader "../../../pkgs/web-easy/theme-token.rkt"      read-syntax/skip-first-line)
(include/reader "../../../pkgs/web-easy/backend-dom-like.rkt" read-syntax/skip-first-line)
(include/reader "../../../pkgs/web-easy/renderer.rkt"         read-syntax/skip-first-line)
