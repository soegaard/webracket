#lang webracket/base

;;;
;;; Web Easy Workspace Startup Sample
;;;

;; Mount just the existing settings workspace, without a dashboard or the other
;; smoke capsules. Its tabs, forms, summary table, and menu provide a larger
;; interactive sample alongside the minimal counter/input startup sample.

(require (rename-in web-easy [render render/plain] [mount-renderer! mount-renderer!/plain])
         browser/dom
         (only-in racket/format ~a)
         (only-in racket/include include/reader)
         (for-syntax racket/base))

(begin-for-syntax
  ;; read-syntax/skip-first-line : any/c input-port? -> any/c
  ;;   Include the existing workspace body without its language declaration.
  (define (read-syntax/skip-first-line source in)
    (read-line in)
    (read-syntax source in)))

(include/reader "startup-spans.rkt" read-syntax/skip-first-line)
(include/reader "smoke-capsule-parity-workspace.rkt" read-syntax/skip-first-line)

(define root (js-create-element "div"))
(js-set-attribute! root "id" "startup-workspace")
(js-append-child! (js-document-body) root)
(call-with-startup-span
 "globalThis.__webracketStartupProfile.begin('application', 'workspace-setup')"
 (lambda () (parity-workspace-make-page root)))
