#lang webracket/base

;;;
;;; Startup Benchmark Spans
;;;

;; Included by the two startup fixtures. These wrappers leave the production
;; renderer unchanged and collect detailed spans only when loader profiling is on.
;; render                 Separate view construction from DOM tree construction.
;; mount-renderer!        Measure attachment to the live document.
;; call-with-startup-span Measure one synchronous benchmark operation.

(require (only-in browser/dom [js-eval profile:js-eval] [js-truthy? profile:js-truthy?]))

(define startup-profile-enabled?
  (profile:js-truthy? (profile:js-eval "globalThis.__webracketStartupProfile")))

;; call-with-startup-span : string? (-> any) -> any
;;   Run a thunk with a trusted, literal JavaScript span opener from this fixture.
(define (call-with-startup-span opener thunk)
  (cond
    [startup-profile-enabled?
     (define completed? #f)
     (dynamic-wind
       (lambda () (profile:js-eval opener) (void))
       (lambda () (begin0 (thunk) (set! completed? #t)))
       (lambda ()
         (profile:js-eval (if completed?
                      "globalThis.__webracketStartupProfile.end()"
                      "globalThis.__webracketStartupProfile.end(undefined, 'error')"))
         (void)))]
    [else (thunk)]))

(define-syntax-rule (render view-expression)
  (let ([view (call-with-startup-span
               "globalThis.__webracketStartupProfile.begin('render', 'view-construction')"
               (lambda () view-expression))])
    (call-with-startup-span
     "globalThis.__webracketStartupProfile.begin('render', 'tree-construction')"
     (lambda () (render/plain view)))))

;; mount-renderer! : renderer? [any/c] -> void?
;;   Mount the renderer; the optional container defaults to the backend's root.
(define (mount-renderer! renderer [container #f])
  (call-with-startup-span
   "globalThis.__webracketStartupProfile.begin('render', 'mount')"
   (lambda ()
     (cond [container (mount-renderer!/plain renderer container)]
           [else (mount-renderer!/plain renderer)]))))
