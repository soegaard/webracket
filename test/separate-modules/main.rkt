#lang webracket/base

(require "counter.rkt")

;; check : any/c symbol? -> void?
;;   Make every semantic failure visible in the host output and status.
(define (check value name)
  (unless value (error name "separate module regression")))

(js-log "main-init")
(check (= current 0) 'initialization)
(define next (advance!))
(check (= current next) 'live-export)
(check (eq? shared (get-shared)) 'identity)
(check (eq? (apply-from-module
             (lambda (value) (set-box! value 'changed) value)
             shared)
            shared)
       'callback-identity)
(check (eq? (unbox (get-shared)) 'changed) 'shared-mutation)
(check (with-handlers ([exn:fail? (lambda (_exn) #t)])
         (fail!)
         #f)
       'cross-module-exception)
(js-log next)
(js-log implementation-value)
(js-log "separate-modules-ok")
