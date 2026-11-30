#lang webracket/base

(require "library.rkt"
         browser/element
         browser/range
         (prefix-in rect: browser/domrect)
         (prefix-in shared: browser/private/shared-library-structs)
         (only-in webracket/primitives external?)
         (only-in webracket/unsafe/standard js-eval js-finite?))

(define assertions 0)

;; check : any/c symbol? -> void?
;;   Count successful assertions and expose a failed assertion in the browser.
(define (check value label)
  (unless value (error 'domrect-wrappers (symbol->string label)))
  (set! assertions (add1 assertions)))

;; check-rectangle : any/c -> void?
;;   Verify wrapper ownership and every coordinate using an independent JS object.
(define (check-rectangle value)
  (check (dom-rect? value) 'element-predicate)
  (check (rect:dom-rect? value) 'accessor-predicate)
  (check (external? (rect:dom-rect-unwrap value)) 'unwrap-external)
  (check (eq? (rect:dom-rect-wrap value) value) 'wrap-idempotent)
  (for ([get (list rect:dom-rect-left rect:dom-rect-top rect:dom-rect-width rect:dom-rect-height)])
    (check (js-finite? (get value)) 'finite-coordinate)
    (check (= (get value) (get (rect:dom-rect-unwrap value))) 'raw-coordinate)))

(check (eq? dom-rect rect:dom-rect) 'constructor-identity)
(check (eq? dom-rect-raw rect:dom-rect-raw) 'accessor-identity)
(check (eq? dom-rect-unwrap rect:dom-rect-unwrap) 'unwrap-identity)
(check (eq? dom-rect? rect:dom-rect?) 'predicate-identity)
(define-values (stage rectangle) (make-fixture-rectangle))
(check-rectangle rectangle)
(check (= (rect:dom-rect-left rectangle) 10.0) 'left)
(check (= (rect:dom-rect-top rectangle) 20.0) 'top)
(check (= (rect:dom-rect-width rectangle) (rectangle-width)) 'width)
(check (= (rect:dom-rect-height rectangle) 40.0) 'height)
(define raw (rect:dom-rect-unwrap rectangle))
(define from-accessor (rect:dom-rect raw))
(check (dom-rect? from-accessor) 'reverse-predicate)
(check (eq? (dom-rect-wrap from-accessor) from-accessor) 'reverse-wrap)
(check (eq? (dom-rect-raw from-accessor) raw) 'reverse-raw)
(check (eq? (rect:dom-rect-unwrap raw) raw) 'raw-pass-through)
(check (= (rect:dom-rect-width (js-eval "({left:1.25,top:2.5,width:3.75,height:4.5})")) 3.75)
       'plain-external)

(define clients (element-get-client-rects stage))
(check (= (dom-rect-list-length clients) 1) 'element-client-count)
(check-rectangle (dom-rect-list-item clients 0))
(define range (document-create-range))
(range-select-node-contents! range stage)
(check-rectangle (range-get-bounding-client-rect range))
(define range-clients (range-get-client-rects range))
(check (> (vector-length range-clients) 0) 'range-client-count)
(check-rectangle (vector-ref range-clients 0))

;; Preserve public host-value validation and internal recognition of malformed
;; node wrappers. A public predicate alone would let these reach the FFI.
(for ([nullish (list #f (js-eval "null") (js-eval "undefined"))])
  (check (not (rect:dom-rect-wrap nullish)) 'nullish-wrap)
  (check (not (rect:dom-rect? (rect:dom-rect nullish))) 'nullish-predicate)
  (for ([make-wrapper (list dom-node dom-element dom-text dom-attr)])
    (define bad (make-wrapper nullish))
    (check (shared:shared-dom-node-wrapper? bad) 'internal-node-predicate)
    (check (with-handlers ([exn:fail:contract?
                           (lambda (error)
                             (define message (exn-message error))
                             (define prefix "append-child!: contract violation")
                             (and (>= (string-length message) (string-length prefix))
                                  (string=? (substring message 0 (string-length prefix)) prefix)))])
             (append-child! stage bad)
             #f)
           'malformed-node-error)))

(displayln (list 'domrect-wrappers-ok assertions (rect:dom-rect-width rectangle)))
