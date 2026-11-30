#lang racket/base

(require rackunit
         (prefix-in element: browser/element)
         (prefix-in rect: browser/domrect))

(module+ test
  (test-case "DOMRect created by element can be unwrapped by domrect"
    ;; Original native repro: the duplicate type made unwrap return the struct.
    (define value (element:dom-rect 42))
    (check-equal? (element:dom-rect-unwrap value) 42)
    (check-equal? (rect:dom-rect-unwrap value) 42)
    (check-equal? (rect:dom-rect-raw value) 42))

  (test-case "DOMRect re-exports preserve constructor and accessor identity"
    (check-eq? element:dom-rect rect:dom-rect)
    (check-eq? element:dom-rect-raw rect:dom-rect-raw)
    (check-eq? element:dom-rect-unwrap rect:dom-rect-unwrap)
    (check-eq? element:dom-rect? rect:dom-rect?))

  (test-case "cross-module wrapping is idempotent in both directions"
    (define from-element (element:dom-rect 42))
    (define from-domrect (rect:dom-rect 43))
    (check-eq? (rect:dom-rect-wrap from-element) from-element)
    (check-eq? (element:dom-rect-wrap from-domrect) from-domrect)
    (check-equal? (element:dom-rect-unwrap from-domrect) 43))

  (test-case "every shared constructor and helper has a single owner"
    (for ([name '(dom-element element-unwrap dom-text dom-text-unwrap
                 dom-node dom-node-unwrap dom-attr dom-attr-unwrap
                 dom-node-list html-collection dom-token-list dom-shadow-root
                 dom-animation dom-computed-style-map audio-listener
                 audio-periodic-wave dom-rect dom-rect-list dom-selection
                 media-query-list css-style-declaration media-stream media-source
                 media-keys-info audio-track text-track video-track media-error-info
                 audio-track-list text-track-list video-track-list time-ranges)])
      (check-eq? (dynamic-require 'browser/element name)
                 (dynamic-require 'browser/private/shared-library-structs name)
                 (symbol->string name))))

  (test-case "unrelated structures with the same name remain distinct"
    (struct dom-rect (raw) #:transparent)
    (define value (dom-rect 42))
    (check-eq? (rect:dom-rect-unwrap value) value)
    (check-false (rect:dom-rect? value))))
