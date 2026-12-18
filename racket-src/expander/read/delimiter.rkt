#lang racket/base
(require "config.rkt"
         "readtable.rkt"
         "parameter.rkt"
         (only-in "webracket-fast.rkt" fixed-delimiter?))

(provide readtable-char-delimiter?
         char-delimiter?)

(define (readtable-char-delimiter? rt c config)
  (define dc (or (and rt
                      (hash-ref (readtable-delimiter-ht rt) c #f)) ; #f => default for `c`
                 c))
  (cond
   [(eq? dc 'no-delimit) #f]
   [(not (char? dc)) #t]
   ;; WebRacket keeps the dynamic dot rule separate from the fixed table.
   [(char=? dc #\.) (check-parameter read-cdot config)]
   [else (fixed-delimiter? dc)]))

(define (char-delimiter? c config)
  (readtable-char-delimiter? (read-config-readtable config) c config))
