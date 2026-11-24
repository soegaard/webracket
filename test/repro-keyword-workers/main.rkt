#lang webracket/base

(require "open-output.rkt" "call-input.rkt" "library.rkt")

(displayln (list (choose 'first)
                 (choose 'first 'second #:right 'R #:left 'L)
                 (read-via call-with-input-file "/tmp/keyword-worker-input")))
