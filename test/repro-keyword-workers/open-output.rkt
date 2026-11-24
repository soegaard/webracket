#lang webracket/base

(define out (open-output-file "/tmp/keyword-worker-output"))
(display "one" out)
(close-output-port out)
(displayln (file-exists? "/tmp/keyword-worker-output"))
