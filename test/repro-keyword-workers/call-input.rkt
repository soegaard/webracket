#lang webracket/base

(require (only-in '#%kernel [open-output-file kernel-open-output-file]))

(define out (kernel-open-output-file "/tmp/keyword-worker-input" 'binary 'replace))
(display "one" out)
(close-output-port out)
(displayln
 (call-with-input-file "/tmp/keyword-worker-input"
   (lambda (in) (read-string 3 in))))
