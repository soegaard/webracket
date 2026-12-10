#lang webracket/base

;; The module's explicit wrapper should return 42.
(displayln (call-with-parameterization (current-parameterization) (lambda () 42)))
