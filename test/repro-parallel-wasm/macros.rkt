#lang racket/base
(provide identity-value)
(define-syntax-rule (identity-value value) (let ([generated value]) generated))
