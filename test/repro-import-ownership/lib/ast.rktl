#lang racket/base
(provide relation relation-operator relation-left relation-right)
(struct relation (operator left right) #:transparent)
