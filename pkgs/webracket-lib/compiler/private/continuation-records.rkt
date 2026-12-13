#lang racket/base

(provide continuation-type continuation-field add-continuation-types)

;; continuation-type : natural? -> symbol?
;;   Use the base record itself for an empty environment.
(define (continuation-type width)
  (vector-ref '#($Continuation $Continuation1 $Continuation2 $Continuation3
                 $Continuation4 $Continuation5) width))

;; continuation-field : natural? -> symbol?
;;   Name the immutable captures in closure conversion order.
(define (continuation-field i)
  (vector-ref '#($free0 $free1 $free2 $free3 $free4) i))

;; add-continuation-types : datum? hash? -> datum?
;;   Extend only the program module after splitting. These types never cross
;;   the runtime boundary. Emit each used nonzero width in stable order.
(define (add-continuation-types program labels)
  (cond
    [(hash-empty? labels) program]
    [else
     (define widths (for/hasheqv ([w (in-hash-values labels)]) (values w #t)))
     (define code '(field $code (ref $ContinuationCode)))
     (append program
             `((type $ContinuationCode (func (param (ref eq) (ref eq)) (result (ref eq))))
               (type $Continuation (sub (struct ,code))))
             (for/list ([w (in-range 1 6)] #:when (hash-ref widths w #f))
               `(type ,(continuation-type w)
                  (sub final $Continuation
                       (struct ,code
                               ,@(for/list ([i (in-range w)])
                                   `(field ,(continuation-field i) (ref eq))))))))]))
