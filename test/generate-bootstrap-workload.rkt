;;; Generate a scalable startup workload to compare retaining closures with
;;; invoking them. For example, call mode with three closures sums their results
;;; to 6, while retain mode leaves the same three closures uncalled.

#lang racket/base

(require racket/cmdline
         racket/file)

;; write-module : path? (output-port? -> void?) -> void?
;;   Write a WebRacket module that also runs under native Racket.
(define (write-module path write-body)
  (call-with-output-file path
    (lambda (out)
      (displayln "#lang webracket/base" out)
      (write-body out))
    #:exists 'truncate/replace))

;; write-provider : path? -> void?
;;   Create a sibling module whose constant and mutable state cross the module boundary.
(define (write-provider path)
  (write-module
   path
   (lambda (out)
     (displayln
      #<<RKT
(provide provider-constant provider-started? record-step! steps)

(define provider-constant '#(bootstrap-shared "bootstrap-shared"))
(define next-step -1)

(define (record-step! index)
  (define in-order? (= index next-step))
  (set! next-step (add1 next-step))
  in-order?)

(define (steps) next-step)
(define provider-started? (record-step! -1))
RKT
      out))))

;; write-program : path? exact-nonnegative-integer? boolean? -> void?
;;   Emit distinct constants and retained closures with an optional invocation loop.
(define (write-program path count call?)
  (write-module
   path
   (lambda (out)
     (displayln
      #<<RKT
(require "bootstrap-provider.rkt"
         (only-in racket/math nan?))

(provide retained)
(define provider-alias provider-constant)
(define all-in-order? provider-started?)
RKT
      out)
     (writeln `(define retained (make-vector ,count #f)) out)
     (for ([index (in-range count)])
       (define text (format "bootstrap-token-~a" index))
       (define token (string->symbol text))
       (define payload (string->symbol (format "bootstrap-payload-~a" index)))
       (define closure (string->symbol (format "bootstrap-closure-~a" index)))
       (writeln `(define ,payload '#(,token ,text ,index #(bootstrap-shared ,token))) out)
       (writeln `(define (,closure) (add1 (vector-ref ,payload 2))) out)
       (writeln `(vector-set! retained ,index ,closure) out)
       (writeln
        `(set! all-in-order?
               (and (record-step! ,index)
                    (eq? (vector-ref ,payload 0)
                         (string->symbol (vector-ref ,payload 1)))
                    (eq? (vector-ref (vector-ref ,payload 3) 0)
                         (vector-ref provider-constant 0))
                    (eq? (vector-ref (vector-ref ,payload 3) 1)
                         (vector-ref ,payload 0))
                    (immutable? ,payload)
                    all-in-order?))
        out))
     (writeln
      `(define invocation-total
         ,(if call?
              '(let loop ([index 0] [total 0])
                 (if (= index (vector-length retained))
                     total
                     (loop (add1 index) (+ total ((vector-ref retained index))))))
              0))
      out)
     (writeln
      `(writeln
        (list 'bootstrap-workload
              (steps)
              (vector-length retained)
              all-in-order?
              (eq? provider-alias provider-constant)
              (eq? (vector-ref provider-constant 0)
                   (string->symbol (vector-ref provider-alias 1)))
              (nan? +nan.0)
              ,(if (zero? count)
                   #t
                   `(eq? (object-name (vector-ref retained ,(sub1 count)))
                         ',(string->symbol (format "bootstrap-closure-~a" (sub1 count)))))
              invocation-total))
      out))))

(module+ main
  (command-line
   #:program "generate-bootstrap-workload"
   #:args (output-dir count-arg mode)
   (define count (string->number count-arg))
   (unless (exact-nonnegative-integer? count)
     (raise-user-error 'generate-bootstrap-workload "expected a nonnegative workload size"))
   (unless (member mode '("retain" "call"))
     (raise-user-error 'generate-bootstrap-workload "expected retain or call"))
   (define call? (equal? mode "call"))
   (make-directory* output-dir)
   (write-provider (build-path output-dir "bootstrap-provider.rkt"))
   (write-program (build-path output-dir "bootstrap-program.rkt") count call?)
   (call-with-output-file (build-path output-dir "expected.txt")
     (lambda (out)
       (writeln (list 'bootstrap-workload
                      count count #t #t #t #t #t
                      (if call? (quotient (* count (add1 count)) 2) 0))
                out))
     #:exists 'truncate/replace)))
