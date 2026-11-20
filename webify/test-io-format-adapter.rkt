#lang racket/base

(require rackunit
         "../racket-src/io/format/printf-web.rkt")

;; printf-result : string? (listof any/c) -> string?
;;   Run adapted do-printf into a string port.
(define (printf-result fmt args)
  (define out (open-output-string))
  (do-printf 'adapter-test out fmt args)
  (get-output-string out))

(test-case "adapted do-printf handles core directives"
  (check-equal? (printf-result "value=~a write=~s print=~v~n"
                               (list 42 'ok "hi"))
                "value=42 write=ok print=\"hi\"\n")
  (check-equal? (printf-result "hex=~x oct=~o bin=~b char=~c ~~"
                               (list 255 9 5 #\A))
                "hex=ff oct=11 bin=101 char=A ~"))

(test-case "adapted do-printf handles dot and error directives"
  (check-equal? (printf-result "dot=~.a err=~e"
                               (list "abcdef" '(bad value)))
                "dot=abcdef err='(bad value)"))

(test-case "adapted do-printf preserves custom port handlers"
  (define out   (open-output-string))
  (define calls '())
  (port-display-handler
   out (lambda (value port)
         (set! calls (cons (list 'display value) calls))
         (write-string "DISPLAY" port)
         (void)))
  (port-write-handler
   out (lambda (value port)
         (set! calls (cons (list 'write value) calls))
         (write-string "WRITE" port)
         (void)))
  (port-print-handler
   out (lambda (value port [quote-depth 0]) ; Default: unquoted printing.
         (set! calls (cons (list 'print value quote-depth) calls))
         (write-string "PRINT" port)
         (void)))
  (do-printf 'adapter-test out "~a|~s|~v" '(display-value write-value print-value))
  (check-equal? (get-output-string out) "DISPLAY|WRITE|PRINT")
  (check-equal? (reverse calls)
                '((display display-value) (write write-value) (print print-value 0))))

(test-case "adapted do-printf renders error arguments once in order"
  (define calls '())
  (define message
    (parameterize ([error-print-width 80]
                   [error-value->string-handler
                    (lambda (value width)
                      (set! calls (cons (list value width) calls))
                      (symbol->string value))])
      (with-handlers ([exn:fail:contract? exn-message])
        (printf-result "~a" '(first second))
        #f)))
  (check-equal? message
                "adapter-test: format string requires 1 arguments, given 2; arguments were: first second")
  (check-equal? (reverse calls) '((first 40) (second 40))))

(test-case "adapted do-printf keeps Racket format validation"
  (check-exn #rx"format string requires 2 arguments, given 1"
             (lambda ()
               (printf-result "~a ~s" (list 'only-one))))
  (check-exn #rx"ill-formed pattern string"
             (lambda ()
               (printf-result "~q" '()))))

(module+ main
  (void))
