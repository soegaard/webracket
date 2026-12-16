#lang racket/base

(require racket/cmdline racket/file racket/match)

(provide write-r7rs-program)

;; Keep the dialect local to the benchmark. A top-level redefinition of if
;; interferes with WebRacket's generated provider code.
(define r7rs-if
  '(define-syntax if
     (syntax-rules ()
       [(_ test consequent) (when test consequent)]
       [(_ test consequent alternate) (cond [test consequent] [else alternate])])))

;; write-preamble : symbol? -> void?
;;   Bind the timer's helpers and open the benchmark's local scope.
(define (write-preamble language)
  (printf "#lang ~a\n" language)
  (for-each writeln
            '((define flush-output-port flush-output)
              (define (jiffies-per-second) 1000)
              (define current-jiffy current-milliseconds)
              (define (current-second) (/ (current-inexact-milliseconds) 1000.0))
              (define inexact exact->inexact)
              (define exact inexact->exact)))
  (writeln `(define (this-scheme-implementation-name) ,(symbol->string language)))
  (when (eq? language 'webracket)
    (writeln '(define (write v [port (current-output-port)])
                (display (format "~s" v) port))))
  (printf "(let () ~s\n" r7rs-if)
  ;; Preserve direct primitive calls as well as first-class references.
  ;; The suite uses unary conversions only. Racket's optional replacement
  ;; argument precedes the slice indices, unlike R7RS.
  (for ([binding '((make-bytevector     make-bytes)
                   (bytevector-u8-set!  bytes-set!)
                   (utf8->string        bytes->string/utf-8)
                   (string->utf8        string->bytes/utf-8))])
    (match-define (list name primitive) binding)
    (writeln `(define-syntax ,name
                (syntax-id-rules ()
                  [(_ . args) (,primitive . args)]
                  [_ ,primitive])))))

;; without-import : bytes? -> bytes?
;;   Remove only the leading Scheme import, preserving comments and body bytes.
(define (without-import source)
  (define in (open-input-bytes source))
  ;; Without line counting, syntax positions on a byte port count bytes.
  (define form (read-syntax #f in))
  (match (and (syntax? form) (syntax->datum form))
    [(list 'import (list 'scheme _) ..1)
     (bytes-append (subbytes source 0 (sub1 (syntax-position form)))
                   (subbytes source (file-position in)))]
    [_ (error 'without-import "expected an initial R7RS import")]))

;; write-r7rs-program : path-string? string? symbol? -> void?
;;   Emit a standalone compatibility check using the upstream input and driver.
(define (write-r7rs-program root name language)
  (define src (build-path root "src"))
  (define body (without-import (file->bytes (build-path src (string-append name ".scm")))))
  (define input (file->string (build-path root "inputs" (string-append name ".input"))))
  (write-preamble language)
  (write-bytes body)
  (newline)
  (write-bytes (file->bytes (build-path src "common.scm")))
  (printf "\n(parameterize ([current-input-port (open-input-string ~s)])\n" input)
  (write-bytes (file->bytes (build-path src "common-postlude.scm")))
  (displayln "))"))

(module+ main
  (define language 'webracket)
  (command-line
   #:once-each
   [("--racket") "Generate a racket/base program" (set! language 'racket/base)]
   #:args (root name)
   (write-r7rs-program root name language)))

(module+ test
  (require racket/port rackunit)
  (check-equal? (without-import #"; \316\273\n(import (scheme base) (scheme time))\n(if x (f))\n")
                #"; \316\273\n\n(if x (f))\n")
  (check-exn exn:fail? (lambda () (without-import #"(define x 1)\n(import (scheme base))")))
  (for ([language '(racket/base webracket)])
    (define prefix (with-output-to-string (lambda () (write-preamble language))))
    ;; evaluate : datum -> any
    ;;   Exercise the emitted forms in a fresh namespace, skipping the language line.
    (define (evaluate expr)
      (define in (open-input-string (format "~a~s)" prefix expr)))
      (read-line in)
      (parameterize ([current-namespace (make-base-namespace)])
        (eval `(begin ,@(port->list read in)))))
    (check-true (void? (evaluate '(if #f (error "unreachable")))))
    (check-equal?
     (evaluate '(let ([bv (make-bytevector 3 0)])
                  (bytevector-u8-set! bv 1 195)
                  (bytevector-u8-set! bv 2 169)
                  ((lambda (decode encode)
                     (define s (decode bv))
                     (list s (encode s)))
                   utf8->string string->utf8)))
     (list (string #\nul #\é) (bytes 0 195 169)))
    (check-equal? (evaluate '(utf8->string (make-bytevector 0))) "")
    (check-equal? (evaluate '(let ([n 0])
                               (if (begin (set! n (add1 n)) n)
                                   (set! n (+ n 10)))
                               n))
                  11)
    (check-equal? (evaluate '(if #f (error "unreachable") 42)) 42)
    (check-equal? (evaluate '(let ([when #f] [cond #f] [else #f])
                               (if 0 (if #t 7) (error "unreachable"))))
                  7)
    (check-exn exn:fail:syntax? (lambda () (evaluate '(if #t 1 2 3))))))
