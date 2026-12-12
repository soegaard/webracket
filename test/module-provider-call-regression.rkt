#lang racket/base

(require rackunit racket/file racket/runtime-path
         (only-in "primitive-dispatch-regression.rkt" check-program!))

(define-runtime-path local-root "../local")
(define-runtime-path path-repro "repro-find-relative-path-provider.rkt")
(define-runtime-path read-repro "repro-read-default-port.rkt")

(define combined-template
  #<<RKT
#lang webracket/base
(require (only-in webracket/primitives normalize-path find-relative-path read catch)
         (only-in (file ~s) [find-relative-path user-relative]))

(displayln (list (procedure? normalize-path) (procedure-arity find-relative-path) (procedure-arity read)))
(define base (string->path "/a"))
(define child (string->path "/a/b"))
(define other (string->path "/b/c"))
(displayln (map path->string
                (list (find-relative-path base child)
                      (find-relative-path base other #t)
                      (find-relative-path base base #f #f)
                      (find-relative-path base child #f #t #f))))
(displayln (map (lambda (args) (path->string (apply find-relative-path args)))
                (list (list base child) (list base other #t)
                      (list base base #f #f) (list base child #f #t #f))))
(displayln (list (procedure-arity user-relative) (user-relative 'ok)))

(define explicit (open-input-string "27 28"))
(parameterize ([current-input-port (open-input-string "17 18")])
  (displayln (list (read) (read explicit)
                   (apply read '()) (apply read (list explicit))
                   (eof-object? (read)) (eof-object? (read explicit)))))

;; call-error : (-> any) -> any
;;   Return the exception kind for an invalid call.
(define (call-error thunk)
  (catch exn:fail:contract?
         (lambda (e) (if (exn:fail:contract:arity? e) 'arity 'contract))
         thunk))
(displayln (list (call-error (lambda () (apply find-relative-path (list base))))
                 (call-error (lambda () (apply find-relative-path (list base child #f #t #f #f))))
                 (call-error (lambda () (apply read (list explicit explicit))))
                 (call-error (lambda () (read #f)))))
RKT
  )

(module+ test
  (define work (make-temporary-file "module-provider-call-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (define user-path (build-path work "user-path.rkt"))
      (define combined (format combined-template (path->string user-path)))
      (display-to-file (string-append "#lang racket/base\n"
                                      "(provide find-relative-path)\n"
                                      "(define (find-relative-path x) (list 'user-path x))\n")
                       user-path)
      (for* ([runtime '("--no-split-runtime" "--split-runtime")] [simplify? '(#f #t)])
        (define mode (format "~a simplify=~a" runtime simplify?))
        (define options (append (list runtime "--runtime-provider-cache-dir" (build-path work "cache"))
                                (if simplify? '("--enable-simplify") '())))
        (test-case (format "find-relative-path with normalize-path ~a" mode)
          (check-program! mode (file->string path-repro) '((#t (2 3 4 5)) "b") options))
        (test-case (format "read from the current input port ~a" mode)
          (check-program! mode (file->string read-repro) '((0 1) 17) options))
        (test-case (format "path and reader providers together ~a" mode)
          (check-program! mode combined
                          '((#t (2 3 4 5) (0 1))
                            ("b" "/b/c" "." "b") ("b" "/b/c" "." "b") (1 (user-path ok))
                            (17 27 18 28 #t #t) (arity arity arity contract))
                          options))))
    (lambda () (delete-directory/files work))))
