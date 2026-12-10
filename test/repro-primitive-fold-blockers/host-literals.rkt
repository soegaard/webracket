#lang racket/base

;; Supply real host objects through the syntax API, as a macro can.
(require racket/file racket/fixnum racket/port racket/runtime-path racket/system
         (only-in "../../pkgs/webracket-lib/compiler/assembler.rkt" run)
         (only-in "../../pkgs/webracket-lib/compiler/compiler.rkt" comp)
         (only-in "../../pkgs/webracket-lib/compiler/private/parameters.rkt" current-enable-simplify?))

(provide observe-host-literal-folds)
(define-runtime-path local-root "../../local")

;; finished-subprocess : -> subprocess?
;;   Obtain the host process value and close all its pipes.
(define (finished-subprocess)
  (define-values (child out in err)
    (subprocess #f #f #f (find-system-path 'exec-file) "-e" "(void)"))
  (close-output-port in)
  (subprocess-wait child)
  (close-input-port out)
  (close-input-port err)
  child)

;; observe-host-literal-folds : -> list?
;;   Return compilation errors or actual Wasm output for each source and mode.
(define (observe-host-literal-folds)
  (define forms
    (list (list 'fxvector? (fxvector 1 2))
          (list 'chaperone? (chaperone-procedure (lambda () 1) (lambda () (values))))
          (list 'continuation? (let/ec resume resume))
          (list 'subprocess? (finished-subprocess))))
  (define dest (make-temporary-file "host-fold-literals-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (for*/list ([form (in-list forms)] [simplify? '(#f #t)])
        (define name (car form))
        (define input (cadr form))
        (define source (datum->syntax #f `(displayln (,name (quote ,input)))))
        (define compilation
          (with-handlers ([exn:fail? exn-message])
            (parameterize ([current-directory dest] [current-enable-simplify? simplify?])
              (comp source))))
        (list name simplify?
              (cond
                [(string? compilation) (list 'compile-error compilation)]
                [else
                 (parameterize ([current-directory dest])
                   (list 'wasm
                         (with-output-to-string
                           (lambda ()
                             (unless (zero? (run compilation))
                               (error 'host-fold-literals "Wasm execution failed for ~a" name))))))]))))
    (lambda () (delete-directory/files dest))))

(module+ main
  (for ([row (in-list (observe-host-literal-folds))])
    (writeln row)))
