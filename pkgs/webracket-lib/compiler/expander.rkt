#lang racket/base
(provide topexpand
         make-webracket-namespace
         call-with-webracket-expansion-batch)

(require syntax/toplevel
         racket/path
         racket/pretty
         racket/runtime-path)

(define-runtime-path package-parent "../..")

(struct expansion-batch (owner [donor #:mutable]))
(define current-expansion-batch (make-parameter #f))

;; call-with-webracket-expansion-batch : (-> any) -> any
;;   Reuse language declarations within one trusted, single-threaded build batch.
(define (call-with-webracket-expansion-batch thunk)
  (parameterize ([current-expansion-batch (expansion-batch (current-thread) #f)])
    (thunk)))

;; prepare-namespace : (or/c #f expansion-batch?) -> namespace?
;;   Import the language into a fresh registry, visiting its macros anew.
(define (prepare-namespace batch)
  (define ns    (make-base-empty-namespace))
  (define donor (and batch (expansion-batch-donor batch)))
  (parameterize ([current-namespace ns]
                 [current-library-collection-paths
                  (cons (simplify-path package-parent)
                        (current-library-collection-paths))])
    (namespace-require '(for-syntax racket/base))
    (when donor
      (namespace-attach-module-declaration donor 'webracket ns))
    (namespace-require 'webracket)
    (when (and batch (not donor))
      ;; Snapshot before expanding user syntax. Never keep a program namespace
      ;; or share its initialized language bindings via namespace-attach-module.
      (define private (make-base-empty-namespace))
      (namespace-attach-module-declaration ns 'webracket private)
      (set-expansion-batch-donor! batch private)))
  ns)

;; make-webracket-namespace : -> namespace?
;;   Keep ordinary compilations and inherited child threads independent.
(define (make-webracket-namespace)
  (define batch (current-expansion-batch))
  (prepare-namespace (and batch (eq? (current-thread) (expansion-batch-owner batch)) batch)))

; Notes:
;  Disabling `eval-jit-enabled` affects the expansion.
;  Unless disabled, `reverse` becomes `alt-reverse`.
(define (topexpand top-level-form-stx)
  #;(pretty-write (syntax->datum top-level-form-stx))
  
  #;(unless (syntax? top-level-form-stx)
      (set! top-level-form-stx (datum->syntax #f top-level-form-stx)))
  
  (parameterize ([current-namespace (make-webracket-namespace)]
                 [eval-jit-enabled  #f])
    ; Since `current-namespace` is set to `(make-webracket-namespace)`
    ; the `webracket` module is available.
    (expand-top-level-with-compile-time-evals
     (namespace-syntax-introduce top-level-form-stx))
    #;(expand top-level-form-stx)
    ))


;; Notes

; We are using `expand-top-level-with-compile-time-evals` instead of
; plain `expand`.
;
; Compare the expansion of:
;     (let () (struct foo (x y)) (foo 11 22))
; to  (begin  (struct foo (x y)) (foo 11 22)).
;
; With `expand` the call `(foo 11 22)`
; expands to             `(#%app (#%top . pos) '11 '22)`.
; However, the name `pos` it not bound to the structure constructor.
; Instead it is bound to syntax that will expand into
; the constructor (a little simplified).
;
; With `expand-top-level-with-compile-time-evals` the call expands into a
; a call to (renamed) a pos bound to the proper constructor.

(module+ test
  (require rackunit)

  (test-case "a batch retains only the language declarations"
    (check-false (current-expansion-batch))
    (call-with-webracket-expansion-batch
     (lambda ()
       (define a (make-webracket-namespace))
       (define donor (expansion-batch-donor (current-expansion-batch)))
       (check-true (namespace? donor))
       (eval '(define-syntax-rule (m v) (+ v 1)) a)
       (check-equal? (eval '(m 10) a) 11)
       (define b (make-webracket-namespace))
       (check-eq? (expansion-batch-donor (current-expansion-batch)) donor)
       (check-not-eq? (namespace-module-registry a) (namespace-module-registry b))
       (check-exn exn:fail? (lambda () (eval '(m 10) b)))
       (eval '(define-syntax-rule (m v) (- v 1)) b)
       (check-equal? (eval '(m 10) b) 9)
       (check-equal? (eval '(m 10) a) 11)
       ;; This parameter is allocated by the WebRacket primitives module.
       (check-not-eq? (eval 'load-on-demand-enabled a) (eval 'load-on-demand-enabled b))))
    (check-false (current-expansion-batch)))

  (test-case "language macro state is local to one expansion"
    (call-with-webracket-expansion-batch
     (lambda ()
       (for ([_ (in-range 3)])
         (parameterize ([current-namespace (make-webracket-namespace)])
           ;; Expand one step to observe the language macro without reading the file.
           (define form (namespace-syntax-introduce (datum->syntax #f '(include-lib define))))
           (check-eq? (car (syntax->datum (expand-once form))) 'include/reader)
           (check-equal? (syntax->datum (expand-once form)) '(void))))))))

(module+ test
  (test-case "a required module has fresh transformer and runtime state after an expansion error"
    (call-with-webracket-expansion-batch
     (lambda ()
       (for ([i (in-range 2)])
         (when (= i 1)
           (check-exn exn:fail:syntax?
                      (lambda ()
                        (topexpand (datum->syntax #f '(begin (define-syntax-rule (m v) v) (m)))))))
         (parameterize ([current-namespace (make-webracket-namespace)])
           (eval '(module counter racket/base
                    (require (for-syntax racket/base))
                    (provide tick state)
                    (define state (box 0))
                    (begin-for-syntax (define n 0))
                    (define-syntax (tick stx)
                      (set! n (add1 n))
                      (datum->syntax stx n))))
           (namespace-require ''counter)
           (check-equal? (eval '(list (tick) (tick) (unbox state))) '(1 2 0))
           (eval '(set-box! state 99))))))))
