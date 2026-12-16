#lang racket/base
(provide topexpand
         make-webracket-namespace
         call-with-webracket-expansion-batch)

(require syntax/toplevel
         racket/path
         racket/pretty
         racket/runtime-path)

(define-runtime-path package-parent "../..")

(struct expansion-batch (context [donor #:mutable] [dependencies #:mutable]))
(define current-expansion-batch (make-parameter #f))

;; expansion-context : -> list?
;;   Keep a declaration snapshot local to one worker and resolution environment.
(define (expansion-context)
  (list (current-thread) (current-custodian) (current-security-guard)
        (current-code-inspector) (current-compile) (current-eval)
        (current-load) (current-load/use-compiled) (current-module-name-resolver)
        (current-library-collection-paths) (current-library-collection-links)
        (current-compiled-file-roots) (use-compiled-file-paths) (use-compiled-file-check)
        (current-directory) (current-load-relative-directory)
        (namespace-base-phase (current-namespace))))

;; Keep callers that install their own resolution hooks on the ordinary path.
(define host-resolver (current-module-name-resolver))
(define host-loader   (current-load/use-compiled))
(define host-load     (current-load))

;; call-with-webracket-expansion-batch : (-> any) -> any
;;   Opt in only for a trusted batch with a fixed installation and loader.
;;   Start a new batch for changes to collection layout or resolver policy.
(define (call-with-webracket-expansion-batch thunk)
  (define batch
    (and (eq? host-resolver (current-module-name-resolver))
         (eq? host-loader (current-load/use-compiled))
         (eq? host-load (current-load))
         (expansion-batch (expansion-context) #f #f)))
  (parameterize ([current-expansion-batch batch])
    (thunk)))

;; dependency-stamp : path? -> (or/c #f vector?)
;;   Detect edits and replacements even when byte length and mtime agree.
(define (dependency-stamp path)
  (with-handlers ([exn:fail:filesystem? (lambda (_) #f)])
    (define info (file-or-directory-stat path))
    (vector (hash-ref info 'device-id) (hash-ref info 'inode) (hash-ref info 'size)
            (hash-ref info 'change-time-nanoseconds) (hash-ref info 'modify-time-nanoseconds))))

;; dependencies-current? : hash? -> boolean?
;;   Refuse to reuse a partial snapshot or a changed source or bytecode file.
(define (dependencies-current? files)
  (and (positive? (hash-count files))
       (for/and ([(path stamp) (in-hash files)])
         (and stamp (equal? stamp (dependency-stamp path))))))

;; discard-donor! : expansion-batch? -> void?
;;   Invalidate the registry together with its dependency snapshot.
(define (discard-donor! batch)
  (set-expansion-batch-donor! batch #f)
  (set-expansion-batch-dependencies! batch #f))

;; attach-declarations? : namespace? namespace? -> boolean?
;;   A conflicting declaration can leave a partially populated destination.
;;   Only handle failure of attachment, never retry imports or user expansion.
(define (attach-declarations? from to)
  (with-handlers ([exn:fail:contract? (lambda (_) #f)])
    (namespace-attach-module-declaration from 'webracket to)
    #t))

;; import-and-record! : expansion-batch? namespace? -> void?
;;   Observe source paths and actual loader inputs only during the language import.
(define (import-and-record! batch ns)
  (define files (make-hash))
  ;; observe : procedure? -> procedure?
  ;;   Record the first version seen before delegating to the original loader.
  (define (observe load)
    (lambda (path expected)
      (hash-ref! files path (lambda () (dependency-stamp path)))
      (load path expected)))
  (parameterize ([current-load/use-compiled (observe (current-load/use-compiled))]
                 [current-load (observe (current-load))])
    (namespace-require 'webracket))
  (when (dependencies-current? files)
    ;; Save declarations before user expansion. Never retain a program namespace.
    (define private (make-base-empty-namespace))
    (when (attach-declarations? ns private)
      (set-expansion-batch-dependencies! batch files)
      (set-expansion-batch-donor! batch private))))

;; prepare-namespace : (or/c #f expansion-batch?) -> namespace?
;;   Import the language into a fresh registry, visiting its macros anew.
(define (prepare-namespace batch)
  (define ns (make-base-empty-namespace))
  ;; import! : -> (or/c #f namespace?)
  ;;   Signal an attachment conflict before running any language code.
  (define (import!)
    (namespace-require '(for-syntax racket/base))
    (cond
      [(and batch (not (expansion-batch-donor batch)))
       (import-and-record! batch ns)
       ns]
      [(or (not batch) (attach-declarations? (expansion-batch-donor batch) ns))
       (namespace-require 'webracket)
       ns]
      [else #f]))
  (define prepared
    (parameterize ([current-namespace ns]
                   [current-library-collection-paths
                    (cons (simplify-path package-parent)
                          (current-library-collection-paths))])
      (import!)))
  (cond
    [prepared prepared]
    [else
     (discard-donor! batch)
     (prepare-namespace #f)]))

;; eligible-batch : -> (or/c #f expansion-batch?)
;;   Bypass inherited or incompatible contexts. Discard changed declarations.
(define (eligible-batch)
  (define batch (current-expansion-batch))
  (and batch
       (equal? (expansion-batch-context batch) (expansion-context))
       (begin
         (when (and (expansion-batch-donor batch)
                    (not (dependencies-current? (expansion-batch-dependencies batch))))
           (discard-donor! batch))
         batch)))

;; make-webracket-namespace : -> namespace?
;;   Keep ordinary compilations and inherited child threads independent.
(define (make-webracket-namespace)
  (prepare-namespace (eligible-batch)))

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

(module+ test
  (require racket/file)
  (test-case "context changes and child threads bypass the batch"
    (call-with-webracket-expansion-batch
     (lambda ()
       (define outer (eligible-batch))
       (check-true (expansion-batch? outer))
       (call-with-webracket-expansion-batch
        (lambda () (check-not-eq? (eligible-batch) outer)))
       (define resolve (current-module-name-resolver))
       (parameterize ([current-module-name-resolver (lambda args (apply resolve args))])
         (check-false (eligible-batch))
         (call-with-webracket-expansion-batch (lambda () (check-false (current-expansion-batch)))))
       (parameterize ([current-library-collection-paths
                       (cons package-parent (current-library-collection-paths))])
         (check-false (eligible-batch)))
       (parameterize ([current-code-inspector (make-inspector)])
         (check-false (eligible-batch)))
       (define result (make-channel))
       (thread (lambda () (channel-put result (not (eligible-batch)))))
       (check-true (sync/timeout 5 result))
       (check-eq? (eligible-batch) outer))))

  (test-case "failed attachment starts over with a clean namespace"
    (call-with-webracket-expansion-batch
     (lambda ()
       (void (make-webracket-namespace))
       (define batch (eligible-batch))
       (set-expansion-batch-donor! batch (make-base-empty-namespace))
       (check-equal? (eval '(+ 1 2) (make-webracket-namespace)) 3)
       (check-false (expansion-batch-donor batch)))))

  (test-case "editing a dependency at the same path discards the donor"
    (call-with-webracket-expansion-batch
     (lambda ()
       (define batch (eligible-batch))
       (void (make-webracket-namespace))
       (define files (expansion-batch-dependencies batch))
       (check-true (for/or ([p (in-hash-keys files)])
                     (equal? (file-name-from-path p) (string->path "primitives.rkt"))))
       (define file (make-temporary-file))
       (dynamic-wind
         void
         (lambda ()
           (hash-set! files file (dependency-stamp file))
           (check-true (dependencies-current? files))
           (display-to-file "changed" file #:exists 'truncate)
           (check-false (dependencies-current? files))
           (define old (expansion-batch-donor batch))
           (void (make-webracket-namespace))
           (check-true (namespace? (expansion-batch-donor batch)))
           (check-not-eq? old (expansion-batch-donor batch)))
         (lambda () (delete-file file)))))))
