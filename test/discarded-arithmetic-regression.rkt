#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/system
         "../benchmarks/closures/run.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/guarded-arithmetic.rkt"
                  specialize-arithmetic-chains))

(define-runtime-path root "..")

;; optimize : datum? datum? datum? -> list?
;;   Exercise the same candidate scan as the compiler with a private unary call.
(define (optimize prefix rhs tail)
  (specialize-arithmetic-chains
   `((func $scale (param $x (ref eq)) (result (ref eq))
           (local $t (ref eq)) ,prefix
           (block (result (ref eq))
             (block (local.set $t (call $+/2 (local.get $x) ,rhs)))
             ,tail))
     (func $caller
           (drop (call $scale (struct.new $Flonum (i32.const 0) (f64.const 2.0))))
           (return_call $scale (struct.new $Flonum (i32.const 0) (f64.const 3.0)))))))

;; Run the same closure with valid, zero, inexact and nonnumeric operands.
;; A missed guard must not replay the update before the arithmetic.
(define program
  '(let ()
     (define (run start step divisor)
       (define hits (box 0))
       (define state start)
       (define (scale m)
         (set-box! hits (add1 (unbox hits)))
         (set! state (+ state step))
         (/ (* m state) divisor))
       (list (with-handlers ([exn:fail? (lambda (_) 'raised)])
               (scale 3.0)
               (scale 2.0))
             (unbox hits)))
     (format "~s" (list (run 2 3 2) (run 0 1 0) (run 2 3 2.0)
                        (run 2 3 #f) (run 1.5 0.5 -1)))))

(module+ test
  (define prefix '(call $effect))
  (define rhs '(ref.i31 (i32.const 6)))
  (define tail '(return_call $/2 (local.get $t) (ref.i31 (i32.const 4))))
  (define optimized (optimize prefix rhs tail))
  (check-equal? (map cadr optimized) '($scale $caller $scale.discard))
  (check-equal? (cadr optimized)
                '(func $caller
                       (drop (call $scale.discard (f64.const 2.0)))
                       (return_call $scale (struct.new $Flonum (i32.const 0) (f64.const 3.0)))))
  (for ([unsafe (in-list
                 (list (optimize '(call $observe (local.get $x)) rhs tail)
                       (optimize prefix '(call $effect) tail)
                       (optimize prefix rhs '(return_call $/2 (local.get $t) (ref.i31 (i32.const 0))))
                       (optimize prefix rhs '(return_call $/2 (local.get $t) (local.get $t)))
                       (optimize prefix rhs '(return_call $unknown (local.get $t)))))])
    (check-equal? (map cadr unsafe) '($scale $caller)))
  (define local (build-path root "local"))
  (make-directory* local)
  (define work (make-temporary-file "discarded-arithmetic-~a" 'directory local))
  (dynamic-wind
    void
    (lambda ()
      (call-with-output-file (build-path work "effects.rkt") (lambda (out) (write program out)))
      (parameterize ([current-directory root]) (compile! work "effects"))
      (define output
        (parameterize ([current-directory work])
          (with-output-to-string
            (lambda () (check-true (system* (find-executable-path "node") "effects.js"))))))
      (check-equal? (read (open-input-string output))
                    '((8.0 2) (raised 1) (8.0 2) (raised 1) (-5.0 2)))
      (check-true (regexp-match? #rx"drop [(]call [^ ]+[.]discard "
                                 (file->string (build-path work "effects.wat")))))
    (lambda () (delete-directory/files work))))
