#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/system
         "../benchmarks/closures/run.rkt"
         "../pkgs/webracket-lib/compiler/private/numeric-vectors.rkt")

(define-runtime-path root "..")

(define definitions
  '((define (xy a b) (vector a b))
    (define (x p) (vector-ref p 0))
    (define (y p) (vector-ref p 1))
    (define (transform p)
      (xy (+ (* (x p) (x p)) (* (y p) (y p)) (x p))
          (- (* (x p) (y p)) (* (y p) (y p)))))))

;; run : list? any/c -> string?
;;   Compile a closed program, compare its answer and return the generated WAT.
(define (run forms expected)
  (define local (build-path root "local"))
  (make-directory* local)
  (define work (make-temporary-file "numeric-vectors-~a" 'directory local))
  (dynamic-wind
    void
    (lambda ()
      (call-with-output-file (build-path work "vectors.rkt")
        (lambda (out) (write `(let () ,@definitions ,@forms) out)))
      (parameterize ([current-directory root]) (compile! work "vectors"))
      (define output
        (parameterize ([current-directory work])
          (with-output-to-string
            (lambda () (check-true (system* (find-executable-path "node") "vectors.js"))))))
      (check-equal? (read (open-input-string output)) expected)
      (file->string (build-path work "vectors.wat")))
    (lambda () (delete-directory/files work))))

(module+ test
  (test-case "guard inputs once and keep ordinary fresh results and fallback semantics"
    (define wat
      (run '((define (attempt p)
               (with-handlers ([exn:fail? (lambda (_) 'raised)]) (transform p)))
             (define a (transform (xy 2.0 3.0)))
             (define b (transform (xy 2.0 3.0)))
             (vector-set! a 0 'changed)
             (format "~s" (list a b (eq? a b) (attempt (xy 2 3))
                                (attempt (xy 2.0 3)) (attempt (vector 2.0))
                                (attempt #f) (attempt (xy #f 3.0)))))
           '(#(changed -3.0) #(15.0 -3.0) #f #(15 -3) #(15.0 -3.0) raised raised raised)))
    (check-true (regexp-match? #rx"func [$]numeric.load.2 " wat))
    (check-true (regexp-match? #rx"return_call [$]numeric.original" wat))))

(module+ test
  (test-case "effects, repeated result identities and reordered constructors prevent speculation"
    (define get '(func $get (param $v (ref eq)) (result (ref eq))
                   (return_call $vector-ref (local.get $v) (ref.i31 (i32.const 0)))))
    (define expr '(call $chain-box
                    (call $chain-mul (local.get $x) (f64.const 0) (local.get $x) (f64.const 0))))
    ;; candidate : list? symbol? symbol? -> list?
    ;;   Vary a producer's effects, output uses and constructor order independently.
    (define (candidate prefix last-field first-arg)
      (define forms
        (list get
              `(func $pair (param $a (ref eq)) (param $b (ref eq)) (result (ref eq))
                 (return (struct.new $Vector (i32.const 0) (i32.const 0)
                           (array.new_fixed $Array 2 (local.get ,first-arg) (local.get $b)))))
              `(func $calc (param $p (ref eq)) (result (ref eq))
                 (local $x (ref eq)) (local $y (ref eq)) (local $z (ref eq))
                 (local.set $x (call $get (local.get $p))) ,@prefix
                 (local.set $y ,expr) (local.set $z ,expr)
                 (return_call $pair (local.get $y) (local.get ,last-field)))))
      (map cadr (specialize-numeric-vectors forms '($calc))))
    (check-not-false (memq '$numeric.load.1 (candidate '() '$z '$a)))
    (for ([names (list (candidate '((call $effect)) '$z '$a)
                       (candidate '() '$y '$a) (candidate '() '$z '$b))])
      (check-equal? names '($get $pair $calc)))))

(module+ test
  (test-case "private projections, nested calls and a mixed outer fallback"
    (define wat
      (run '((define (norm p)
               (let* ([q (transform p)] [a (x q)] [b (y q)])
                 (sqrt (+ (* a a) (* b b) (* a a)))))
             (define (twice p) (transform (transform p)))
             (define (combine p q)
               (xy (+ (* (x p) (x q)) (* (y p) (y q)) (x p))
                   (- (* (x p) (y q)) (* (y p) (y q)))))
             (define (mixed p q) (combine (transform p) q))
             (define (escape p)
               (define a (transform p))
               (vector-set! a 0 42)
               a)
             (define v (xy 2.0 3.0))
             (format "~s" (list (norm (xy 0.0 0.0)) (norm (xy 0 0))
                                (twice v) (mixed v (xy 1 2)) (escape v))))
           '(0.0 0 #(249.0 -54.0) #(24.0 36.0) #(42 -3.0))))
    (check-true (regexp-match? #rx"array.new_fixed [$]F64Array 2 " wat))
    (check-true (regexp-match? #rx"local [$]numeric.raw" wat))))
