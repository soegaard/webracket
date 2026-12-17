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

(module+ test
  (test-case "a forwarded vector stays private through two calls, including a mixed guard miss"
    (define wat
      (run '((define (forward f p) (transform (f p)))
             (define (distance u v)
               (define a (- (x u) (x v)))
               (define b (- (y u) (y v)))
               (sqrt (+ (* a a) (* b b) (* a b))))
             (define (relay u v) (distance u v))
             (define (measure f p q)
               (let* ([u (forward f p)] [v (forward f q)]) (relay u v)))
             (define hits (box 0))
             (define (visit p) (set-box! hits (add1 (unbox hits))) p)
             (define (ordinary f p)
               (define u (forward f p))
               (vector-set! u 0 'ok)
               u)
             (format "~s" (list (measure visit (xy 1.0 0.0) (xy 0.0 0.0))
                                (measure visit (xy 1 0) (xy 0.0 0.0))
                                (ordinary visit (xy 1.0 0.0)) (unbox hits))))
           '(2.0 2.0 #(ok 0.0) 5)))
    (check-true (regexp-match? #rx"return_call [^ ]+[.]packed [^)]*[)] [^)]*[)]? ?[(]local.get [$]pack" wat))
    (check-true (regexp-match? #rx"local.set [$]numeric.raw.[^ ]+ [(]call [$]chain-sub" wat)))

  (test-case "out-of-bounds, identity, unknown calls and sibling mutation require ordinary vectors"
    (define wat
      (run '((define (third p) (vector-ref p 2))
             (define (bad p)
               (with-handlers ([exn:fail? (lambda (_) 'raised)])
                 (define u (transform p))
                 (define z (third u))
                 (+ (* z z) (* z z) (* z z))))
             (define (unknown f p)
               (define u (transform p))
               (list (f u) (eq? u u) (x u)))
             (define (mutate u) (vector-set! u 0 17) (vector? u))
             (format "~s" (list (bad (xy 1.0 1.0)) (unknown mutate (xy 1.0 0.0)))))
           '(raised (#t #t 17))))
    (check-false (regexp-match? #rx"array.new_fixed [$]F64Array" wat))))

(module+ test
  (define entries
    '((define (entry id m flags) (vector id m flags))
      (define (matrix r) (vector-ref r 1))
      (define (save p)
        (define m (transform p))
        (entry 1 m #f))
      (define (read-entry r) (transform (matrix r)))))

  (test-case "a private field crosses list and callback boundaries, including exact fallback"
    (define wat
      (run (append entries
                   '((define (unused-setter r) (vector-set! r 1 #f))
                     (format "~s" (map read-entry (list (save (xy 2.0 3.0)) (save (xy 2 3)))))))
           '(#(249.0 -54.0) #(249 -54))))
    (check-true (regexp-match? #rx"array.new_fixed [$]F64Array 2 " wat)))

  (test-case "a second observer or mutation vetoes packing for every store"
    (for ([observer (in-list '((matrix r) (begin (vector-set! (matrix r) 0 'ok) (matrix r))))]
          [result (in-list '(#(15.0 -3.0) #(ok -3.0)))])
      (define wat
        (run (append entries
                     `((define (inspect r) (list (read-entry r) ,observer))
                       (format "~s" (inspect (save (xy 2.0 3.0))))))
             (list '#(249.0 -54.0) result)))
      (check-false (regexp-match? #rx"array.new_fixed [$]F64Array" wat)))))

(module+ test
  (test-case "a scalar closure forwards its environment on ordinary and private calls"
    (define wat
      (run '((define (entry id m flags) (vector id m flags))
             (define (read-entry r) (transform (vector-ref r 1)))
             (define (make-run a b)
               (define (forward p) (transform (xy (+ a (x p)) (+ b (y p)))))
               (define (store p)
                 (define m (forward p))
                 (entry 1 m #f))
               (lambda (p)
                 (list (car (map forward (list p))) (read-entry (store p)))))
             (format "~s" (list ((make-run 1.0 2.0) (xy 1.0 1.0))
                                ((make-run 2 3) (xy 0 0)))))
           '((#(15.0 -3.0) #(249.0 -54.0)) (#(15 -3) #(249 -54)))))
    (check-true (regexp-match? #rx"func [^ ]+[.]scalar[.]packed [(]param [$]clos [(]ref [$]Closure" wat))
    (check-true (regexp-match? #rx"return_call [^ ]+[.]packed [(]local.get [$]clos[)] [^)]*[)] [(]i32.const 0" wat))))
