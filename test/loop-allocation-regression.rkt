#lang racket/base

(require rackunit racket/file racket/port racket/runtime-path racket/string racket/system
         (only-in webracket do)
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

;; check-program : path? string? datum? datum? [list?] -> string?
;;   Execute an ordinary split build and return its program WAT for allocation checks.
(define (check-program work name program expected [flags '()])
  (define source (build-path work (string-append name ".rkt")))
  (write-to-file (list 'format "~s" program) source)
  (define args
    (append flags
            (list "--split-runtime" "--no-stdlib" "--no-io-format-provider"
                  "--no-expander-read-provider" "--no-expander-read-syntax-provider"
                  "--provider-cache-dir" (path->string (build-path work "providers"))
                  "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
                  "--dest" (path->string work) (path->string source))))
  (parameterize ([current-directory repo])
    (check-equal? (run-webracket-cli-command (parse-webracket-cli (list->vector args))) 0))
  (define output
    (parameterize ([current-directory work])
      (with-output-to-string
        (lambda () (check-true (system* (find-executable-path "node") (string-append name ".js")))))))
  (check-equal? output (format "~s\n" expected))
  (file->string (build-path work (string-append name ".wat"))))

(define empty-results
  '(let ()
     (define (produce x) (if x (values) (values 1 2)))
     (define (consume x)
       (with-handlers ([exn:fail:contract? (lambda (_) 'wrong-count)])
         (let-values ([() (produce x)]) 'empty)))
     (list (consume #t) (consume #f)
           (call-with-values (lambda () (produce #t)) list)
           (call-with-values (lambda () (produce #f)) list))))

(module+ test
  (define root (build-path repo "local"))
  (make-directory* root)
  (define work (make-temporary-file "loop-allocation-~a" 'directory root))
  (dynamic-wind
    void
    (lambda ()
      (test-case "square roots consume private arithmetic results with exact and negative fallbacks"
        (define program
          '(let ()
             (define effects 0)
             (define (mark x) (set! effects (+ 1 effects)) x)
             (define (root x y z) (sqrt (+ (* x y) (* z z) 0.0)))
             (define (distance x y) (sqrt (+ (* x x) (* y y) 0)))
             (define (scaled x y) (* 2.0 (sqrt (+ (* x x) (* y y) 0.0))))
             (list (root (mark 3.0) (mark 3.0) (mark 4.0))
                   (scaled 3.0 4.0) (distance 3 4) (distance 3/5 4/5)
                   (imag-part (root -4.0 1.0 0.0))
                   (eqv? (distance +nan.0 1.0) +nan.0)
                   (distance +inf.0 0.0)
                   (with-handlers ([exn:fail:contract? (lambda (_) 'invalid)])
                     (distance 'bad 3.0))
                   effects)))
        (define expected (eval program (make-base-namespace)))
        (define wat (check-program work "roots" program expected))
        (check-true (string-contains? wat "call $chain-sqrt "))
        (check-true (string-contains? wat "(f64.sqrt (local.get $d))"))
        (check-false (string-contains? wat "call $js-raw-math-sqrt "))
        (define debug (check-program work "roots-debug" program expected '("--debug-procedures")))
        (check-false (string-contains? debug "$chain-sqrt")))
      (test-case "literal comparisons preserve ordering, mixed numbers and contract errors"
        (define program
          '(let ()
             (define (compare x)
               (list (= x -0.0) (< 0.5 x) (> x 0.25) (<= x 1.0) (>= +inf.0 x)))
             (define (below x) (< x 3.125))
             (list (compare -0.0) (compare 0.0) (compare +nan.0) (compare +inf.0)
                   (compare -inf.0) (compare 1/2) (compare 3) (compare 9007199254740993)
                   (below 3.0) (below 25/8)
                   (with-handlers ([exn:fail:contract? (lambda (_) 'invalid)]) (below 'bad)))))
        (define expected (eval program (make-base-namespace)))
        (define wat (check-program work "comparisons" program expected))
        (check-true (string-contains? wat "f64.lt"))
        (check-true (string-contains? wat "(f64.const 3.125)"))
        (void (check-program work "comparisons-debug" program expected '("--debug-allocations"))))
      (test-case "a private empty result preserves arity checks and forwarding"
        (define expected '(empty wrong-count () (1 2)))
        (define wat (check-program work "empty" empty-results expected))
        (check-equal? (length (regexp-match* #rx"array.new_fixed [$]Values 0" wat)) 1)
        (check-true (string-contains? wat "(global.get $shared-empty-values)"))
        (define debug (check-program work "debug" empty-results expected '("--debug-allocations")))
        (check-false (string-contains? debug "$shared-empty-values"))
        (check-true (string-contains? debug "(array.new_fixed $Values 0)")))
      (test-case "scoped sequences run only in the selected branch and still check zero values"
        (define program
          '(let ()
             (define count 0)
             (define (run enabled? extra?)
               (with-handlers ([exn:fail:contract? (lambda (_) 'wrong-count)])
                 (if enabled?
                     (let-values ([() (let ()
                                        (set! count (add1 count))
                                        (if extra? (values count) (values)))])
                       count)
                     'skipped)))
             (list (run #f #t) count (run #t #f) (run #t #t) count)))
        (define expected '(skipped 0 1 wrong-count 2))
        (void (check-program work "sequence" program expected))
        (void (check-program work "debug-sequence" program expected '("--debug-allocations"))))
      (test-case "immediate rest-only lambdas can return an independent binding"
        (define program
          '(let ()
             (define (choose x y) ((lambda ignored x) y x))
             (list (choose 3 4) (choose #f 5))))
        (define expected '(3 #f))
        (define wat (check-program work "rest" program expected))
        (check-false (string-contains? wat "struct.new $Closure1 "))
        (check-false (string-contains? wat "array.new_fixed $Args 2 "))
        (define debug (check-program work "rest-debug" program expected '("--debug-procedures")))
        (check-true (string-contains? debug "struct.new $Closure1 ")))
      (test-case "rest arguments retain their values, effects, and arity errors"
        (define program
          '(let ()
             (define seen 0)
             (define (record x) (set! seen (+ (* seen 10) x)) x)
             (define (run x y)
               (list ((lambda ignored x) (record 1) (record 2)) seen
                     ((lambda x x) y x)
                     (with-handlers ([exn:fail:contract? (lambda (_) 'wrong-count)])
                       ((lambda ignored x) (values x y) (record 3)))
                     seen))
             (run 7 8)))
        (void (check-program work "rest-effects" program '(7 12 (8 7) wrong-count 12))))
      (test-case "binary unsafe addition evaluates its operands in order and leaves other arities alone"
        (define program
          '(let ()
             (define seen 0)
             (define (record x) (set! seen (+ (* seen 10) x)) x)
             (define (add x y) (unsafe-fx+ x y))
             (define (many x y z) (unsafe-fx+ x y z))
             (list (add (record 2) (record 3)) seen (add -12 7)
                   (many 1 2 3) (unsafe-fx+) (unsafe-fx+ 9)
                   (let ([unsafe-fx+ -]) (unsafe-fx+ 12 3)))))
        (define expected '(5 23 -5 6 0 9 9))
        (define wat (check-program work "addition" program expected))
        (check-true (string-contains? wat "call $unsafe-fx+/2 "))
        (check-true (string-contains? wat "call $unsafe-fx+ "))
        (define debug (check-program work "debug-add" program expected '("--debug-procedures")))
        (check-false (string-contains? debug "call $unsafe-fx+/2 ")))
      (test-case "binary unsafe subtraction and multiplication avoid rest lists"
        (define program
          '(let ()
             (define seen 0)
             (define (record x) (set! seen (+ (* seen 10) x)) x)
             (define (minus x y) (unsafe-fx- x y))
             (define (times x y) (unsafe-fx* x y))
             (list (minus (record 1) (record 2)) (times (record 3) (record 4)) seen
                   (minus -10 -3) (minus -536870911 1) (times -7 6) (times -2 -1)
                   (times 0 -12))))
        (define expected '(-1 12 1234 -7 -536870912 -42 2 0))
        (define wat (check-program work "unsafe-binary" program expected))
        (check-true (string-contains? wat "ref.i31 (i32.sub "))
        (check-true (string-contains? wat "call $unsafe-fx*/wraparound "))
        (check-false (string-contains? wat "call $unsafe-fx- "))
        (check-false (string-contains? wat "call $unsafe-fx* "))
        (define debug (check-program work "debug-binary" program expected '("--debug-allocations")))
        (check-true (string-contains? debug "call $unsafe-fx- "))
        (check-true (string-contains? debug "call $unsafe-fx* ")))
      (test-case "other unsafe arithmetic arities and shadowed names retain their behavior"
        (define program
          '(list (unsafe-fx- 7) (unsafe-fx- 10 2 3)
                 (unsafe-fx*) (unsafe-fx* -4) (unsafe-fx* 2 3 4)
                 (let ([unsafe-fx- +] [unsafe-fx* -])
                   (list (unsafe-fx- 8 1) (unsafe-fx* 3 2)))))
        (void (check-program work "unsafe-other" program '(-7 5 1 -4 24 (9 1)))))
      (test-case "only project the unsafe flag of an immediate variable reference"
        (define direct '(variable-reference-from-unsafe? (#%variable-reference)))
        (define wat (check-program work "immediate" direct #f))
        (check-false (string-contains? wat "(struct.new $VariableReference "))
        (check-false (string-contains? wat "call $variable-reference-from-unsafe? "))
        (define debug (check-program work "debug-reference" direct #f '("--debug-allocations")))
        (check-true (string-contains? debug "(struct.new $VariableReference "))
        (define program
          '(let ()
             (define (inspect r)
               (with-handlers ([exn:fail:contract? (lambda (_) 'invalid)])
                 (variable-reference-from-unsafe? r)))
             (define vr (#%variable-reference))
             (list (variable-reference? vr) (inspect vr) (inspect 0)
                   (let ([variable-reference-from-unsafe? (lambda (_) 'shadow)])
                     (variable-reference-from-unsafe? vr)))))
        (define checked (check-program work "reference" program '(#t #f invalid shadow)))
        (check-true (string-contains? checked "(struct.new $VariableReference "))
        (check-true (string-contains? checked "call $variable-reference-from-unsafe? ")))
      (test-case "procedure-local bignums are initialized once per literal site"
        (define program
          '(let ()
             (define (choose x) (if x #x3FFFFFFFFFFFF -536870913))
             (list (choose #t) (choose #f) (choose #t) (choose #f))))
        (define expected (eval program (make-base-namespace)))
        (define wat (check-program work "large" program expected))
        (check-equal? (length (regexp-match* #rx"[(]global [$]bignum-literal[.]" wat)) 2)
        (check-equal? (length (regexp-match* #rx"[(]global.get [$]bignum-literal[.]" wat)) 2)
        (check-equal? (length (regexp-match* #rx"struct.new [$]Bignum " wat)) 2)
        (define debug (check-program work "debug-large" program expected '("--debug-procedures")))
        (check-false (string-contains? debug "$bignum-literal."))
        (define once (check-program work "once" #x3FFFFFFFFFFFF #x3FFFFFFFFFFFF))
        (check-false (string-contains? once "$bignum-literal.")))
      (test-case "omit the shared array when no expression returns zero values"
        (define wat (check-program work "single" '(values 17) 17))
        (check-false (string-contains? wat "$shared-empty-values"))))
    (lambda () (delete-directory/files work))))
