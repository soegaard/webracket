#lang racket/base

;; Host-side checks of generated Wasm and WebRacket program output.
;; Run with: racket -S pkgs -l raco -- test test/debug-allocation-regression.rkt

(require racket/file
         racket/list
         racket/match
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" comp current-pass-dump-dir)
         "../pkgs/webracket-lib/compiler/private/parameters.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-inventory.rkt"
                  core-primitive-registration-names)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/runtime-primitives.rkt"
                  runtime-described-primitives runtime-primitive-initializer-forms)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/core-runtime.rkt"
                  generate-core-runtime))

(define-runtime-path repo-root "..")
(define-runtime-path repro-path "repro-debug-allocation-default.rkt")
(define repro (call-with-input-file repro-path read))
(define allocation-kinds
  '(pairs vectors structs hash-sets closures arg-arrays strings bytes value-arrays free-arrays))

;; find-forms : (any/c -> boolean?) any/c -> list?
;;   Collect matching WAT subforms without depending on generated label numbers.
(define (find-forms pred form)
  (append (if (pred form) (list form) '())
          (if (pair? form)
              (append (find-forms pred (car form)) (find-forms pred (cdr form)))
              '())))

;; allocation-tick? : any/c -> boolean?
;;   Recognize an emitted allocation probe call, excluding declarations and imports.
(define (allocation-tick? form)
  (match form
    [`(call $debug-allocation-tick (i32.const ,_)) #t]
    [_ #f]))

;; direct-dummy-call? : any/c -> boolean?
;;   Recognize a direct call to the original repro's known closure code.
(define (direct-dummy-call? form)
  (match form
    [(list (or 'call 'return_call) (? symbol? label) '(global.get $dummy-closure) _ ...)
     (regexp-match? #rx"^\\$label\\." (symbol->string label))]
    [_ #f]))

;; workload : exact-nonnegative-integer? -> datum?
;;   Exercise generated allocations, runtime constructors, and operand evaluation order.
(define (workload budget)
  `(begin
     (webracket-debug-allocation-budget! ,budget)
     (define seen '())
     (define (mark n) (set! seen (cons n seen)) n)
     (define vec (make-vector (mark 2) (mark 7)))
     (define str (make-string (mark 3) #\x))
     (define bs (make-bytes (mark 4) 65))
     (define-values (type make-item item? item-ref item-set!)
       (make-struct-type 'item #f 1 0))
     (define item (make-item (mark 8)))
     (define h (hash-set (hash) 'key (mark 9)))
     (define mh (make-hasheq))
     (hash-set! mh 'key (mark 10))
     ;; Four captures require a real array even with inline small closures enabled.
     (define (make-adder a b c d) (lambda (x) (+ a b c d x)))
     (define add (make-adder 10 10 10 10))
     (define choose (case-lambda [() 0] [(x) (add x)]))
     (define (take-rest first . rest) (cons first rest))
     (define result
       (list (vector-ref vec 0) (string-length str) (bytes-length bs)
             (item-ref item 0) (hash-ref h 'key) (hash-ref mh 'key)
             (apply choose '(2)) ((lambda () 11))
             (take-rest (mark 12) (mark 13) (mark 14))
             (call-with-values (lambda () (values 15 16)) list)))
     (list result (reverse seen) (webracket-debug-allocation-counters))))

(define expected-result '(7 3 4 8 9 10 42 11 (12 13 14) (15 16)))
(define expected-order '(2 7 3 4 8 9 10 12 13 14))

;; write-program : path? datum? -> void?
;;   Write a plain WebRacket source expression under local/.
(define (write-program path expression)
  (call-with-output-file path
    (lambda (out) (write expression out) (newline out))
    #:exists 'truncate/replace))

;; compile-and-run : path? path? path? symbol? boolean?
;;   [#:extra-flags (listof string?)] -> (values integer? string? string? string?)
;;   Compile through the CLI API with shared caches, then capture Node output.
(define (compile-and-run source destination cache lane debug?
                         #:extra-flags [extra-flags '()])
  (make-directory* destination)
  (define transcript (open-output-string))
  (define flags
    (append (list "--no-stdlib" "--no-io-format-provider"
                  "--dest" (path->string destination)
                  "--provider-cache-dir" (path->string (build-path cache "provider"))
                  "--runtime-provider-cache-dir" (path->string (build-path cache "runtime")))
            (case lane
              [(monolithic) '("--no-split-runtime")]
              [else '("--split-runtime")])
            (if debug? '("--debug-allocations") '())
            extra-flags
            (list (path->string source))))
  (define compiled
    (dynamic-wind
      void
      (lambda ()
        (parameterize ([current-directory repo-root]
                       [current-output-port transcript]
                       [current-error-port transcript])
          (run-webracket-cli-command (parse-webracket-cli (list->vector flags)))))
      (lambda ()
        (display-to-file (get-output-string transcript) (build-path destination "compile.log")
                         #:exists 'truncate/replace))))
  (check-equal? compiled 0 (get-output-string transcript))
  (define base (file-name-from-path source))
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-output-port stdout] [current-error-port stderr])
      (system*/exit-code (find-executable-path "node")
                        (build-path destination (path-replace-extension base ".js")))))
  (values status (get-output-string stdout) (get-output-string stderr)
          (file->string (build-path destination (path-replace-extension base ".wat")))))

;; check-counters : list? boolean? -> void?
;;   Check every allocation category, leaving the independent invocation counter alone.
(define (check-counters counters active?)
  (for ([kind (in-list allocation-kinds)])
    (define entry (assq kind counters))
    (check-not-false entry (symbol->string kind))
    (if active?
        (check-true (positive? (second entry)) (symbol->string kind))
        (check-equal? (second entry) 0 (symbol->string kind)))))

(module+ test
  (check-false (current-debug-allocations?))

  ;; lifted-functions : datum? -> list?
  ;;   Select the compiled lambdas, excluding runtime helpers and imports.
  (define (lifted-functions mod)
    (for/list ([form (in-list (cdr mod))]
               #:when (match form
                        [`(func ,(? symbol? name) ,_ ...) (regexp-match? #rx"^\\$label[.]" (symbol->string name))]
                        [_ #f]))
      form))

  (test-case "exact unary primitive objects use the invoker bypassed by map"
    (define initializers
      (runtime-primitive-initializer-forms
       (runtime-described-primitives core-primitive-registration-names)))
    (define unary
      (for/list ([init (in-list initializers)]
                 #:do [(define entry
                         (match init
                           [`(global.set ,name
                              (struct.new $PrimitiveProcedure ,_ ,_
                                (struct.new $ProcedureInfo (ref.i31 (i32.const 2)) ,_ (ref.func ,invoker))
                                ,_ ,_))
                            (cons name invoker)]
                           [_ #f]))]
                 #:when entry)
        entry))
    (check-not-false (assq '$prim:list->vector unary))
    (for ([entry (in-list unary)])
      (check-eq? (cdr entry) '$primitive-invoke:shape-1 (symbol->string (car entry)))))

  (test-case "repeated closure conversion preserves lifted function order"
    (define source
      #'(lambda (x)
          (list (lambda () x) (lambda (a) (+ a x))
                (lambda (a b) (+ x (- a b)))
                (case-lambda [() x] [(a) (cons x a)])
                (lambda (y) (lambda (z) (list x y z))))))
    ;; labels : -> (listof symbol?)
    ;;   Recompile rather than comparing two reads of a cached program.
    (define (labels)
      (parameterize ([current-frontend-cache-enabled? #f]
                     [current-enable-simplify? #f])
        (map cadr (lifted-functions (comp source)))))
    (define first-order (labels))
    (check-true (>= (length first-order) 7))
    (for ([i (in-range 3)])
      (check-equal? (labels) first-order)))

  (test-case "a module without nullary dispatch has no shared empty argument array"
    (define mod (comp #'(lambda (x) x)))
    (check-false
     (member '(global $shared-empty-args (ref $Args) (array.new_fixed $Args 0)) (cdr mod))))

  (test-case "nullary dispatch prioritizes the two flow targets over unrelated thunks"
    (define mod
      (parameterize ([current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (comp #'(lambda (b x)
                  (define choose (if b (lambda () x) (lambda () (add1 x))))
                  (list (lambda () 1) (lambda () 2) (lambda () 3)
                        (lambda () 4) (lambda () 5) (choose))))))
    (check-equal?
     (count (lambda (f) (member '(type $NullaryClosureCode) f)) (lifted-functions mod))
     2))

  (test-case "binary number comparisons skip rest arrays and probes"
    (define mod
      (parameterize ([current-debug-allocations? #t]
                     [current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (comp #'(lambda (x y) (list (= x y) (< x y) (> x y) (<= x y) (>= x y))))))
    (define functions (lifted-functions mod))
    (for ([helper '($=/2 $</2 $>/2 $<=/2 $>=/2)])
      (check-equal?
       (length (find-forms (lambda (form)
                             (match form
                               [`(call ,(== helper) ,_ ,_) #t]
                               [_ #f]))
                           functions))
       1 (symbol->string helper)))
    (check-equal?
     (find-forms (lambda (form)
                   (match form
                     [`(,(or 'array.new_fixed 'array.new) $Args ,_ ...) #t]
                     ['(call $debug-allocation-tick (i32.const 5)) #t]
                     [_ #f]))
                 functions)
     '()))

  (test-case "null? branches directly for single-use and reused predicate results"
    (define functions
      (parameterize ([current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (lifted-functions
         (comp #'(lambda (x)
                   (list (if (null? x) 1 2)
                         (let ([b (null? x)]) (if b b x))
                         (or (null? x) 'other)
                         (null? x)))))))
    (check-equal?
     (length (find-forms (lambda (form)
                           (match form
                             [`(if ,_ ... (ref.eq (local.get ,_) (global.get $null))
                                   (then ,_) (else ,_)) #t]
                             [_ #f]))
                         functions))
     3)
    ;; The standalone predicate is still a value-producing call.
    (check-equal? (length (find-forms (lambda (x) (eq? x '$null?)) functions)) 1))

  (test-case "list, identity and negation tests branch on Wasm conditions"
    (define functions
      (parameterize ([current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (lifted-functions
         (comp #'(lambda (x y)
                   (list (if (pair? x) 1 2)
                         (or (cons? y) 'other)
                         (if (empty? y) 3 4)
                         (if (eq? x y) x y)
                         (let ([b (not x)]) (if b b y))))))))
    (define tests
      (find-forms (lambda (form)
                    (match form
                      [`(if ,_ ... (ref.test (ref $Pair) (local.get ,_)) (then ,_) (else ,_)) #t]
                      [`(if ,_ ... (ref.eq (local.get ,_) ,_) (then ,_) (else ,_)) #t]
                      [_ #f]))
                  functions))
    (check-equal? (length tests) 5)
    (check-equal? (find-forms (lambda (x) (memq x '($pair? $cons? $empty? $eq? $not))) functions)
                  '()))

  (test-case "negated null? conditions use direct branches, including in operand position"
    (define functions
      (parameterize ([current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (lifted-functions
         (comp #'(lambda (x y)
                   (if (not (null? x))
                       (list (if (not (null? y)) 1 2) (not (null? x)))
                       #f))))))
    (check-equal?
     (length (find-forms (lambda (form)
                           (match form
                             [`(ref.eq (local.get ,_) (global.get $null)) #t]
                             [_ #f]))
                         functions))
     2)
    ;; The value passed to list still needs both operations.
    (for ([helper '($null? $not)])
      (check-equal? (length (find-forms (lambda (x) (eq? x helper)) functions)) 1)))

  (test-case "pair access guards the local and keeps the original error helper"
    (define functions
      (parameterize ([current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (lifted-functions
         (comp #'(lambda (x) (list (car x) (cdr x) (car '(a . b))))))))
    (define guards
      (find-forms (lambda (form)
                    (match form
                      [`(if (result (ref eq)) (ref.test (ref $Pair) (local.get ,x))
                            (then (struct.get $Pair ,field (ref.cast (ref $Pair) (local.get ,x))))
                            (else (call ,helper (local.get ,x))))
                       (member (list field helper) '(($a $car) ($d $cdr)))]
                      [_ #f]))
                  functions))
    (check-equal? (length guards) 2)
    (check-equal? (length (find-forms (lambda (x) (eq? x '$car)) functions)) 2))

  (test-case "tail-position pair access keeps the direct tail call"
    (define functions
      (parameterize ([current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (lifted-functions (comp #'(lambda (x p) (if p (car x) (cdr x)))))))
    (define calls
      (find-forms (lambda (form)
                    (match form
                      [`(return_call ,(or '$car '$cdr) (local.get ,_)) #t]
                      [_ #f]))
                  functions))
    (check-equal? (sort (map second calls) symbol<?) '($car $cdr)))

  (test-case "literal symbols and signed fixnums bypass structural equality"
    (define functions
      (parameterize ([current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (lifted-functions
         (comp #'(lambda (x y)
                   (list (equal? x 'left) (equal? 'right y)
                         (equal? -536870912 x) (equal? y 536870911)
                         (equal? x y) (equal? 536870912 x) (equal? y -536870913)
                         (equal? x 1.0)))))))
    (check-equal?
     (length (find-forms (lambda (form)
                           (match form
                             [`(select (result (ref eq)) ,_ ,_ (ref.eq ,_ ,_)) #t]
                             [_ #f]))
                         functions))
     4)
    (check-equal? (length (find-forms (lambda (x) (eq? x '$equal?)) functions)) 4))

  (test-case "binary arithmetic needs no rest pairs or allocation probes"
    (define functions
      (parameterize ([current-debug-allocations? #t]
                     [current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (lifted-functions
         (comp #'(lambda (x y)
                   (begin (+ (+ 1 x) (- (+ y 1) x))
                          (* x y) (/ x y) (min x y) (max x y) (gcd x y) (lcm x y)))))))
    (define operations
      (find-forms (lambda (form)
                    (match form
                      [`(,(or 'call 'return_call)
                         ,(or '$+ '$+/2 '$- '$-/2 '$*/2 '$/2 '$min/2 '$max/2
                              '$gcd/2 '$lcm/2 '$debug-allocation-tick) ,_ ...) #t]
                      [`(struct.new $Pair ,_ ...) #t]
                      [_ #f]))
                  functions))
    (check-equal? (map second operations)
                  '($+/2 $+/2 $-/2 $+/2 $*/2 $/2 $min/2 $max/2 $gcd/2 $lcm/2)))

  (test-case "three local addends need no rest pairs or allocation probes"
    (define functions
      (parameterize ([current-debug-allocations? #t]
                     [current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (lifted-functions (comp #'(lambda (x y z) (+ x y z))))))
    (check-equal?
     (find-forms (lambda (x) (memq x '($+ $+/2 $Pair $debug-allocation-tick))) functions)
     '($+/2 $+/2 $+/2)))

  (test-case "binary and even-length bitwise folds omit the final identity operation"
    (define functions
      (parameterize ([current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (lifted-functions
         (comp #'(lambda (x y)
                   (begin (bitwise-and x y) (bitwise-ior x y) (bitwise-xor x y)
                          (bitwise-xor x y y x)))))))
    (check-equal?
     (find-forms (lambda (x) (memq x '($bitwise-and/2 $bitwise-ior/2 $bitwise-xor/2)))
                 functions)
     '($bitwise-and/2 $bitwise-ior/2 $bitwise-xor/2
       $bitwise-xor/2 $bitwise-xor/2 $bitwise-xor/2)))

  (test-case "only proven single results skip binding checks"
    ;; checks : syntax? -> list?
    ;;   Inspect the emitted operations before any simplifier can remove the binding.
    (define (checks stx)
      (define functions
        (parameterize ([current-enable-simplify? #f]
                       [current-frontend-cache-enabled? #f])
          (lifted-functions (comp stx))))
      (map second
           (find-forms (lambda (form)
                         (match form
                           [`(,(or 'call 'return_call)
                              ,(or '$-/2 '$</2 '$not '$expect-one-value
                                   '$expect-zero-values '$expect-n-values) ,_ ...) #t]
                           [_ #f]))
                       functions)))
    (check-equal? (checks #'(lambda (x) (let* ([y x] [z y]) z))) '())
    (check-equal? (checks #'(lambda (x) (let ([v (if x 1 2)]) v))) '())
    (check-equal? (checks #'(lambda (x y)
                              (not (if x (if y (equal? x 's) #t) y))))
                  '($not))
    (check-equal? (checks #'(lambda (f) (not (if (f) 1 2))))
                  '($expect-one-value $not))
    (check-equal? (checks #'(lambda (f x) (not (if x (f) #f))))
                  '($expect-one-value $not))
    (check-equal? (checks #'(lambda (f x) (not (if x #f (f)))))
                  '($expect-one-value $not))
    (check-equal? (checks #'(lambda (x) (let-values ([(a b) (if x 1 2)]) a)))
                  '($expect-n-values))
    (check-equal? (checks #'(lambda (f) (let* ([x (f)] [y x]) y)))
                  '($expect-one-value))
    (check-equal? (checks #'(lambda (f) (let-values ([(x y) (f)]) (let ([z y]) z))))
                  '($expect-n-values))
    (check-equal? (checks #'(lambda (x y)
                              (let* ([d (- x y)] [b (< d x)] [r (not b)]) r)))
                  '($-/2 $</2 $not))
    (check-not-false (memq '$expect-one-value
                          (checks #'(lambda (- x) (let ([v (- x x)]) v)))))
    (check-not-false (memq '$expect-one-value
                          (checks #'(lambda (x) (let ([v (values x x)]) v)))))
    (check-not-false (memq '$expect-zero-values
                          (checks #'(lambda (x) (let-values ([() (not x)]) x)))))
    (check-not-false (memq '$expect-n-values
                          (checks #'(lambda (x) (let-values ([(a b) (- x x)]) a))))))

  (test-case "only functions reading the capture array load it"
    (define mod
      (parameterize ([current-enable-simplify? #f]
                     [current-frontend-cache-enabled? #f])
        (comp #'(let ([a 1] [b 2] [c 3] [d 4])
                  (list (lambda () 42)
                        (lambda args args)
                        (lambda (x) (+ x a))
                        (lambda (x . rest) (list d b c a x rest)))))))
    (define functions (lifted-functions mod))
    (check-true (>= (length functions) 4))
    (define declaration '(local $free (ref $Free)))
    (define load '(local.set $free (struct.get $ArrayClosure $free (ref.cast (ref $ArrayClosure) (local.get $clos)))))
    (define readers
      (for/sum ([fn (in-list functions)])
        (define reads? (pair? (find-forms (lambda (x) (equal? x '(local.get $free))) fn)))
        (check-equal? (count (lambda (x) (equal? x declaration)) fn) (if reads? 1 0))
        (check-equal? (count (lambda (x) (equal? x load)) fn) (if reads? 1 0))
        (if reads? 1 0)))
    (check-equal? readers 1 "only the four-capture rest procedure reads the array"))

  (define captured-helper
    #'(let ()
        (define (instance state)
          (define (put x) (set! state (+ state x)) state)
          (define (run x) (list (put x) (put 1)))
          run)
        (define a (instance 0))
        (define b (instance 10))
        (list (a 3) (b 2) (a 4))))

  (test-case "closure-backed helper loads its box once and takes scalar calls"
    (define functions (lifted-functions (comp captured-helper)))
    (define load '(struct.get $Closure1 $free0 (ref.cast (ref $Closure1) (local.get $clos))))
    (match-define (list body)
      (filter (lambda (f) (member `(local.set $env0 ,load) f)) functions))
    (check-equal? (length (find-forms (lambda (x) (equal? x load)) body)) 1)
    (check-true (>= (length (find-forms (lambda (x) (equal? x '(local.get $env0))) body)) 2))
    (define label (cadr body))
    (check-regexp-match #rx"[.]scalar$" (symbol->string label))
    ;; Both calls from run pass the closure and one scalar, excluding the adapter.
    (check-equal?
     (length (find-forms (match-lambda
                           [`(call ,(== label) (ref.cast (ref $Closure) ,_) ,_) #t]
                           [_ #f]) functions))
     2)
    (match-define (list adapter)
      (filter (lambda (f) (equal? (format "~a.scalar" (cadr f)) (symbol->string label)))
              functions))
    (check-true
     (pair? (find-forms (match-lambda
                          [`(call $raise-arity-mismatch/proc (local.get $clos) ,_) #t]
                          [_ #f]) adapter))))

  ;; direct-operands : exact-positive-integer? -> list?
  ;;   Compile an exact call that uses only its last argument.
  (define (direct-operands arity)
    (define formals (take '(a b c d e f g h i j k l m n o p q) arity))
    (define expr `((lambda ,formals ,(last formals)) ,@(range 1 (add1 arity))))
    (match-define (list call) (find-forms direct-dummy-call? (comp (datum->syntax #f expr))))
    call)

  ;; Fixed direct calls through sixteen pass operands in order. Seventeen
  ;; still needs an array and its optional allocation probe.
  (for ([debug? (in-list '(#f #t #f))])
    (parameterize ([current-debug-allocations? debug?]
                   [current-pass-dump-dir #f]
                   [current-frontend-cache-enabled? #f])
      (define mod (comp (datum->syntax #f repro)))
      (define calls (find-forms direct-dummy-call? mod))
      (check-equal? (length calls) 1)
      (check-regexp-match #rx"[.]scalar$" (symbol->string (second (car calls))))
      (check-equal? (fourth (car calls)) '(ref.i31 (i32.const 2)))
      (for ([arity '(3 4 9 10 12 16)])
        (define call (direct-operands arity))
        (check-regexp-match #rx"[.]scalar$" (symbol->string (second call)))
        (check-equal? (drop call 3)
                      (for/list ([i (in-range 1 (add1 arity))])
                        `(ref.i31 (i32.const ,(* 2 i))))))
      (define packed (fourth (direct-operands 17)))
      (define array
        `(array.new_fixed $Args 17
                          ,@(for/list ([i (in-range 1 18)]) `(ref.i31 (i32.const ,(* 2 i))))))
      (check-equal? packed
                    (if debug?
                        `(block (result (ref $Args)) (call $debug-allocation-tick (i32.const 5)) ,array)
                        array))
      (check-equal? (pair? (find-forms allocation-tick? mod)) debug?)
      ;; Rendering the already-loaded runtime registry must honor each mode.
      (define core (generate-core-runtime))
      (check-equal? (pair? (find-forms allocation-tick? core)) debug?)))

  (test-case "shared binary division converts fixnums directly and boxes only the quotient"
    (define divide
      (findf (match-lambda [`(func $/2 ,_ ...) #t] [_ #f])
             (cdr (generate-core-runtime))))
    (check-not-false divide)
    (check-equal? (length (find-forms (match-lambda
                                        [`(struct.new $Flonum ,_ ...) #t]
                                        [_ #f])
                                      divide))
                  1)
    (check-equal? (length (find-forms (lambda (x) (eq? x 'f64.div)) divide)) 1)
    (check-equal? (length (find-forms (lambda (x) (eq? x 'f64.convert_i32_s)) divide)) 1))

  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "debug-allocation-~a" 'directory local-root))
  (define cache (build-path work "cache"))
  (printf "Allocation regression artifacts: ~a\n" work)

  (for ([lane (in-list '(monolithic split))])
    (test-case (format "typed case arms preserve captures, order and result counts ~a" lane)
      (define source (build-path work "case-receivers.rkt"))
      (write-program source
        '(let ([k 10])
           (define (receive gen f) (call-with-values gen f))
           (define (one f) (f 7))
           (define (three) (values 1 2 3))
           (define exact
             (case-lambda [() k] [(x) (+ k x)] [(x y) (- x y)]
                          [(x y z) (list k x y z)] [xs 'rest]))
           (define overlap (case-lambda [(x . xs) xs] [(x) 'late] [(a b c) 'late]))
           (define later (case-lambda [(x y . xs) 'many] [(x) x]))
           (define (wrong thunk)
             (with-handlers ([exn:fail:contract:arity? (lambda (_) 'wrong)]) (thunk)))
           (list (one exact) (one overlap) (one later)
                 (receive (lambda () (values)) exact)
                 (receive (lambda () 7) exact)
                 (receive (lambda () (values 5 3)) exact)
                 (receive three exact) (receive three overlap)
                 (receive three (lambda (x y z) (- z x)))
                 (receive (lambda () (values 1 2 3 4)) exact)
                 (receive three list)
                 (wrong (lambda () (receive three (case-lambda [() 0] [(x) x]))))
                 (wrong (lambda () (one (case-lambda)))))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "case-receivers-~a" lane)) cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout))
                    '(17 () 7 10 17 2 (10 1 2 3) (2 3) 2 rest (1 2 3) wrong wrong))
      (check-true (string-contains? wat "(local $arm-index i32)")))

    (test-case (format "plain constructors build fields once and preserve fallback semantics ~a" lane)
      (define source (build-path work "constructor-arguments.rkt"))
      (write-program source
        '(let ()
           (struct wide (a b c d))
           (struct parent (x))
           (struct child parent (y))
           (define-values (auto make-auto auto? auto-ref auto-set!)
             (make-struct-type 'auto #f 2 1 'extra))
           (define-values (guarded make-guarded guarded? guarded-ref guarded-set!)
             (make-struct-type 'guarded #f 2 0 #f '() #f #f '()
                               (lambda (x y name) (values y x))))
           (define seen '())
           (define (mark x) (set! seen (cons x seen)) x)
           (define (invoke f) (f (mark 1) (mark 2) (mark 3) (mark 4)))
           (define v (invoke wide))
           (define g (make-guarded 7 8))
           (define a (make-auto 5 6))
           (define c (child 9 10))
           (list (wide-a v) (wide-d v) (reverse seen)
                 (guarded-ref g 0) (guarded-ref g 1) (auto-ref a 2)
                 (parent-x c) (child-y c)
                 (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)])
                   (make-auto 1 2 3))
                 (invoke (lambda (a b c d) (list d c b a))))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "constructors-~a" lane)) cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout))
                    '(1 4 (1 2 3 4) 8 7 extra 9 10 arity (4 3 2 1)))
      (check-true (string-contains? wat "(func $dispatch-constructor-4 "))
      (check-true (string-contains? wat "(array.new_fixed $Array 4 (local.get $arg0)")))

    (test-case (format "captured helper shares state and mixed callers retain their worker ~a" lane)
      (define source (build-path work "captured-helper.rkt"))
      (write-program source
        `(let ([y 42])
           (define (plus x) (+ x y))
           (define (relay x) (plus x))
           (list (plus 12) (relay 42) ,(syntax->datum captured-helper))))
      (for ([debug? '(#f #t)])
        (define-values (status stdout stderr wat)
          (compile-and-run source (build-path work (format "captured-~a-~a" lane debug?))
                           cache lane debug?))
        (check-equal? status 0 stderr)
        (check-equal? (read (open-input-string stdout)) '(54 84 ((3 4) (12 13) (8 9))))
        (check-regexp-match #rx"[(]func [$]label[.][0-9]+[.]known1 " wat)
        (check-equal? (string-contains? wat "(local.set $env0 (struct.get $Closure1 ") (not debug?))))

    (test-case (format "guarded dot products preserve order, signed zero and fallback ~a" lane)
      (define source (build-path work "products.rkt"))
      (define program
        '(let ()
           (define (x p) (vector-ref p 0))
           (define (y p) (vector-ref p 1))
           (define (z p) (vector-ref p 2))
           (define (w p) (vector-ref p 3))
           (define (two a b) (+ (* (x a) (x b)) (* (y a) (y b))))
           (define (three a b) (+ (* (x a) (x b)) (* (y a) (y b)) (* (z a) (z b))))
           (define (four a b)
             (+ (* (x a) (x b)) (* (y a) (y b)) (* (z a) (z b)) (* (w a) (w b))))
           (define hits 0)
           (define (read-x p) (set! hits (add1 hits)) (x p))
           (define (effect a b) (+ (* (read-x a) (read-x b)) (* (y a) (y b))))
           (define (cross a b) (+ (* (x a) (y b)) (* (y a) (x b))))
           (define (try a b)
             (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (three a b)))
           (define p (vector 1.0 2.0 3.0 4.0))
           (define q (vector 4.0 1.0 -3.0 2.0))
           (define ones (vector 1.0 1.0 1.0))
           (list (two p q) (three p q) (four p q)
                 (three (vector -0.0 -0.0 -0.0) ones)
                 (three (vector 1e20 -1e20 1.0) ones)
                 (three (vector 1 2 3) (vector 2 3 4))
                 (three p (vector 1.0 2.0 3))
                 (try #f q) (try p (vector 1.0)) (try (vector 1.0 2.0 #f) p)
                 (cross p q) (effect p q) hits)))
      (write-program source (list 'format "~s" program))
      (define expected (eval program (make-base-namespace)))
      (for ([debug? '(#f #t)])
        (define-values (status stdout stderr wat)
          (compile-and-run source (build-path work (format "products-~a-~a" lane debug?))
                           cache lane debug?))
        (check-equal? status 0 stderr)
        (check-equal? (read (open-input-string stdout)) expected)
        (check-equal? (length (regexp-match* #rx"[(]local [$]range.acc f64[)]" wat))
                      (if debug? 0 3))))

    (test-case (format "nullary dispatch passes only the closure and preserves fallbacks ~a" lane)
      (define source (build-path work "nullary-indirect.rkt"))
      (write-program source
        '(let ()
           (define (make-reader x) (lambda () x))
           (define reader (make-reader 42))
           (define (run f)
             (webracket-debug-allocation-budget! 1000)
             (webracket-debug-invoke-budget! 1000)
             (let* ([answer (f)] [counts (webracket-debug-allocation-counters)])
               (webracket-debug-invoke-budget! 0)
               (list answer counts)))
           (define (invoke f) (f))
           (define choose (case-lambda [() (reader)] [(x) x]))
           (define left 100000)
           (define bounce #f)
           (set! bounce (lambda ()
                          (if (zero? left) 'done
                              (begin (set! left (sub1 left)) (bounce)))))
           (list (run reader) (run +)
                 (apply reader '()) (invoke choose) (apply choose '(7))
                 (invoke (lambda xs xs))
                 (call-with-values (lambda () (invoke (lambda () (values 1 2)))) list)
                 (with-handlers ([exn:fail:contract:arity? (lambda (_) 'missing)])
                   (invoke (lambda (x) x)))
                 (with-handlers ([exn:fail:contract:arity? (lambda (_) 'extra)])
                   (apply reader '(1)))
                 (with-handlers ([exn:fail:contract? (lambda (_) 'not-procedure)])
                   (invoke #f))
                 (bounce))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "nullary-~a" lane))
                         cache lane #t #:extra-flags '("--debug-procedures")))
      (check-equal? status 0 stderr)
      (match-define (list* (list 42 fast) (list 0 fallback) results)
        (read (open-input-string stdout)))
      (check-equal? (second (assq 'arg-arrays fast)) 0)
      (check-equal? (second (assq 'arg-arrays fallback)) 0)
      (check-equal? (length (regexp-match* #rx"[(]global [$]shared-empty-args " wat)) 1)
      (check-regexp-match #rx"[(]global.get [$]shared-empty-args[)]" wat)
      (check-equal? (second (assq 'invocations fast)) 1)
      (check-equal? results '(42 42 7 () (1 2) missing extra not-procedure done))
      (check-equal? (length (regexp-match* #rx"[(]func [$]dispatch-nullary " wat)) 1)
      (check-regexp-match #rx"[(]return_call [$]dispatch-nullary " wat)
      (check-regexp-match #rx"[(]return_call_ref [$]NullaryClosureCode " wat))

    (test-case (format "selective nullary dispatch retains checked fallback and captures ~a" lane)
      (define source (build-path work "selective-nullary.rkt"))
      (write-program source
        '(let ()
           (define (make-readers x)
             (vector (lambda () x) (lambda () (+ x 1)) (lambda () (+ x 2))
                     (lambda () (+ x 3)) (lambda () (+ x 4)) (lambda () (+ x 5))))
           (define readers (make-readers 37))
           (define (read-at i) ((vector-ref readers i)))
           (webracket-debug-allocation-budget! 1000)
           (let* ([a (read-at 0)] [b (read-at 5)]
                  [counts (webracket-debug-allocation-counters)])
             (list a b counts
                   (apply (vector-ref readers 3) '())
                   (with-handlers ([exn:fail:contract:arity? (lambda (_) 'extra)])
                     ((vector-ref readers 1) 0))))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "selective-nullary-~a" lane))
                         cache lane #t))
      (check-equal? status 0 stderr)
      (match-define (list 37 42 counts 40 'extra) (read (open-input-string stdout)))
      (check-equal? (second (assq 'arg-arrays counts)) 0)
      (check-false (regexp-match? #rx"[(]type [$]NullaryClosureCode[)]" wat)))

    (test-case (format "unary indirect calls allocate only on fallback ~a" lane)
      (define source (build-path work "unary-indirect.rkt"))
      (write-program source
        '(begin
           (define (make-step k) (lambda (x) (+ k x)))
           (define step (make-step 2))
           (define (run f)
             (webracket-debug-allocation-budget! 1000)
             (webracket-debug-invoke-budget! 1000)
             (let* ([v (f 40)] [counts (webracket-debug-allocation-counters)])
               (webracket-debug-invoke-budget! 0)
               (list v counts)))
           (define seen '())
           (define (mark tag value) (set! seen (cons tag seen)) value)
           (define choose (case-lambda [(x) (step x)] [(x y) (- x y)]))
           (define (invoke f) (f 40))
           (define recur #f)
           (set! recur (lambda (n) (if (zero? n) 'done (recur (sub1 n)))))
           (list (run step) (run add1)
                 ((mark 'operator step) (mark 'argument 5)) (reverse seen)
                 (map step '(1 2)) (apply step '(3))
                 (choose 4) (apply choose '(9 2)) ((lambda rest rest) 7)
                 (with-handlers ([exn:fail:contract:arity? (lambda (e) 'wrong-count)])
                   (apply step '()))
                 (with-handlers ([exn:fail:contract:arity? (lambda (e) 'wrong-target)])
                   (invoke (lambda (x y) x)))
                 (recur 100000))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "unary-~a" lane))
                         cache lane #t #:extra-flags '("--debug-procedures")))
      (check-equal? status 0 stderr)
      (match-define (list* (list 42 fast) (list 41 fallback) results)
        (read (open-input-string stdout)))
      (check-equal? (second (assq 'arg-arrays fast)) 0)
      (check-equal? (second (assq 'arg-arrays fallback)) 1)
      (check-equal? (second (assq 'invocations fast)) 2)
      (check-equal? results '(7 (operator argument) (3 4) 5 6 7 (7) wrong-count wrong-target done))
      (check-regexp-match #rx"[(]return_call [$]dispatch-unary " wat)
      (check-regexp-match #rx"[(]return_call_ref [$]UnaryClosureCode " wat))

    (test-case (format "binary dispatch preserves operands and probes ~a" lane)
      (define source (build-path work "binary-indirect.rkt"))
      (write-program source
        '(let ()
           (define (make-step k) (lambda (x y) (+ k (- x y))))
           (define step (make-step 12))
           (define (run f)
             (webracket-debug-allocation-budget! 1000)
             (webracket-debug-invoke-budget! 1000)
             (let* ([answer (f 40 10)] [counts (webracket-debug-allocation-counters)])
               (webracket-debug-invoke-budget! 0)
               (list answer counts)))
           (define seen '())
           (define (mark tag value) (set! seen (cons tag seen)) value)
           (define (send f a b) (f a b))
           (define choose (case-lambda [(x) x] [(x y) (step x y)]))
           (define (bounce me n) (if (zero? n) 'done (me me (sub1 n))))
           (list (run step) (run +) (run *)
                 ((mark 'operator step) (mark 'left 9) (mark 'right 4)) (reverse seen)
                 (map step '(4 7) '(1 2)) (apply step '(10 3))
                 (send choose 6 2) (apply choose '(8 3))
                 (send (lambda (a . rest) rest) 7 8)
                 (with-handlers ([exn:fail:contract:arity? (lambda (e) 'missing)])
                   (apply step '(4)))
                 (with-handlers ([exn:fail:contract:arity? (lambda (e) 'extra)])
                   (send (lambda (x) x) 4 5))
                 (send bounce bounce 200000))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "binary-~a" lane))
                         cache lane #t #:extra-flags '("--debug-procedures")))
      (check-equal? status 0 stderr)
      (match-define (list* (list 42 fast) (list 50 addition) (list 400 fallback) results)
        (read (open-input-string stdout)))
      (check-equal? (second (assq 'arg-arrays fast)) 0)
      (check-equal? (second (assq 'arg-arrays addition)) 0)
      (check-equal? (second (assq 'arg-arrays fallback)) 1)
      ;; The generated body already records this invocation.
      (check-equal? (second (assq 'invocations fast)) 1)
      (check-equal? (second (assq 'invocations addition)) 1)
      (check-equal? (second (assq 'invocations fallback)) 0)
      (check-equal? results '(17 (operator left right) (15 17) 19 16 17 (8) missing extra done))
      (check-regexp-match #rx"[(]return_call [$]dispatch-binary " wat)
      (check-regexp-match #rx"[(]return_call_ref [$]BinaryClosureCode " wat))

    (test-case (format "ternary dispatch preserves operands and probes ~a" lane)
      (define source (build-path work "ternary-indirect.rkt"))
      (write-program source
        '(let ()
           (define (make-step k) (lambda (x y z) (+ k (- x (- y z)))))
           (define step (make-step 10))
           (define (run f)
             (webracket-debug-allocation-budget! 1000)
             (webracket-debug-invoke-budget! 1000)
             (let* ([answer (f 40 10 2)] [counts (webracket-debug-allocation-counters)])
               (webracket-debug-invoke-budget! 0)
               (list answer counts)))
           (define seen '())
           (define (mark tag value) (set! seen (cons tag seen)) value)
           (define (send f a b c) (f a b c))
           (define choose (case-lambda [() 0] [(x y z) (step x y z)]))
           (define (bounce me n acc)
             (if (zero? n) acc (me me (sub1 n) (add1 acc))))
           (list (run step) (run +)
                 ((mark 'operator step) (mark 'first 9) (mark 'second 4) (mark 'third 2))
                 (reverse seen) (apply step '(10 3 2))
                 (send choose 6 2 3) (apply choose '(8 3 2))
                 (send (lambda (x . rest) rest) 7 8 9)
                 (with-handlers ([exn:fail:contract:arity? (lambda (e) 'missing)])
                   (apply step '(1)))
                 (with-handlers ([exn:fail:contract:arity? (lambda (e) 'extra)])
                   (send (lambda (x y) x) 1 2 3))
                 (send bounce bounce 200000 0))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "ternary-~a" lane))
                         cache lane #t #:extra-flags '("--debug-procedures")))
      (check-equal? status 0 stderr)
      (match-define (list* (list 42 fast) (list 52 fallback) results)
        (read (open-input-string stdout)))
      (check-equal? (second (assq 'arg-arrays fast)) 0)
      (check-equal? (second (assq 'arg-arrays fallback)) 1)
      (check-equal? (second (assq 'invocations fast)) 1)
      (check-equal? (second (assq 'invocations fallback)) 0)
      (check-equal? results '(17 (operator first second third) 19 17 17 (8 9) missing extra 200000))
      (check-regexp-match #rx"[(]return_call [$]dispatch-ternary " wat)
      (check-regexp-match #rx"[(]return_call_ref [$]TernaryClosureCode " wat))

    (test-case (format "structure procedures use scalar operands ~a" lane)
      (define source (build-path work "unary-structures.rkt"))
      (write-program source
        '(let ()
           (struct point (x) #:mutable)
           (struct colored point (color))
           (define p (point 5))
           (define c (colored 7 'blue))
           (define-values (type make-item item? indexed-ref indexed-set!)
             (make-struct-type 'item #f 2 0))
           (define item (make-item 10 20))
           (define get-second (make-struct-field-accessor indexed-ref 1 'second))
           ;; Read both inherited and local fields. Take snapshots before
           ;; exercising the generic apply and callback paths.
           (webracket-debug-allocation-budget! 1000)
           (webracket-debug-invoke-budget! 1000)
           (let* ([yes (point? c)] [no (colored? p)] [other (point? 42)]
                  [x (point-x c)] [color (colored-color c)] [field (get-second item)]
                  [unary (webracket-debug-allocation-counters)]
                  [changed (set-point-x! c 8)]
                  [updated (webracket-debug-allocation-counters)]
                  [stored (indexed-set! item 0 42)]
                  [indexed (indexed-ref item 0)]
                  [both (webracket-debug-allocation-counters)])
             (webracket-debug-invoke-budget! 0)
             (list unary updated both (void? changed) (void? stored) yes no other x color field indexed
                   (map point-x (list p c)) (apply colored-color (list c))
                   (apply point? (list c)) (procedure-arity indexed-ref)
                   (procedure-arity get-second)
                   (with-handlers ([exn:fail:contract? (lambda (e) 'wrong-type)])
                     (colored-color p))
                   (with-handlers ([exn:fail:contract:arity? (lambda (e) 'missing)])
                     (apply point? '()))
                   (with-handlers ([exn:fail:contract:arity? (lambda (e) 'extra)])
                     (get-second item 0))
                   (with-handlers ([exn:fail:contract:arity? (lambda (e) 'indexed)])
                     (indexed-ref item))))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "unary-structures-~a" lane))
                         cache lane #t #:extra-flags '("--debug-procedures")))
      (check-equal? status 0 stderr)
      (match-define (list* unary updated both results) (read (open-input-string stdout)))
      (check-equal? (second (assq 'arg-arrays unary)) 0)
      (check-equal? (second (assq 'invocations unary)) 6)
      (check-equal? (second (assq 'arg-arrays updated)) 0)
      (check-equal? (second (assq 'invocations updated)) 7)
      (check-equal? (second (assq 'arg-arrays both)) 0)
      (check-equal? (second (assq 'invocations both)) 9)
      (check-equal? results '(#t #t #t #f #f 7 blue 20 42 (5 8) blue #t 2 1 wrong-type missing extra indexed)))

    (test-case (format "direct scalar arguments and checked fallbacks ~a" lane)
      (define source (build-path work "direct-arguments.rkt"))
      (write-program source
        '(begin
           (define seen '())
           (define (mark x) (set! seen (cons x seen)) x)
           (define (run seed)
             (let ([x seed])
               ((lambda (a b) (set! x (+ x a))) (mark 3) (mark 4))
               (list ((lambda () x)) ((lambda (a) (+ x a)) 5)
                     ((lambda (a b) (- a b)) (mark 9) (mark 2)))))
           (define (choose)
             (let ([f (case-lambda [() 0] [(x) (add1 x)] [(x y) (- x y)])])
               (list (f) (f 10) (f 8 3) (apply f '(7 1)))))
           (define (loop-test)
             (let loop ([n 100000] [acc 0])
               (if (zero? n) acc (loop (sub1 n) (add1 acc)))))
           (list (run 10) (reverse seen) (choose) (loop-test)
                 ((lambda (x . rest) rest) 1 2)
                 ((lambda (a b c) (list a b c)) 7 8 9)
                 (with-handlers ([exn:fail:contract:arity? (lambda (e) 'arity)])
                   ((lambda (x y) x) 1)))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "scalar-~a" lane))
                         cache lane #t #:extra-flags '("--debug-procedures")))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout))
                    '((13 18 7) (3 4 9 2) (0 11 5 6) 100000 (2) (7 8 9) arity))
      (check-regexp-match #rx"[(]call [$]label[.][0-9]+[.]scalar " wat))

    (test-case (format "non-escaping tail helpers carry one to three captures ~a" lane)
      (define source (build-path work "tail-helpers.rkt"))
      (write-program source
        '(let ()
           (define (carry a b step)
             (define (go n)
               (if (zero? n) (list a b (step)) (go (sub1 n))))
             (go 200000))
           (define (bump n)
             (define (again k)
               (if (zero? k) n (begin (set! n (add1 n)) (again (sub1 k)))))
             (again 3))
           (define (ordered x)
             (define (next) (set! x (add1 x)) x)
             (define (walk i j)
               (if (> i 4) (list i j x) (walk (next) (next))))
             (walk 0 0))
           (define (escape a)
             (define (leak n) (if (zero? n) leak (leak (sub1 n))))
             (leak a))
           (define (nested a)
             (define (parent n)
               (if (zero? n) (lambda () (parent 0)) (parent (sub1 n))))
             (parent a))
           (define (sum a)
             (define (non-tail n) (if (zero? n) a (+ n (non-tail (sub1 n)))))
             (non-tail 5))
           (define (bad a)
             (define (wrong n) (if (zero? n) a (wrong (sub1 n))))
             (wrong 1 2))
           (define (mutable a)
             (define (change n) (if (zero? n) a (change (sub1 n))))
             (set! change (lambda (n) (+ 22 a)))
             (change 4))
           (define (wide a b c d)
             (define (four n) (if (zero? n) (list a b c d) (four (sub1 n))))
             (four 2))
           (define f (escape 3))
           (list (carry 1 2 (lambda () 3)) (bump 7) (ordered 0)
                 (eq? f (f 3)) (procedure? ((nested 4))) (sum 10)
                 (with-handlers ([exn:fail:contract:arity? (lambda (e) 'wrong)]) (bad 4))
                 (mutable 3) (wide 4 3 2 1))))
      (for ([mode '(ordinary allocations procedures)])
        (define-values (status stdout stderr wat)
          (compile-and-run source (build-path work (format "helpers-~a-~a" lane mode))
                           cache lane (eq? mode 'allocations)
                           #:extra-flags (if (eq? mode 'procedures) '("--debug-procedures") '())))
        (check-equal? status 0 stderr)
        (check-equal? (read (open-input-string stdout))
                      '((1 2 3) 10 (5 6 6) #t #t 25 wrong 25 (4 3 2 1)))
        (define widths
          (regexp-match* #rx"[(]func [$]label[.][0-9]+[.]env([1-3])[.]scalar "
                         wat #:match-select cadr))
        (check-equal? (sort widths string<?) (if (eq? mode 'ordinary) '("1" "2" "3") '()))
        ;; The returned lambda calls parent directly. It needs no environment
        ;; for parent itself. Debug modes retain the observable allocations.
        (for ([name '(go again walk parent)])
          (check-equal? (string-contains? wat (format "(global.get $symbol:~a)" name))
                        (not (eq? mode 'ordinary)) (symbol->string name)))
        (for ([name '(leak non-tail wrong change four)])
          (check-true (string-contains? wat (format "(global.get $symbol:~a)" name))
                      (symbol->string name)))))

    (test-case (format "non-escaping callbacks share only compatible tail workers ~a" lane)
      (define source (build-path work "callbacks.rkt"))
      (write-program source
        '(let ()
           (define (all f xs)
             (if (null? xs) #t
                 (let loop ([xs xs])
                   (define rest (cdr xs))
                   (if (null? rest)
                       (f (car xs))
                       (and (f (car xs)) (loop rest))))))
           (define (fold f n)
             (let loop ([k n] [acc 0])
               (if (zero? k) acc (loop (sub1 k) (f k acc)))))
           (define (leak f xs)
             (let loop ([xs xs])
               (if (null? xs) f (if (f (car xs)) (loop (cdr xs)) #f))))
           (define (exercise limit)
             (define seen '())
             ;; Only this callback captures two values. Its code is called directly.
             (define (short xs)
               (all (lambda (x) (set! seen (cons x seen)) (and (< x limit) x)) xs))
             (define (final xs)
               (all (lambda (x) (if (= x limit) (values x limit) x)) xs))
             (define (offset xs) (all (lambda (x) (+ x limit)) xs))
             (define (bad xs) (all (lambda (x y) (+ limit x y)) xs))
             (define (wide a b c d)
               (all (lambda (x) (list a b c d x)) '(7)))
             (define escaped (leak (lambda (x) (+ x limit)) '(1 2)))
             (list (short '()) seen (short '(1 2 3 4)) seen (short '(1 2)) seen
                   (let-values ([(x y) (final '(1 2 3))]) (list x y))
                   (with-handlers ([exn:fail:contract:arity? (lambda (e) 'wrong-values)])
                     (final '(3 4)))
                   (offset '(1 2 3)) (bad '())
                   (with-handlers ([exn:fail:contract:arity? (lambda (e) 'bad-arity)])
                     (bad '(1)))
                   (escaped 4) (wide 1 2 3 4) (all add1 '(1 2 3))
                   (fold (lambda (k acc) (+ acc limit)) 100000)
                   (fold (lambda (k acc) (- acc limit)) 3)))
           (exercise 3)))
      (for ([mode '(ordinary allocations procedures)])
        (define-values (status stdout stderr wat)
          (compile-and-run source (build-path work (format "callbacks-~a-~a" lane mode))
                           cache lane (eq? mode 'allocations)
                           #:extra-flags (if (eq? mode 'procedures) '("--debug-procedures") '())))
        (check-equal? status 0 stderr)
        (check-equal? (read (open-input-string stdout))
                      '(#t () #f (3 2 1) 2 (2 1 3 2 1) (3 3) wrong-values
                           6 #t bad-arity 7 (1 2 3 4 7) 4 300000 -9))
        (define ordinary? (eq? mode 'ordinary))
        (check-equal? (length (regexp-match* #rx"[(]func [$]label[.]lp[0-9]+[.]env" wat))
                      (if ordinary? 3 0))
        (check-equal? (length (regexp-match* #rx"[(]func [$]label[.]cb[0-9]+[.]env" wat))
                      (if ordinary? 5 0))
        (for ([pattern '(#rx"[(]return_call_ref [$]Prim2 [(]local.get [$]cb0"
                         #rx"[(]call_ref [$]Prim3 [(]local.get [$]cb0"
                         #rx"[(]return_call [$]label[.]cb[0-9]+[.]env2[.]scalar [(]local.get [$]cb0")])
          (check-equal? (regexp-match? pattern wat) ordinary?))))

    (test-case (format "a second-argument predicate can short-circuit a local loop ~a" lane)
      (define source (build-path work "predicate-loop.rkt"))
      (write-program source
        '(let ()
           (define (all-before n ok?)
             (let loop ([i 0])
               (or (= i n) (and (ok? i) (loop (add1 i))))))
           (define (exercise limit)
             (define seen '())
             (define answer
               (all-before (begin (set! seen '(start)) 8)
                           (lambda (x) (set! seen (cons x seen)) (< x limit))))
             (list answer seen))
           (exercise 2)))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "predicate-loop-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) '(#f (2 1 0 start)))
      (check-regexp-match #rx"[(]call [$]label[.]cb[0-9]+[.]env2[.]scalar " wat))

    (test-case (format "recursive parser callbacks retry and preserve escaping values ~a" lane)
      (define source (build-path work "recursive-parser.rkt"))
      (for ([mode '(normal store debug)])
        ;; Both alternatives start with a. The second must retry from the
        ;; original position, including after several successful repetitions.
        (write-program source
          `(let ()
             (define saved (box #f))
             (define (literal ch)
               (lambda (text i accept)
                 (and (< i (string-length text))
                      (char=? (string-ref text i) ch)
                      (accept (+ i 1)))))
             (define (seq p q)
               (lambda (text i accept) (p text i (lambda (j) (q text j accept)))))
             (define (either p q)
               (lambda (text i accept) (or (p text i accept) (q text i accept))))
             (define (many p)
               (define (repeat text i accept)
                 ,@(if (eq? mode 'store) '((set-box! saved accept)) '())
                 (or (accept i) (p text i (lambda (j) (repeat text j accept)))))
               repeat)
             (define (count input)
               (define a (literal #\a))
               (define pair (either (seq a (literal #\b)) (seq a (literal #\c))))
               (define parse (seq (many pair) (literal #\d)))
               (let loop ([xs input] [hits 0])
                 (if (null? xs)
                     hits
                     (let* ([text (car xs)]
                            [ok? (parse text 0 (lambda (end) (= end (string-length text))))])
                       (loop (cdr xs) (if ok? (+ hits 1) hits))))))
             (define hits (count '("d" "acd" "ab" "acdd" "" "ad" "abd" "acabacd")))
             (list hits ,(if (eq? mode 'store) '((unbox saved) 6) #t))))
        (define-values (status stdout stderr wat)
          (compile-and-run source (build-path work (format "parser-~a-~a" lane mode))
                           cache lane (eq? mode 'debug)))
        (check-equal? status 0 stderr)
        (check-equal? (read (open-input-string stdout)) '(4 #t))
        ;; The five pure forwarding workers should have disappeared.
        (check-equal? (length (regexp-match* #rx"[(]func [$]virtual[.]" wat))
                      (if (eq? mode 'normal) 6 0))))

    (test-case (format "effect-only loop callbacks share code and discard any value count ~a" lane)
      (define source (build-path work "effect-loop.rkt"))
      (write-program source
        '(let ()
           (define (visit n f)
             (do ([i 0 (add1 i)]) ((= i n) 'done)
               (f i)))
           (define (exercise n)
             (define seen '())
             (list (visit n (lambda (x) (set! seen (cons x seen)) (values)))
                   (visit n (lambda (x) (set! seen (cons (add1 x) seen)) (values x x)))
                   seen))
           (exercise 3)))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "effect-loop-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) '(done done (3 2 1 2 1 0)))
      (check-equal? (length (regexp-match* #rx"[(]func [$]label[.]lp[0-9]+[.]env" wat)) 1)
      (check-regexp-match #rx"[(]drop [(]call_ref [$]Prim2 [(]local.get [$]cb0" wat))

    (test-case (format "five through nine direct operands retain order and tail calls ~a" lane)
      (define source (build-path work "nine-direct.rkt"))
      (write-program source
        '(let ()
           (define seen '())
           (define (mark x) (set! seen (cons x seen)) x)
           (define (finish a b c d e) (list a b c d e))
           (define (rotate n a b c d e f g h)
             (if (zero? n) (finish a b c d h) (rotate (sub1 n) b c d e f g h a)))
           (define (pack a b c d e f g h i) (list i a))
           (webracket-debug-allocation-budget! 1000)
           (let* ([answer (rotate 100001 (mark 1) (mark 2) (mark 3) (mark 4)
                                  (mark 5) (mark 6) (mark 7) (mark 8))]
                  [counts (webracket-debug-allocation-counters)])
             (list counts answer (reverse seen)
                   (apply pack '(1 2 3 4 5 6 7 8 9))
                   (with-handlers ([exn:fail:contract:arity? (lambda (_) 'wrong)])
                     (apply pack '(1 2 3 4 5 6 7 8)))))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "nine-direct-~a" lane))
                         cache lane #t #:extra-flags '("--debug-procedures")))
      (check-equal? status 0 stderr)
      (match-define (cons counts results) (read (open-input-string stdout)))
      (check-equal? (second (assq 'arg-arrays counts)) 0)
      (check-equal? results '((2 3 4 5 1) (1 2 3 4 5 6 7 8) (9 1) wrong)))

    (test-case (format "wide direct calls preserve effects, tail calls and checked entries ~a" lane)
      (define source (build-path work "sixteen-direct.rkt"))
      (write-program source
        '(let ()
           (define seen '())
           (define (mark x) (set! seen (cons x seen)) x)
           (define (rotate n a b c d e f g h i j k)
             (if (zero? n) (values a k) (rotate (sub1 n) b c d e f g h i j k a)))
           (define (ends a b c d e f g h i j k l m n o p) (cons a p))
           ;; Passing the procedure to apply makes it escape. Use a separate
           ;; binding to exercise that checked path outside the direct count.
           (define (packed a b c d e f g h i j k l m n o p) (cons p a))
           (define (rest a . xs) xs)
           (webracket-debug-allocation-budget! 1000)
           (define-values (first last) (rotate 110001 1 2 3 4 5 6 7 8 9 10 11))
           (define pair (ends (mark 1) (mark 2) (mark 3) (mark 4)
                              (mark 5) (mark 6) (mark 7) (mark 8)
                              (mark 9) (mark 10) (mark 11) (mark 12)
                              (mark 13) (mark 14) (mark 15) (mark 16)))
           (define counts (webracket-debug-allocation-counters))
           (list counts first last pair (reverse seen)
                 (packed 1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16)
                 (apply packed '(1 2 3 4 5 6 7 8 9 10 11 12 13 14 15 16))
                 (rest 1 2 3 4 5 6 7 8 9 10 11 12)
                 (with-handlers ([exn:fail:contract:arity? (lambda (_) 'wrong)])
                   (apply packed '(1 2 3 4 5 6 7 8 9 10 11 12))))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "sixteen-direct-~a" lane))
                         cache lane #t))
      (check-equal? status 0 stderr)
      (match-define (cons counts results) (read (open-input-string stdout)))
      (check-equal? (second (assq 'arg-arrays counts)) 0)
      (check-equal? results
                    (list 2 1 '(1 . 16) (range 1 17) '(16 . 1) '(16 . 1) (range 2 13) 'wrong)))

    (test-case (format "map dispatches exact unary primitives without argument arrays ~a" lane)
      (define source (build-path work "map-primitive.rkt"))
      (write-program source
        '(let ()
           (define (use f xs) (map f xs))
           (define rows '((1 2) () (3) (3)))
           (webracket-debug-allocation-budget! 1000)
           (webracket-debug-invoke-budget! 1000)
           (let* ([vectors (map list->vector rows)]
                  [counts (webracket-debug-allocation-counters)])
             (webracket-debug-invoke-budget! 0)
             (vector-set! (caddr vectors) 0 42)
             (list counts vectors (use list->vector '()) (use add1 '(1 2))
                   (use list '(1 2)) (use + '(1 2)) (use make-vector '(0))
                   (let ([list->vector (lambda (x) (car x))])
                     (map list->vector '((a) (b))))
                   (with-handlers ([exn:fail:contract? (lambda (_) 'bad-row)])
                     (use list->vector '((ok) 5)))
                   (with-handlers ([exn:fail:contract? (lambda (_) 'improper)])
                     (use list->vector '((ok) . 5)))
                   (with-handlers ([exn:fail:contract:arity? (lambda (_) 'wrong)])
                     (map list->vector '((1)) '((2))))))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "map-primitive-~a" lane))
                         cache lane #t #:extra-flags '("--debug-procedures")))
      (check-equal? status 0 stderr)
      (match-define (cons counts results) (read (open-input-string stdout)))
      (check-equal? (second (assq 'arg-arrays counts)) 0)
      (check-equal? (second (assq 'invocations counts)) 4)
      (check-equal? results '((#(1 2) #() #(42) #(3)) () (2 3) ((1) (2)) (1 2) (#())
                             (a b) bad-row improper wrong)))

    (test-case (format "map requires exactly one result per callback ~a" lane)
      (define source (build-path work "map-values.rkt"))
      (define program
        '(let ()
           (define seen '())
           (define (check thunk)
             (with-handlers ([exn:fail:contract:arity? (lambda (_) 'wrong-count)])
               (thunk)
               'missed))
           (define (visit x)
             (set! seen (cons x seen))
             (if (= x 2) (values x x) (values x)))
           (list (map values '(1 2))
                 (map (lambda (x) (values (+ 1 x))) '(1 2))
                 (map integer-sqrt/remainder '())
                 (check (lambda () (map integer-sqrt/remainder '(17))))
                 (check (lambda () (map (lambda (x) (values)) '(1))))
                 (check (lambda () (map visit '(1 2 3))))
                 (check (lambda () (map values '(1) '(2))))
                 (check (lambda () (map (lambda (x y) (values)) '(1) '(2))))
                 (void? (for-each (lambda (x) (values)) '(1)))
                 (void? (for-each integer-sqrt/remainder '(17)))
                 (reverse seen))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "map-values-~a" lane)) cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace))))

    (test-case (format "andmap and ormap test one value and forward the final call ~a" lane)
      (define source (build-path work "short-circuit-values.rkt"))
      (define program
        '(let ()
           (define seen '())
           (define (check thunk)
             (with-handlers ([exn:fail:contract:arity? (lambda (_) 'wrong-count)]
                             [exn:fail:contract? (lambda (_) 'bad-list)])
               (call-with-values thunk list)))
           (define (mark x) (set! seen (cons x seen)) x)
           (define (many x) (mark x) (values x x))
           (define (none x) (mark x) (values))
           (list (check (lambda () (andmap many '(1 2))))
                 (check (lambda () (ormap many '(3 4))))
                 (check (lambda () (andmap none '(5 6))))
                 (check (lambda () (ormap none '(7 8))))
                 (check (lambda () (andmap many '(9))))
                 (check (lambda () (ormap none '(10))))
                 (check (lambda () (andmap (lambda (x y) (if x (values x y) #t))
                                           '(#f 1) '(2 3))))
                 (check (lambda () (ormap (lambda (x y) (if x (values x y) #f))
                                          '(#f 4) '(5 6))))
                 (andmap mark '(#f skipped)) (ormap mark '(ok skipped))
                 (andmap mark '()) (ormap mark '())
                 (check (lambda () (andmap cons '() '(1))))
                 (check (lambda () (ormap mark '(a . b))))
                 (reverse seen))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "short-circuit-values-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace))))

    (test-case (format "list callbacks preserve effects, errors and generic calls ~a" lane)
      (define source (build-path work "single-list.rkt"))
      (write-program source
        '(let ()
           (define seen '())
           (define (record x) (set! seen (cons x seen)) x)
           (define (offset n) (lambda (x) (record (+ x n))))
           (define (combine n)
             (lambda (x y) (record (+ n x y)) (values x y)))
           (define (visit proc xs ys) (for-each proc xs ys))
           (define f (offset 10))
           (define g (case-lambda [(x) (list x)] [(x y) (+ x y)]))
           (list (map f '()) (map f '(1 2))
                 (void? (for-each f '(3 4)))
                 (void? (for-each f '()))
                 (with-handlers ([exn:fail:contract? (lambda (_) 'bad-map)]) (map f 1))
                 (with-handlers ([exn:fail:contract? (lambda (_) 'bad-each)]) (for-each f #f))
                 (map cdr '((a b) (c d)))
                 (map (lambda (x) (map f x)) '((5) (6)))
                 (with-handlers ([exn:fail:contract? (lambda (_) 'stopped)])
                   (map (lambda (x) (record x) (car x)) '((a) #f (unreached))))
                 (map (lambda (x) (cons x x)) '(a b))
                 (map g '(7)) (map g '(1 2) '(3 4))
                 (void? (for-each (lambda (x y) (record (+ x y))) '(5) '(6)))
                 (with-handlers ([exn:fail:contract? (lambda (_) 'bad)])
                   (map cdr '(1)))
                 (with-handlers ([exn:fail:contract:arity? (lambda (_) 'wrong)])
                   (for-each (lambda (x y) x) '(1)))
                 (map cadr '((a b) (c d)))
                 (map cadr '())
                 (with-handlers ([exn:fail:contract? (lambda (_) 'short)])
                   (map cadr '((a b) (c))))
                 (void? (visit (combine 10) '(1 2) '(3 4)))
                 (void? (visit (combine 20) '() '()))
                 (void? (visit (lambda xs (record xs)) '(1) '(2)))
                 (with-handlers ([exn:fail:contract? (lambda (_) 'interrupted)])
                   (visit (lambda (x y) (record x) (car y)) '(a b c) '((ok) #f (late))))
                 (reverse seen))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "single-list-~a" lane)) cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout))
                    '(() (11 12) #t #t bad-map bad-each ((b) (d)) ((15) (16)) stopped ((a . a) (b . b))
                         ((7)) (4 6) #t bad wrong (b d) () short #t #t #t interrupted
                         (11 12 13 14 15 16 (a) #f 11 14 16 (1 2) a b)))
      (when (eq? lane 'monolithic)
        (check-regexp-match #rx"struct.set [$]Pair [$]d [(]ref.as_non_null [(]local.get [$]tail" wat)
        (check-regexp-match #rx"call_ref [$]UnaryClosureCode [(]local.get [$]clos" wat)
        (check-regexp-match #rx"call_ref [$]BinaryClosureCode [(]local.get [$]clos[)]" wat)
        (check-regexp-match #rx"call_ref [$]Prim1 [(]struct.get [$]Pair" wat)))

    (test-case (format "indirect primitive guards check identity and arity ~a" lane)
      (define source (build-path work "primitive-dispatch.rkt"))
      (write-program source
        '(let ()
           (define (one f x) (f x))
           (define (two f x y) (f x y))
           (define (shadow car append)
             (list (one car '(a b)) (two append 'x 'y)))
           (webracket-debug-allocation-budget! 1000)
           (let* ([a (one car '(a b))]
                  [b (one cadr '(a b))]
                  [c (two append '(x y) 'z)]
                  [lt (two < 2 3)]
                  [diff (two - 7 3)]
                  [sum (two + 7 3)]
                  [counts (webracket-debug-allocation-counters)])
             (list counts a b c lt diff sum
                   (shadow (lambda (x) 'mine) (lambda (x y) (list y x)))
                   (one append '(a))
                   (with-handlers ([exn:fail:contract? (lambda (_) 'bad)]) (one cadr '(a)))
                   (with-handlers ([exn:fail:contract:arity? (lambda (_) 'wrong)]) (two car 1 2))))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "primitive-dispatch-~a" lane))
                         cache lane #t #:extra-flags '("--debug-procedures")))
      (check-equal? status 0 stderr)
      (match-define (cons counts results) (read (open-input-string stdout)))
      (check-equal? (second (assq 'arg-arrays counts)) 0)
      (check-equal? results '(a b (x y . z) #t 4 10 (mine (y x)) (a) bad wrong))
      (for ([target '("$append/2" "$</2" "$-/2" "$+/2")])
        (check-regexp-match (regexp (regexp-quote (string-append "return_call " target " "))) wat)))

    (test-case (format "member uses scratch arguments only for a custom comparator ~a" lane)
      (define source (build-path work "member-default.rkt"))
      (write-program source
        '(let ()
           (define seen '())
           (define (same? needle elem)
             (set! seen (cons elem seen))
             (= needle elem))
           (list (member (list 2) '((1) (2) (3)))
                 (member 4 '(1 2 3)) (member 1 '())
                 (member 2 '(1 2 3) same?) (reverse seen)
                 (with-handlers ([exn:fail:contract? (lambda (_) 'wrong)])
                   (member 1 '() (lambda (x) x)))
                 (with-handlers ([exn:fail:contract? (lambda (_) 'bad)])
                   (member 1 '(1) #f)))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "member-default-~a" lane)) cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout))
                    '(((2) (3)) #f #f (2 3) (1 2) wrong bad))
      (when (eq? lane 'monolithic)
        (check-regexp-match #rx"ref.is_null [(]local.get [$]args[)]" wat)))

    (test-case (format "three and four direct operands retain order and tail calls ~a" lane)
      (define source (build-path work "wide-direct.rkt"))
      (write-program source
        '(let ()
           (define seen '())
           (define (mark x) (set! seen (cons x seen)) x)
           (define (finish a b c) (list a b c))
           (define (rotate n a b c)
             (if (zero? n) (finish a b c) (rotate (sub1 n) b c a)))
           ;; Passing rotate or finish to apply would make their calls indirect.
           (define (pack a b c d) (list d a b c))
           (webracket-debug-allocation-budget! 1000)
           (let* ([answer (rotate 100000 (mark 10) (mark 20) (mark 30))]
                  [counts (webracket-debug-allocation-counters)])
             (list counts answer (reverse seen)
                   (apply pack '(1 2 3 4))
                   (with-handlers ([exn:fail:contract:arity? (lambda (e) 'wrong)])
                     (apply pack '(1 2 3)))))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "wide-direct-~a" lane))
                         cache lane #t #:extra-flags '("--debug-procedures")))
      (check-equal? status 0 stderr)
      (match-define (cons counts results) (read (open-input-string stdout)))
      (check-equal? (second (assq 'arg-arrays counts)) 0)
      (check-equal? results '((20 30 10) (10 20 30) (4 1 2 3) wrong)))

    (test-case (format "predicate branches preserve evaluation, shadowing and tail calls ~a" lane)
      (define source (build-path work "list-branches.rkt"))
      (define program
        '(let ()
           (define seen '())
           (define (mark x) (set! seen (cons x seen)) x)
           (define (probe x)
             (if (null? (mark x)) (mark 'empty) (mark 'other)))
           (define (negated x)
             (if (not (null? (mark x))) (mark 'other) (mark 'empty)))
           (define (loop xs n)
             (if (null? xs) n (loop (cdr xs) (add1 n))))
           (define (negated-loop xs n)
             (if (not (null? xs)) (negated-loop (cdr xs) (add1 n)) n))
           (define (choose x)
             (or (null? (mark x)) (mark 'fallback)))
           (define (capture x)
             (let ([b (null? x)])
               (if b (lambda () (list b x)) (lambda () (list x b)))))
           (define (reuse x)
             (let ([b (null? x)])
               (let ([v (if b (mark 'yes) (mark 'no))])
                 (list v b))))
           (define (shorter? xs ys)
             (and (not (null? ys))
                  (or (null? xs) (shorter? (cdr xs) (cdr ys)))))
           (define (predicates x y)
             (list (or (pair? (mark x)) (mark 'atom))
                   (let ([b (not x)]) (if b b (list b x)))
                   (let ([b (eq? (mark x) (mark y))])
                     (if b (list b x) (list y b)))))
           (list (probe '()) (probe '(a)) (probe #f) (probe 0)
                 (predicates '(a) '()) (predicates #f #f) (predicates 0 1)
                 (let ([eq? (lambda (x y) 'same)]) (or (eq? 1 2) 'other))
                 (choose '()) (choose 0)
                 ((capture '())) ((capture 0))
                 (reuse '()) (reuse '(a))
                 (shorter? '(a) '(a b)) (shorter? '(a b) '(a))
                 (let ([null? (lambda (x) 'truthy)]) (or (null? 1) 'other))
                 (negated '()) (negated '(a)) (negated #f) (negated 0)
                 (if (not (not (mark 17))) 'truthy 'false)
                 (if (not (mark #f)) 'yes 'no)
                 (loop '(1 2 3) 0)
                 (negated-loop '(1 2 3) 0)
                 (let ([null? (lambda (x) x)]) (if (null? 1) 'yes 'no))
                 (let ([null? (lambda (x) #f)]) (if (not (null? '())) 'yes 'no))
                 (let ([not (lambda (x) x)]) (if (not (null? '())) 'yes 'no))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'zero)])
                   (if (not (values)) 'yes 'no))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'many)])
                   (if (not (values 1 2)) 'yes 'no))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'wrong-count)])
                   (if (null? (values 1 2)) 'empty 'other))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'wrong-count)])
                   (if (not (null? (values 1 2))) 'other 'empty))
                 (reverse seen))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "list-branches-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace))))

    (test-case (format "pair access evaluates once and preserves contract errors ~a" lane)
      (define source (build-path work "pair-access.rkt"))
      (define program
        '(let ()
           (define seen '())
           (define (mark x) (set! seen (cons x seen)) x)
           (define (head x) (car x))
           (define (tail x) (cdr x))
           (list (head '(a b)) (tail '(a b)) (head '(a . b)) (tail '(a . b))
                 (car (mark '(1 . 2))) (cdr (mark '(3 . 4)))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'bad-car)])
                   (list (car (mark '()))))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'bad-cdr)])
                   (list (cdr (mark #f))))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'wrong-count)])
                   (car (values '(a) '(b))))
                 (let ([car (lambda (x) x)] [cdr (lambda (x) #f)])
                   (list (car 1) (cdr 2)))
                 (reverse seen))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "pair-access-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace))))

    (test-case (format "conditionals check unknown producers and preserve multiple values ~a" lane)
      (define source (build-path work "branch-values.rkt"))
      (define program
        '(let ()
           (define (probe take? produce)
             (with-handlers ([exn:fail:contract? (lambda (e) 'wrong-count)])
               (let ([v (if take? (produce) 'ok)]) v)))
           (define (two) (values 1 2))
           (list (probe #f two) (probe #t two) (probe #t (lambda () (values)))
                 (probe #t (lambda () (values 'one)))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'bad-test)])
                   (not (if (two) #t #f)))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'bad-arm)])
                   (not (if #t (let ([x (two)]) x) 'ignored)))
                 (call-with-values (lambda () (if (probe #f two) (two) 0)) list))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "branch-values-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace))))

    (test-case (format "literal comparisons and mixed case dispatch ~a" lane)
      (define source (build-path work "symbol-equality.rkt"))
      (define program
        '(let ()
           (define seen '())
           (define (mark x) (set! seen (cons x seen)) x)
           (define (probe x)
             (list (equal? 'low x) (equal? x 'low)
                   (equal? 0 x) (equal? x -536870912)
                   (case x [(low high) 'symbol] [("low") 'string] [(0 1) 'axis] [else 'other])))
           (define (same? x y) (equal? x y))
           (define (copy-result f)
             (with-handlers ([exn:fail:contract? (lambda (e) 'wrong-count)])
               (let* ([x (f)] [copy x]) (equal? copy 'low))))
           (list (probe 'low) (probe 'high) (probe (string->symbol "low"))
                 (copy-result (lambda () (values)))
                 (copy-result (lambda () (values 'low)))
                 (copy-result (lambda () (values 'low 'high)))
                 (probe (string->uninterned-symbol "low")) (probe (string-copy "low"))
                 (probe 0) (probe 1) (probe -536870912) (probe #f) (probe 0.0)
                 (same? 0 0.0) (same? 0.0 0) (same? #f 0) (same? #\a #\a)
                 (same? 536870912 (+ 536870911 1)) (same? '(a 1) (list 'a 1))
                 (equal? (mark 0) 0) (equal? 1 (mark 2))
                 (equal? (mark 'low) 'low) (equal? 'low (mark 'high))
                 (equal? (list 1 2) (list 1 2))
                 (let ([equal? (lambda (a b) (list b a))]) (equal? 'low 'high))
                 (reverse seen))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "symbol-equality-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace))))

    (test-case (format "short append calls preserve order, validation and tail sharing ~a" lane)
      (define source (build-path work "short-append.rkt"))
      (define program
        '(let ()
           (define seen '())
           ;; mark : any/c -> any/c
           ;;   Record the evaluation order of the four operands.
           (define (mark x) (set! seen (cons x seen)) x)
           (define tail (list 'd))
           (define xs (append (mark '(a)) (mark '()) (mark '(c)) (mark tail)))
           (list xs (eq? (cddr xs) tail)
                 (append '(a) '(b) 'tail)
                 (append '() '() '() #f)
                 (with-handlers ([exn:fail:contract? (lambda (_) 'bad-prefix)])
                   (append '(bad . prefix) '(b) (mark 'last)))
                 (reverse seen))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "short-append-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace)))
      (check-regexp-match #px"call [$]append/2 [^()]*[(]local.get [^)]*[)] [(]call [$]append/2 " wat))

    (test-case (format "binary division preserves exact results and numeric fallbacks ~a" lane)
      (define source (build-path work "exact-division.rkt"))
      (define program
        '(let ()
           ;; divide : any/c any/c -> (or/c number? symbol?)
           ;;   Pass dynamic operands to / and distinguish zero from type errors.
           (define (divide x y)
             (with-handlers ([exn:fail:contract:divide-by-zero? (lambda (_) 'zero)]
                             [exn:fail:contract? (lambda (_) 'type)])
               (/ x y)))
           (list (divide 12 3) (divide -12 3) (divide 12 -3) (divide -12 -3)
                 (divide 0 -7) (divide 536870911 1) (divide -536870912 1)
                 (divide -536870912 -1) (divide -536870912 -536870912)
                 (divide 7 3) (divide 6 -4) (divide -7 -3)
                 (divide 536870912 2) (divide 1/2 4) (divide 2+4i 2)
                 (divide 7.5 -2.5) (divide 10.0 2) (divide 7.5 -3)
                 (divide 536870912.0 -536870912) (divide 536870911.0 536870911)
                 (divide 0.0 -3) (divide -0.0 -3) (divide -0.0 3.0)
                 (divide 1.0 0.0) (divide 1.0 -0.0) (divide 0.0 0.0)
                 (divide +inf.0 -2) (divide 2.0 -inf.0) (divide +nan.0 2)
                 (divide 0 0.0) (divide 1 0.0) (divide 1.0 1/2)
                 (divide 536870912.0 536870912) (divide 5.0 2+1i)
                 (divide 0 0) (divide 3 0) (divide 1.0 0) (divide +nan.0 0)
                 (divide #f 2) (divide 1 #t) (divide 1.0 #f) (divide 1.0 #\a))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "exact-division-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace))))

    (test-case (format "internal divmod and public quotient/remainder agree ~a" lane)
      (define source (build-path work "divmod.rkt"))
      (define program
        '(let ()
           ;; probe : exact-integer? nonzero-exact-integer? -> list?
           ;;   Observe both public results and each single-result consumer.
           (define (probe n m)
             (let-values ([(q r) (quotient/remainder n m)])
               (list q r (quotient n m) (remainder n m) (modulo n m))))
           (list (probe 0 8589934593) (probe -13 8589934593)
                 (probe -8589934593 11) (probe 8589934593 -11)
                 (probe -123456789012345678901234 -8589934593)
                 (probe 123456789012345678901234 8589934593)
                 (gcd 8589934593 3) (lcm 8589934593 9)
                 (floor -23/7) (ceiling 23/7) (round 5/2)
                 (* 11/9 27/22) (+ 11/9 5/6) (- 11/9 5/6)
                 (expt 2/3 -7) (arithmetic-shift -8589934593 -6)
                 (with-handlers ([exn:fail:contract? (lambda (_) 'zero)])
                   (probe 8589934593 0)))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "divmod-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace)))
      (when (eq? lane 'monolithic)
        (check-true
         (string-contains?
          wat "(func $integer-divmod (param $n (ref eq)) (param $m (ref eq)) (result (ref eq) (ref eq))"))))

    (test-case (format "guarded products preserve numerical and evaluation semantics ~a" lane)
      (define source (build-path work "arithmetic-chains.rkt"))
      (define program
        '(let ()
           (define seen '())
           ;; mark : any/c -> any/c
           ;;   Observe each operand and any evaluation after an error.
           (define (mark x) (set! seen (cons x seen)) x)
           ;; sum : number? number? number? -> number?
           ;;   Consume a private product with two more operands.
           (define (sum a b c)
             (+ (* (mark a) (mark b)) (mark c) 0))
           ;; update : vector? number? -> any/c
           ;;   Keep the store after the reads of both slots.
           (define (update v scale)
             (vector-set! v 0 (- (vector-ref v 0) (* scale (vector-ref v 1))))
             (vector-ref v 0))
           (list (sum 2.5 4.0 0.5) (sum 2.5 4.0 1/2)
                 (sum 536870911 3 -2) (sum 2/3 1/2 1/3)
                 (sum 0 3.5 0) (sum 2+3i 1+2i 0)
                 (eqv? (sum -0.0 2.0 0) -0.0)
                 (eqv? (sum +inf.0 0.0 3.0) +nan.0)
                 (update (vector 20.0 3.0) 4.0)
                 (update (vector 20 1/4) 4)
                 (with-handlers ([exn:fail:contract? (lambda (_) 'invalid)])
                   (sum 'bad 3.0 'unreachable))
                 (reverse seen))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "chains-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace)))
      (check-true (string-contains? wat "(call $chain-mul "))
      (check-true (string-contains? wat "(call $chain-box ")))

    (test-case (format "guarded arithmetic preserves promotion and numeric fallbacks ~a" lane)
      (define source (build-path work "guarded-arithmetic.rkt"))
      (define program
        '(let ()
           (define seen '())
           (define (mark n) (set! seen (cons n seen)) n)
           (define (probe x y)
             (list (+ x y) (- x y) (add1 x) (sub1 x) (+ x 1) (+ 1 x) (- x 1)
                   (= x y) (< x y) (<= x y) (> x y) (>= x y)))
           (list (probe 536870911 1) (probe -536870912 1)
                 (probe 536870911 -536870912) (probe -536870912 536870911)
                 (probe -536870912 -536870912) (probe 536870911 536870911)
                 (probe -536870911 -1) (probe 536870910 1)
                 (probe 536870912 1) (probe -536870913 -1)
                 (probe -2 1/2) (probe 1.5 -3) (probe 0 0)
                 (eqv? (+ (mark -0.0) 0) -0.0)
                 (+ (mark 10) (mark 20)) (+) (+ 5) (+ 1 2 3) (apply + '(4 5))
                 (let ([+ (lambda (x y) (list y x))]) (+ 1 2))
                 (reverse seen))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "arithmetic-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace))))

    (test-case (format "binary arithmetic and variadic fallbacks ~a" lane)
      (define source (build-path work "binary-arithmetic.rkt"))
      (define program
        '(let ()
           (define seen '())
           (define (mark n) (set! seen (cons n seen)) n)
           (define (probe x y)
             (list (* x y) (/ x y) (min x y) (max x y) (gcd x y) (lcm x y)))
           (define (sum x y z) (+ x y z))
           (define (bits x y)
             (list (bitwise-and x y) (bitwise-ior x y) (bitwise-xor x y)
                   (bitwise-ior x y -8) (bitwise-and x y -3 -5)))
           (list (probe -6 4) (probe -2/3 4/9) (probe 0 -7) (probe -6.0 4)
                 (sum 536870911 1 -1) (sum 1/2 1/3 1/6)
                 (sum 1e20 -1e20 1.0) (sum -0.0 -0.0 -0.0)
                 (+ (mark 3) (mark 4) (mark 5))
                 (bits -17 5) (bits 1099511627777 -9)
                 (bitwise-and) (bitwise-ior) (bitwise-xor) (bitwise-and (mark 6))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'bad-bit)])
                   (bitwise-xor (mark 'bad) (mark 8)))
                 (* (mark 536870911) (mark 3)) (* (mark 2+3i) 4)
                 (eqv? (* (mark -0.0) 3) -0.0) (* (mark 0) +inf.0)
                 (/ (mark 9) (mark 2)) (*) (* 2 3 4) (/ 4) (/ 12 2 3)
                 (min 2) (max 1 4 3) (gcd) (lcm) (apply gcd '(-6 4))
                 (let ([* (lambda (x y) (list y x))]) (* 1 2))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'bad-left)])
                   (* (mark 'bad) (mark 7)))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'bad-right)])
                   (lcm (mark 0) (mark 'bad)))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'div-zero)])
                   (/ (mark 3) (mark 0)))
                 (reverse seen))))
      (write-program source program)
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "binary-arithmetic-~a" lane))
                         cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (eval program (make-base-namespace))))

    (test-case (format "values and numeric argument handling ~a" lane)
      (define source (build-path work "values-comparisons.rkt"))
      (write-program source
        '(begin
           ;; Exercise the runtime values procedure through apply.
           (define (collect xs)
             (call-with-values (lambda () (apply values xs)) list))
           (define seen '())
           (define (mark x) (set! seen (cons x seen)) x)
           (define (compare x y)
             (list (= x y) (< x y) (> x y) (<= x y) (>= x y)))
           (define answer (- (mark 50) (mark 8)))
           (define (consume x)
             (let* ([cell (box x)]
                    [ignored (set-box! cell (mark 41))]
                    [n (unbox cell)])
               (list (void? ignored) n (< n x))))
           (list (collect '()) (collect '(1)) (collect '(2 3))
                 answer (consume answer)
                 (compare 2 2.0) (compare 3 4) (compare 5 4)
                 (< (mark 6) (mark 7))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'left)])
                   (< (mark 'bad) (mark 8)))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'right)])
                   (= 1 'bad))
                 (< 1) (< 1 2 3)
                 (with-handlers ([exn:fail:contract? (lambda (e) 'unary)])
                   (> 'bad))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'variadic)])
                   (< 2 1 'bad))
                 (- (mark 10) (mark 3))
                 (- (mark 2.5) 1)
                 (- 4) (- 12 3 2) (apply - '(10 4))
                 (let ([- (lambda (x y) (list y x))]) (- 1 2))
                 (with-handlers ([exn:fail:contract? (lambda (e) 'minus)])
                   (- (mark 'bad) (mark 9)))
                 (reverse seen))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "comparisons-~a" lane))
                         cache lane #t))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout))
                    '(() (1) (2 3) 42 (#t 41 #t)
                      (#t #f #f #t #t) (#f #t #f #t #f) (#f #f #t #f #t)
                      #t left right #t #t unary variadic
                      7 1.5 -4 7 6 (2 1) minus (50 8 41 6 7 bad 8 10 3 2.5 bad 9))))

    (test-case (format "shared procedure info preserves names, realms and captures ~a" lane)
      (define source (build-path work "procedure-info.rkt"))
      (write-program source
        '(begin
           (define (make-pair a b)
             (let ([left (lambda (x) (+ x a))]
                   [right (lambda (x) (- x b))])
               (cons left right)))
           (define pair (make-pair 10 3))
           (define f (car pair))
           (define g (cdr pair))
           (define h (procedure-rename f 'other 'test-realm))
           (define choose (case-lambda [() 0] [(x) (g x)]))
           (list (eq? f g) (object-name f) (object-name g) (object-name h)
                 (procedure-realm f) (procedure-realm g) (procedure-realm h)
                 (procedure-realm +) (procedure-arity f) (procedure-arity choose)
                 (f 7) (apply g '(7)) (h 7) (choose) (choose 7))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "info-~a" lane))
                         cache lane #t #:extra-flags '("--debug-procedures")))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout))
                    '(#f left right other racket racket test-realm racket/primitive
                         1 (0 1) 17 4 17 0 4))
      ;; Both named unary closures must actually use the same getter.
      (define getters
        (regexp-match* #rx"[(]struct.new [$]Closure1 [(]i32.const 0[)] [(]global.get [$]symbol:(left|right)[)] [(]call ([$]procedure-info[.][0-9]+)[)]"
                       wat #:match-select caddr))
      (check-equal? (length getters) 2)
      (check-equal? (first getters) (second getters)))

    (test-case (format "closed procedures omit capture storage and preserve procedure identity ~a" lane)
      (define source (build-path work "empty-environments.rkt"))
      (write-program source
        '(begin
           (define (make-closed) (lambda (x) (add1 x)))
           (webracket-debug-allocation-budget! 1000)
           (let ([a (make-closed)] [b (make-closed)])
             (list (eq? a a) (eq? a b) (a 7) (b 8)
                   (webracket-debug-allocation-counters)))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "empty-~a" lane))
                         cache lane #t))
      (check-equal? status 0 stderr)
      (define results (read (open-input-string stdout)))
      (check-equal? (take results 4) '(#t #f 8 9))
      (define counters (fifth results))
      (check-equal? (second (assq 'closures counters)) 2)
      (check-equal? (second (assq 'free-arrays counters)) 0)
      (check-false (string-contains? wat "$empty-free"))
      (check-false (string-contains? wat "(array.new_fixed $Free 0)")))

    (test-case (format "inline captures preserve shared mutation and recursion ~a" lane)
      (define source (build-path work "single-capture.rkt"))
      (write-program source
        '(begin
           (define (make-counter n)
             (cons (lambda () (set! n (add1 n)))
                   (lambda () n)))
           (define (make-loop)
             (letrec ([loop (lambda (n) (if (zero? n) loop (loop (sub1 n))))])
               loop))
           ;; The recursive calls also count their argument arrays against the budget.
           (webracket-debug-allocation-budget! 100000)
           (let ([counter (make-counter 40)] [loop (make-loop)])
             ((car counter))
             ((car counter))
             (list ((cdr counter)) (eq? loop (loop 10000))
                   (webracket-debug-allocation-counters)))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "single-~a" lane))
                         cache lane #t))
      (check-equal? status 0 stderr)
      (match-define (list value same-loop? counters) (read (open-input-string stdout)))
      (check-equal? value 42)
      (check-true same-loop?)
      (check-equal? (second (assq 'closures counters)) 3)
      (check-equal? (second (assq 'free-arrays counters)) 0)
      (check-true (string-contains? wat "(struct.new $Closure1 "))
      (check-false (string-contains? wat "(struct.set $Closure1 $free0 ")))

    (test-case (format "escaping self is the enclosing closure, including in callbacks ~a" lane)
      (define source (build-path work "recursive-self.rkt"))
      (write-program source
        '(begin
           (define (make-loop a b c)
             (letrec ([loop (lambda (n . rest)
                              (if (zero? n)
                                  (list a b c rest (lambda () loop)
                                        ((lambda (loop) loop) 'shadow))
                                  (loop (sub1 n) 'again)))])
               loop))
           (define (reassigned)
             (letrec ([f (lambda () f)])
               (let ([old f])
                 (set! f 'changed)
                 (old))))
           (webracket-debug-allocation-budget! 1000)
           (let* ([loop (make-loop 11 22 33)]
                  [other (make-loop 1 2 3)]
                  [result (loop 2)]
                  [saved ((list-ref result 4))])
             (list (eq? loop saved) (eq? other saved)
                   (car result) (cadr result) (caddr result) (list-ref result 3)
                   (list-ref result 5) (reassigned)
                   (webracket-debug-allocation-counters)))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "self-~a" lane))
                         cache lane #t))
      (check-equal? status 0 stderr)
      (define results (read (open-input-string stdout)))
      (check-equal? (take results 8) '(#t #f 11 22 33 (again) shadow changed))
      (check-equal? (second (assq 'free-arrays (last results))) 0)
      (check-true (string-contains? wat "(struct.new $Closure3 "))
      (check-false (string-contains? wat "(struct.set $Closure3 ")))

    (test-case (format "two and three inline captures share mutation and patch recursive links ~a" lane)
      (define source (build-path work "multiple-captures.rkt"))
      (write-program source
        '(begin
           (define (make-counter n step scale tag)
             (cons (lambda () (set! n (+ n step)))
                   (lambda () (list tag (* n scale)))))
           (define (make-loops a b)
             (letrec ([left  (lambda (n) (if (zero? n) a (right (sub1 n))))]
                      [right (lambda (n) (if (zero? n) (- a b) (left (sub1 n))))])
               (cons left right)))
           (define (make-wide a b c d)
             (lambda () (list a b c d)))
           (webracket-debug-allocation-budget! 1000)
           (let ([counter (make-counter 5 2 6 'scaled)] [loops (make-loops 23 7)])
             ((car counter))
             (list ((cdr counter)) ((car loops) 11) ((cdr loops) 11)
                   (webracket-debug-allocation-counters)
                   ((make-wide 1 2 3 4))
                   (webracket-debug-allocation-counters)))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "multiple-~a" lane))
                         cache lane #t))
      (check-equal? status 0 stderr)
      (match-define (list value left right small wide total) (read (open-input-string stdout)))
      (check-equal? (list value left right wide) '((scaled 42) 16 23 (1 2 3 4)))
      (check-equal? (second (assq 'closures small)) 4)
      (check-equal? (second (assq 'free-arrays small)) 0)
      (check-equal? (second (assq 'closures total)) 5)
      (check-equal? (second (assq 'free-arrays total)) 1)
      (check-true (regexp-match? #rx"[(]struct.set [$]Closure[23] [$]free" wat)))

    (test-case (format "recursive array captures and property reflection ~a" lane)
      (define source (build-path work "recursive-array.rkt"))
      (write-program source
        '(begin
           (define (make-loop a b c d)
             (letrec ([loop (lambda (n)
                              (if (zero? n)
                                  (list loop a b c d)
                                  (loop (sub1 n))))])
               loop))
           (define (make-inline a) (lambda () a))
           (define (property-procedure? f)
             (or (struct-type-property-accessor-procedure? f)
                 (struct-type-property-predicate-procedure? f)))
           (webracket-debug-allocation-budget! 1000)
           (let* ([loop (make-loop 1 2 3 4)]
                  [result (loop 10)])
             (list (eq? loop (car result)) (cdr result)
                   (property-procedure? (lambda () 0))
                   (property-procedure? (make-inline 42))
                   (property-procedure? (case-lambda [() 0] [(x) x]))
                   (property-procedure? loop)
                   (webracket-debug-allocation-counters)))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "recursive-array-~a" lane))
                         cache lane #t))
      (check-equal? status 0 stderr)
      (define results (read (open-input-string stdout)))
      (check-equal? (take results 6) '(#t (1 2 3 4) #f #f #f #f))
      (check-equal? (second (assq 'free-arrays (last results))) 1)
      (check-true (string-contains? wat "(struct.new $ArrayClosure "))
      (check-false (string-contains? wat "(array.set $Free ")))

    (test-case (format "array closures keep recursive sibling links ~a" lane)
      (define source (build-path work "recursive-siblings.rkt"))
      (write-program source
        '(begin
           (define (make-pair a b c)
             (letrec ([left (lambda () (list left right a b c))]
                      [right (lambda () (list right left c b a))])
               (cons left right)))
           (webracket-debug-allocation-budget! 1000)
           (let* ([p (make-pair 11 22 33)]
                  [l ((car p))] [r ((cdr p))])
             (list (eq? (car l) (car p)) (eq? (cadr l) (cdr p))
                   (eq? (car r) (cdr p)) (eq? (cadr r) (car p))
                   (cddr l) (cddr r) (webracket-debug-allocation-counters)))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "siblings-~a" lane))
                         cache lane #t))
      (check-equal? status 0 stderr)
      (define results (read (open-input-string stdout)))
      (check-equal? (take results 6) '(#t #t #t #t (11 22 33) (33 22 11)))
      (check-equal? (second (assq 'free-arrays (last results))) 2)
      (check-equal? (length (regexp-match* #rx"[(]array.set [$]Free " wat)) 1))

    (test-case (format "recursive case closure and arms are counted ~a" lane)
      (define source (build-path work "recursive-case.rkt"))
      (write-program source
        '(begin
           (define (make-loop)
             (letrec ([loop (case-lambda
                              [() loop]
                              [(n) (if (zero? n) (loop) (loop (sub1 n)))])])
               loop))
           (webracket-debug-allocation-budget! 1000)
           (let ([loop (make-loop)])
             (list (eq? loop (loop 10)) (webracket-debug-allocation-counters)))))
      (define-values (status stdout stderr _wat)
        (compile-and-run source (build-path work (format "case-~a" lane))
                         cache lane #t))
      (check-equal? status 0 stderr)
      (match-define (list same-loop? counters) (read (open-input-string stdout)))
      (check-true same-loop?)
      (check-equal? (second (assq 'closures counters)) 3)
      (check-equal? (second (assq 'free-arrays counters)) 0))

    (test-case (format "only private closed handlers are reused ~a" lane)
      (define source (build-path work "handlers.rkt"))
      (write-program source
        '(begin
           (define (run take?)
             (if take?
                 (with-handlers ([exn:fail? (lambda (e) 42)]) (error 'run "caught"))
                 'skipped))
           (define (capturing tag)
             (with-handlers ([exn:fail? (lambda (e) tag)]) (error 'capturing "caught")))
           (webracket-debug-allocation-budget! 1000)
           (list (run #f) (webracket-debug-allocation-counters)
                 (run #t) (webracket-debug-allocation-counters)
                 (run #t) (webracket-debug-allocation-counters)
                 (capturing 'first) (capturing 'second))))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "handlers-~a" lane))
                         cache lane #t))
      (check-equal? status 0 stderr)
      (match-define (list skipped before first-result first-counts second-result second-counts a b)
        (read (open-input-string stdout)))
      (check-equal? (list skipped first-result second-result a b) '(skipped 42 42 first second))
      ;; The protected body thunk is fresh each time. The handler is created on first use.
      (check-equal? (for/list ([counts (in-list (list before first-counts second-counts))])
                      (second (assq 'closures counts)))
                    '(0 2 3)))

    ;; Repeat the default after an instrumented compile, sharing runtime caches.
    (for ([debug? (in-list '(#f #t #f))] [iteration (in-naturals)])
      (test-case (format "original repro ~a debug=~a iteration=~a" lane debug? iteration)
        (define destination (build-path work (format "repro-~a-~a" lane iteration)))
        (define-values (status stdout stderr wat)
          (compile-and-run repro-path destination cache lane debug?))
        (check-equal? status 0 stderr)
        (check-equal? (string-trim stdout) "1")
        ;; Split output contains only the program. Its sole argument now
        ;; travels directly. The monolithic runtime retains its own probes.
        (check-equal? (regexp-match? #rx"\\(call \\$debug-allocation-tick " wat)
                      (and (eq? lane 'monolithic) debug?)))))

  (for ([lane (in-list '(monolithic split))])
    (for ([debug? (in-list '(#f #t))])
      (test-case (format "zero budget semantics ~a debug=~a" lane debug?)
        (define source (build-path work "semantics.rkt"))
        (write-program source (workload 0))
        (define-values (status stdout stderr wat)
          (compile-and-run source (build-path work (format "semantics-~a-~a" lane debug?)) cache lane debug?))
        (check-equal? status 0 stderr)
        (define result (read (open-input-string stdout)))
        (check-equal? (first result) expected-result)
        (check-equal? (second result) expected-order)
        (check-counters (third result) #f)
        (check-equal? (regexp-match? #rx"\\(call \\$debug-allocation-tick " wat) debug?)))

    (test-case (format "enabled budget counts all existing categories ~a" lane)
      (define source (build-path work "counting.rkt"))
      (write-program source (workload 100000))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "counting-~a" lane)) cache lane #t))
      (check-equal? status 0 stderr)
      (define result (read (open-input-string stdout)))
      (check-equal? (first result) expected-result)
      (check-equal? (second result) expected-order)
      (check-counters (third result) #t))

    (test-case (format "ordinary compilation specializes a known helper ~a" lane)
      (define source (build-path work "direct-default.rkt"))
      (write-program source '(let ([f (lambda (x) (add1 x))]) (f 41)))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "direct-default-~a" lane)) cache lane #f))
      (check-equal? status 0 stderr)
      (check-equal? (string-trim stdout) "42")
      (check-regexp-match #rx"[(]call [$]label[.][0-9]+[.]known0[.]scalar " wat))

    (for ([debug? (in-list '(#f #t))])
      (test-case (format "positive budget ~a debug=~a" lane debug?)
        (define source (build-path work "budget.rkt"))
        (write-program source
          '(begin (webracket-debug-allocation-budget! 1) (make-vector 1) 999))
        (define-values (status stdout stderr wat)
          (compile-and-run source (build-path work (format "budget-~a-~a" lane debug?)) cache lane debug?))
        (check-not-equal? status 0)
        (check-false (string-contains? stdout "999"))
        (if debug?
            (check-regexp-match #rx"unreachable" stderr)
            (check-regexp-match #rx"allocation instrumentation is disabled; recompile with --debug-allocations"
                                (string-append stdout stderr)))))

    (test-case (format "zero disables counting and resets counters ~a" lane)
      (define source (build-path work "reset.rkt"))
      (write-program source
        '(begin (webracket-debug-allocation-budget! 1000)
                (make-vector 1)
                (webracket-debug-allocation-budget! 0)
                (make-vector 1)
                (webracket-debug-allocation-counters)))
      (define-values (status stdout stderr wat)
        (compile-and-run source (build-path work (format "reset-~a" lane)) cache lane #t))
      (check-equal? status 0 stderr)
      (check-counters (read (open-input-string stdout)) #f)))

  ;; Exercise actual provider WAT and whole-output caches across mode changes.
  (define provider (build-path work "allocation-provider.rkt"))
  (define consumer (build-path work "allocation-consumer.rkt"))
  (display-to-file
   "#lang webracket/base\n(provide make-object)\n(define (make-object x) (make-vector 1 x))\n"
   provider #:exists 'truncate/replace)
  (display-to-file
   "#lang webracket/base\n(require \"allocation-provider.rkt\")\n(displayln (vector-ref (make-object 42) 0))\n"
   consumer #:exists 'truncate/replace)
  (define provider-output (build-path work "provider-output"))
  (define fragment-cache (build-path cache "provider" "module-bridge-provider-compiled-fragments"))
  (for ([debug? (in-list '(#f #t #f))] [iteration (in-naturals)])
    (test-case (format "provider and output cache mode switch ~a" iteration)
      (define-values (status stdout stderr wat)
        (compile-and-run consumer provider-output cache 'split debug?
                         #:extra-flags '("--webracket-module-bridge" "--split-runtime-provider-runtime" "--verbose")))
      (check-equal? status 0 stderr)
      (check-equal? (string-trim stdout) "42\n#<void>")
      (check-equal? (regexp-match? #rx"\\(call \\$debug-allocation-tick " wat) debug?)
      (define fragments
        (filter (lambda (p) (regexp-match? #px"^[0-9a-f]+\\.wat$"
                                          (path->string (file-name-from-path p))))
                (directory-list fragment-cache #:build? #t)))
      (check-equal? (length fragments) (if (zero? iteration) 1 2))
      (check-equal?
       (sort (for/list ([p (in-list fragments)])
               (if (regexp-match? #rx"\\(call \\$debug-allocation-tick " (file->string p)) 1 0)) <)
       (if (zero? iteration) '(0) '(0 1)))
      (when (= iteration 2)
        (check-regexp-match #rx"compiled output cache hit"
                            (file->string (build-path provider-output "compile.log")))))))
