#lang racket/base

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require racket/file racket/port racket/runtime-path racket/system rackunit
         "../pkgs/webracket-lib/compiler/private/procedure-flow.rkt"
         "../pkgs/webracket-lib/compiler/cli-lib.rkt")

(define-runtime-path repo "..")

(define program
  '(let ()
     (define (contract thunk)
       (with-handlers ([exn:fail:contract? (lambda (_) 'contract)]) (thunk)))
     (define (make seed)
       (define (recur n total)
         (if (zero? n)
             (values recur total)
             (begin (set! seed (add1 seed)) (recur (sub1 n) (+ seed total)))))
       recur)
     (define (make-sum z)
       (define (sum n)
         (if (zero? n) z (+ n (sum (sub1 n)))))
       sum)
     (define (bad n) (if (zero? n) 0 (bad)))
     (define (rest n . xs)
       (if (zero? n) xs (rest 0 n 4)))
     (define (shadow f)
       (let ([shadow (lambda () f)]) (shadow)))
     (define a (make 0))
     (define b (make 10))
     (define (run f)
       (let-values ([(again v) (f 3 0)]) (list (eq? f again) v)))
     (define (make-adder n) (lambda (x) (+ x n)))
     (define (through f x) (f x))
     (define (unknown f) (f 5))
     (define (consume g) (g (lambda (x) (* x 2))))
     (define (vary x)
       (define f (make-adder 2))
       (when x (set! f (lambda (_) 91)))
       (f 7))
     (define (package n) (cons 'tag (make-adder n)))
     (define (choose b)
       (define p (if b (cons (make-adder 1) #f) (cons (lambda (x) (* x 2)) #t)))
       ((car p) 6))
     (define (opaque p) ((cdr p) 10))
     (define (mutate)
       (define v (vector (package 2)))
       (vector-set! v 0 (cons 'tag (lambda (x) (* x 3))))
       ((cdr (vector-ref v 0)) 5))
     ;; kernel : integer? -> procedure?
     ;;   Share code across different captured environments.
     (define (kernel offset)
       (lambda (a b c d e) (+ offset a b c d e)))
     ;; captured-call : integer? -> procedure?
     ;;   Preserve the actual captured closure and the order of the read and write.
     (define (captured-call seed)
       (define f #f)
       (define (invoke ok?)
         ((if ok? f (raise 'not-ready)) 1 2 3 4 5 6))
       (set! f (lambda (a b c d e g) (+ seed a b c d e g)))
       invoke)
     ;; replace-captured : procedure? -> list?
     ;;   An external setter can change the callback and its result count.
     (define (replace-captured setter)
       (define f (lambda (x) x))
       (define (read) (add1 (f 10)))
       (define before (read))
       (setter (lambda (next) (set! f next)))
       (list before (contract read)))
     ;; shadow-raise : boolean? -> integer?
     ;;   A local procedure named raise can return another procedure.
     (define (shadow-raise ok?)
       (define (raise ignored) (lambda (x) (+ x 5)))
       ((if ok? (lambda (x) x) (raise 'ignored)) 3))
     ;; alternate : integer? -> symbol?
     ;;   Mutually recursive calls must use the initialized bindings.
     (define (alternate n)
       (letrec ([a (lambda (x) (if (zero? x) 'a (b (sub1 x))))]
                [b (lambda (x) (if (zero? x) 'b (a (sub1 x))))])
         (a n)))
     (define slots (make-vector 3))
     (define alias slots)
     ;; sample : integer? -> integer?
     ;;   Keep the default-slot guard while calling a known five-argument target.
     (define (sample i)
       (define vector-known ((vector-ref slots i) 1 2 3 4 5))
       (add1 vector-known))
     ;; sample-tail : integer? -> integer?
     ;;   Use the same guarded target in tail position.
     (define (sample-tail i) ((vector-ref alias i) 1 2 3 4 5))
     ;; sample-mixed : boolean? -> integer?
     ;;   A guarded target can still have multiple return values.
     (define (sample-mixed flag)
       (define v (make-vector 2))
       (vector-set! v 1 (lambda (x y) (if flag (values x y) x)))
       (define vector-mixed ((vector-ref v 1) 3 4))
       (add1 vector-mixed))
     ;; replace : boolean? -> integer?
     ;;   Mutate an alias that can refer to either allocation site.
     (define (replace flag)
       (define v (make-vector 1 (make-adder 2)))
       (define w (make-vector 1 (make-adder 3)))
       (vector-set! (if flag v w) 0 (lambda (n) (* n 5)))
       ((vector-ref v 0) 4))
     ;; overwrite : procedure? -> integer?
     ;;   Opaque mutation invalidates both dispatch and the single-result proof.
     (define (overwrite f)
       (define v (make-vector 1 (make-adder 4)))
       (vector-fill! v f)
       (define vector-opaque ((vector-ref v 0) 9))
       (add1 vector-opaque))
     (define (both flag x)
       (define f (if flag (lambda (v) (+ v 5)) (lambda (v) (- v 7))))
       (let ([proved (f x)]) (add1 proved)))
     (define (mixed flag x)
       (define f (if flag (lambda (v) (values v v)) (lambda (v) v)))
       (let ([unproved (f x)]) (add1 unproved)))
     (define (left n)
       (if (zero? n) 17 (right (sub1 n))))
     (define (right n)
       (if (zero? n) (values) (left (sub1 n))))
     (define (loop-a n)
       (if (zero? n) 8 (loop-b (sub1 n))))
     (define (loop-b n)
       (if (negative? n) (error 'negative) (loop-a (sub1 n))))
     (define (nested f)
       (let ([v (let ([y (f 10)]) 5)]) v))
     (define (pick b k)
       (if b (lambda (x y) (+ k x y)) (lambda (x y) (- k x y))))
     (define (dispatch f x) (f x 3))
     (define (binary b k) (add1 ((pick b k) 1 2)))
     (define (unsafe b)
       (define f (if b (pick #t 1) #f))
       (f 1 2))
     (define choose-arity
       (case-lambda
         [(g) (g 9)]
         [(g b) ((if b g (make-adder 2)) 4)]))
     (define (shadow-primitive car)
       (define project car)
       (project (cons 41 42)))
     (define (compare less? x y) (less? x y))
     (define (shadow-compare <) (< 1 2))
     (define (compare-many cmp) (cmp 1 2 3))
     (define (choose-compare b) ((if b < >) 1 2))
     (define (change-compare b)
       (define cmp <)
       (when b (set! cmp >=))
       (cmp 1 2))
     ;; filter-step : procedure? -> procedure?
     ;;   Capture the predicate through two closures, as in a transducer.
     (define (filter-step keep?)
       (lambda (next)
         (lambda (acc x)
           (define parity-known (keep? x))
           (if parity-known (next acc x) acc))))
     (define step ((filter-step even?) (lambda (acc x) (+ acc x))))
     ;; via-odd : procedure? -> procedure?
     ;;   Tail-call a captured predicate.
     (define (via-odd check) (lambda (x) (check x)))
     (define check-odd (via-odd odd?))
     ;; shadow-parity : procedure? -> any/c
     ;;   Use the lexical binding even when its name matches a primitive.
     (define (shadow-parity even?) (even? 3))
     ;; choose-parity : boolean? -> boolean?
     ;;   Keep both primitive alternatives at the same call site.
     (define (choose-parity flag) ((if flag even? odd?) 2))
     ;; change-parity : boolean? -> boolean?
     ;;   Observe the predicate after a possible assignment.
     (define (change-parity flag)
       (define pred even?)
       (when flag (set! pred odd?))
       (pred 3))
     ;; wrong-parity : procedure? -> any/c
     ;;   Exercise the generic arity check for a known unary primitive.
     (define (wrong-parity pred) (pred 1 2))
     ;; mixed-parity : boolean? -> integer?
     ;;   Require a single result even when another target returns two.
     (define (mixed-parity flag)
       (define pred (if flag even? (lambda (x) (values x x))))
       (define parity-unknown (pred 2))
       (if parity-unknown 1 0))
     ;; convert : procedure? procedure? bytes? -> bytes?
     ;;   Call the UTF-8 converters through formals, including optional arguments.
     (define (convert decode encode bs)
       (encode (decode bs #f 1) #f 0))
     ;; byte-aliases : -> list?
     ;;   Preserve the identity of an aliased value and evaluate operands once in order.
     (define (byte-aliases)
       (define make make-bytes)
       (define put bytes-set!)
       (define put-again put)
       (define get bytes-ref)
       (define b (make 3 65))
       (define i 0)
       (put-again b (begin (set! i (add1 i)) i)
                    (begin (set! i (+ (* i 10) 57)) i))
       (list (eq? put-again bytes-set!) i (get b 1)
             (convert bytes->string/utf-8 string->bytes/utf-8 b)
             (let ([bytes-ref (lambda (_b _i) 42)]) (let ([get bytes-ref]) (get b 0)))
             (contract (lambda () (put-again b 0)))
             (contract (lambda () (put-again b 3 0)))))
     ;; via-alias : procedure? procedure? procedure? -> list?
     ;;   Cover variadic, fixed and optional calls through captured parameters.
     (define (via-alias join fold slice)
       (define (part s) (fold (slice s 1 3)))
       (list (join) (join '(a) '(b)) (join '(a) '(b) '(c))
             (part "aBCd") (slice "xyz" 1)))
     ;; change-alias : -> list?
     ;;   A closure must observe reassignment. A parallel binding reads the outer value.
     (define (change-alias)
       (define next add1)
       (define (read-next) (next 7))
       (define before (read-next))
       (set! next sub1)
       (list before (read-next)
             (let ([next add1] [old next]) (list (next 1) (old 1)))))
     ;; many : procedure? -> any/c
     ;;   A direct call still has to check the number of returned values.
     (define (many unpack)
       (define unpacked (unpack '#(1 2)))
       (add1 unpacked))
     ;; dual : boolean? -> integer?
     ;;   Two possible primitives must keep dynamic dispatch.
     (define (dual flag) ((if flag add1 sub1) 3))
     (define order '())
     (define (record x) (set! order (cons x order)) x)
     (define (wrong b)
       (define f (if b (pick #t 1) (lambda (x) x)))
       (f 1 2))
     (vector-set! slots 1 (kernel 8))
     (vector-set! alias 2 (kernel 42))
     (list (byte-aliases) (via-alias append string-foldcase substring)
           ((captured-call 10) #t) ((captured-call 20) #t)
           (with-handlers ([symbol? (lambda (e) e)]) ((captured-call 1) #f))
           (replace-captured (lambda (install) (install (lambda (x) (values x x)))))
           (shadow-raise #t) (shadow-raise #f)
           (with-handlers ([exn:fail:contract:variable? (lambda (_) 'uninitialized)])
             (letrec ([x (f 1)] [f (lambda (n) n)]) x))
           (alternate 17) (alternate 18)
           (change-alias) (dual #t) (dual #f)
           (contract (lambda () (many vector->values)))
           (let ([op +]) (list (op) (op 2 3) (op 1 2 3) (op 1 2 3 4)))
           (with-handlers ([exn:fail? (lambda (_) 'early)])
             (letrec ([x (f 9)] [f add1]) x))
           (both #t 8) (both #f 8) (mixed #f 8)
           (sample 1) (sample 2) (sample-tail 1) (sample-tail 2) (sample-mixed #f)
           (replace #t) (replace #f) (overwrite (lambda (n) (* n 2)))
           (choose-arity (make-adder 8)) (choose-arity sub1 #t)
           (choose-arity sub1 #f) (shadow-primitive cdr)
           (compare < (record 1) (record 2)) order
           (shadow-compare >) (compare-many <=)
           (choose-compare #t) (choose-compare #f)
           (change-compare #t) (change-compare #f)
           (step 10 (record -4)) order (step 10 3) (step 10 4.0)
           (check-odd -3) (check-odd 4.0) (check-odd 1180591620717411303425)
           (shadow-parity (lambda (_) 'shadow))
           (choose-parity #t) (choose-parity #f)
           (change-parity #t) (change-parity #f)
           (contract (lambda () (wrong-parity even?)))
           (contract (lambda () (step 0 2.5)))
           (contract (lambda () (check-odd 'bad)))
           (mixed-parity #t) (contract (lambda () (mixed-parity #f)))
           (dispatch (pick #t 7) 5) (dispatch (pick #f 12) 5)
           (binary #t 14) (binary #f 18) (binary #t 23)
           (contract (lambda () (unsafe #f))) (contract (lambda () (wrong #f)))
           (contract (lambda () (mixed #t 8)))
           (contract (lambda () (add1 (left 3))))
           (add1 (left 4)) (add1 (loop-a 10))
           (contract (lambda () (apply nested (list (lambda (x) (values x 1))))))
           (with-handlers ([exn:fail? (lambda (_) 'raised)]) (add1 (loop-b -1)))
           ((cdr (car (cons (package 8) 1))) 5)
           ((cdr (package 12)) 5) (choose #t) (choose #f)
           (apply opaque (list (package 4))) (mutate)
           (contract (lambda () ((cdr (cons 0 #f)) 3)))
           (contract (lambda () (car 0)))
           (run a) (run b) (run a) ((make-sum 10) 7)
           (through (make-adder 3) 2) (through (make-adder 7) 2)
           (unknown (make-adder 1)) (apply consume (list unknown))
           (vary #t) (vary #f)
           (let change ([n 2] [f (make-adder 4)])
             (if (zero? n) (f 8) (change (sub1 n) (lambda (x) (- x n)))))
           (contract (lambda () ((if (zero? 0) #f (make-adder 2)) 4)))
           (contract (lambda () (apply bad '(1))))
           (contract (lambda () (add1 (a 1 1))))
           (apply rest '(1)) (shadow 19))))

(module+ test
  (make-directory* (build-path repo "local"))
  (define work (make-temporary-file "call-flow-~a" 'directory (build-path repo "local")))
  (define source (build-path work "flow.rkt"))
  (define expected (eval program (make-base-namespace)))
  (define observed '())
  (dynamic-wind
    void
    (lambda ()
      (write-to-file (list 'format "~s" program) source)
      (parameterize ([current-directory repo]
                     [current-flow-observer
                      (lambda (_ms _stats calls)
                        (set! observed (append (hash-values calls) observed)))])
        (check-equal?
         (run-webracket-cli-command
          (parse-webracket-cli
           (vector "--dump-passes" (path->string (build-path work "passes"))
                   "--dump-passes-limit" "18" "--split-runtime" "--no-stdlib" "--no-io-format-provider"
                   "--no-expander-read-provider" "--no-expander-read-syntax-provider"
                   "--provider-cache-dir" (path->string (build-path work "providers"))
                   "--runtime-provider-cache-dir" (path->string (build-path work "runtime"))
                   "--dest" (path->string work) (path->string source))))
         0))
      (define wat (file->string (build-path work "flow.wat")))
      (check-true (regexp-match? #px"return_call_ref [$]BinaryClosureCode [(]ref.cast" wat))
      (check-true (regexp-match? #px"[(]call_ref [$]BinaryClosureCode [(]ref.cast" wat))
      (check-true (for/or ([ts (in-list observed)])
                    (and (null? (cdr ts)) (flow-procedure? (car ts)))))
      (check-true (for/or ([ts (in-list observed)]) (= (length ts) 2)))
      (for ([name '(make-bytes bytes-ref bytes-set! bytes->string/utf-8 string->bytes/utf-8)])
        (check-not-false (member (list name) observed) (symbol->string name)))
      (check-true (regexp-match? #px"[(]call [$]bytes-set! " wat))
      (for ([name '(append string-foldcase substring vector->values +)])
        (check-not-false (member (list name) observed) (symbol->string name)))
      (check-true (regexp-match? #px"[(]call [$]append/2 " wat))
      (check-true (regexp-match? #px"expect-one-value [(]local.get [$][$]unpacked[.]" wat))
      (check-not-false (member '(<) observed))
      (check-not-false (member '(>) observed))
      (check-false (member '(<=) observed))
      (check-not-false (member '(even?) observed))
      (check-not-false (member '(odd?) observed))
      (check-true (regexp-match? #px"[(]call [$]even[?] " wat))
      (check-true (regexp-match? #px"[(]return_call [$]odd[?] " wat))
      (check-false (regexp-match? #px"expect-one-value [(]local.get [$][$]parity-known[.]" wat))
      (check-true (regexp-match? #px"expect-one-value [(]local.get [$][$]parity-unknown[.]" wat))
      (check-true (for/or ([ts (in-list observed)])
                    (define target (flow-guarded-target ts))
                    (and target (= 5 (vector-length (flow-procedure-formals target))))))
      ;; The six-argument callback has both a non-callable initial fill
      ;; and a raising branch. Only the closure can return normally.
      (check-true (for/or ([ts (in-list observed)])
                    (define target (flow-guarded-target ts))
                    (and target (= 6 (vector-length (flow-procedure-formals target))))))
      (for ([op '("call" "return_call")])
        (check-true
         (regexp-match?
          (pregexp (string-append "[(]" op " [$]label[.][0-9]+[.]scalar "
                                  "[(]ref.cast [(]ref [$]Closure[)] [(]local.get [$]app-proc[.]"))
          wat)))
      (check-false (regexp-match? #px"expect-one-value [(]local.get [$][$]vector-known[.]" wat))
      (check-true (regexp-match? #px"expect-one-value [(]local.get [$][$]vector-mixed[.]" wat))
      (check-true (regexp-match? #px"expect-one-value [(]local.get [$][$]vector-opaque[.]" wat))
      (check-false (regexp-match? #px"expect-one-value [(]local.get [$][$]proved[.]" wat))
      (check-true (regexp-match? #px"expect-one-value [(]local.get [$][$]unproved[.]" wat))
      (define ir (file->string (build-path work "passes" "16-closure-conversion.sexp")))
      (check-true (regexp-match? #px"[(]selfapp\\s+label[.][0-9]+\\s+2" ir))
      (check-true (regexp-match? #px"[(]selfapp\\s+label[.][0-9]+\\s+1" ir))
      (check-true (regexp-match? #px"[(]self-ref bad[.]" ir))
      (check-true (regexp-match? #px"[(]self-ref rest[.]" ir))
      (check-true (regexp-match? #px"return_call [$]label[.][0-9]+[.]scalar [(]local.get [$]clos" wat))
      (define output
        (parameterize ([current-directory work])
          (with-output-to-string
            (lambda () (check-true (system* (find-executable-path "node") "flow.js"))))))
      (check-equal? output (format "~s\n" expected)))
    (lambda () (delete-directory/files work))))
