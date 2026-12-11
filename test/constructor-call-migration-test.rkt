#lang racket

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit file/sha1
         (only-in racket/base
                  [box-immutable renamed-box-immutable] [vector renamed-vector]
                  [vector-immutable batch:vector-immutable] [vector->immutable-vector batch:vector->immutable-vector]
                  [string batch:string] [make-string batch:make-string] [string-copy batch:string-copy]
                  [string->immutable-string batch:string->immutable-string]
                  [string-append-immutable batch:string-append-immutable]
                  [bytes batch:bytes] [make-bytes batch:make-bytes] [bytes->immutable-bytes batch:bytes->immutable-bytes])
         (only-in racket/symbol [symbol->immutable-string batch:symbol->immutable-string])
         (only-in racket/keyword [keyword->immutable-string batch:keyword->immutable-string])
         racket/symbol racket/keyword
         "support/constructor-call-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      comp parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-arity primitive-arity/legacy primitive-arity-accepts?
                                      primitive-direct-call-args primitive-tail-call-args
                                      single-valued-primitive? single-valued-primitive?/legacy
                                      simplify-primitive-identifier reset-ffi-primitives current-pass-dump-dir))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-enable-simplify? current-frontend-cache-enabled?
                  current-provider-owned-primitive-aliases current-ffi-foreigns)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module unrelated racket/base
  (provide foreign-make-string-id)
  (define (make-string x y) (values x y))
  (define foreign-make-string-id #'make-string))
(require (submod "." unrelated))

(define modes '(legacy compare metadata))
(define counts '(0 1 2 3 6))

;; accepts? : procedure-arity? exact-nonnegative-integer? -> boolean?
;;   Test the independent expected positional call shape.
(define (accepts? arity n)
  (cond [(arity-at-least? arity) (>= n (arity-at-least-value arity))]
        [(list? arity) (and (memv n arity) #t)]
        [else (= n arity)]))

(test-case "all fourteen legacy decisions agree with the declarations and both adapter paths"
  (check-equal? (length constructor-examples) 14)
  (for ([example (in-list constructor-examples)])
    (match-define (constructor-example name arity _ _) example)
    (define entry (primitive-semantics-ref primitive-semantics-table (list 'core name)))
    (check-equal? (primitive-semantics-arity entry) arity (~a name))
    (check-equal? (compiler:primitive-arity/legacy name) arity (~a name))
    (check-true (compiler:single-valued-primitive?/legacy name) (~a name))
    (for ([signature (in-list (primitive-semantics-signatures entry))])
      (check-match (primitive-signature-results signature) (list 'values _)))
    (for ([mode (in-list modes)])
      (parameterize ([current-primitive-arity-mode mode]
                     [current-primitive-single-result-mode mode])
        (check-equal? (compiler:primitive-arity name) arity)
        (check-true (compiler:single-valued-primitive? name))
        (for ([n (in-list counts)])
          (check-equal? (compiler:primitive-arity-accepts? name n) (accepts? arity n))
          (define args (make-list n 'operand))
          (define expected (if (and (equal? arity '(1 2)) (= n 1))
                               '(operand (global.get $missing))
                               args))
          (check-equal? (compiler:primitive-direct-call-args name args) expected)
          (check-equal? (compiler:primitive-tail-call-args name args) expected))))
    (printf "constructor ~a: arity ~s, one normal result\n" name arity)))

;; simplified : datum? symbol? boolean? -> datum?
;;   Capture the real simplified expression with stable generated names.
(define (simplified expression mode twice?)
  (parameterize ([current-primitive-arity-mode mode]
                 [current-primitive-single-result-mode mode])
    (compiler:reset-counter!)
    (define in (compiler:parse (compiler:unexpand (topexpand (datum->syntax #'here expression)))))
    (define once (compiler:simplify-LFE in))
    (compiler:unparse-all (compiler:unparse-LFE (if twice? (compiler:simplify-LFE once) once)))))

;; contexts : constructor-example? -> list?
;;   Exercise binding removal and the argument and ownership checks it relies on.
(define (contexts example)
  (match-define (constructor-example name arity _ _) example)
  (define args (make-list (if (equal? arity 1) 1 2) 'x))
  (append
   (for/list ([n (in-list counts)] #:when (accepts? arity n))
     `(let ([result (,name ,@(make-list n 'x))]) result))
   `((let ([result (,name (values) ,@(cdr args))]) result)
     (let ([result (,name (values x x) ,@(cdr args))]) result)
     (let ([result (,name (begin (display 'operand) (produce)) ,@(cdr args))]) result)
     (begin (let ([result (,name ,@args)]) result) 42)
     (letrec ([result (,name later ,@(cdr args))] [later x]) result)
     (let ([,name produce]) (let ([result (,name ,@args)]) result))
     (let ([result (,(constructor-call-alias name) ,@args)]) result))))

(test-case "the compiler simplifies the same expressions under both paths"
  (define baseline (open-output-bytes))
  (define count 0)
  (for* ([example (in-list constructor-examples)]
         [expression (in-list (contexts example))])
    (set! count (add1 count))
    (define source `(lambda (x produce) ,expression))
    (for ([twice? '(#f #t)])
      (define original (simplified source 'legacy twice?))
      (write original baseline)
      (newline baseline)
      (for ([mode '(compare metadata)])
        (check-equal? (simplified source mode twice?) original (~s source)))))
  (printf "constructor simplifier: ~a contexts, one and two passes, legacy SHA-1 ~a\n"
          count (sha1 (open-input-bytes (get-output-bytes baseline)))))

;; lowering-source : syntax?
;;   Compile direct calls at the checked arities and use every primitive as a value.
(define lowering-source
  (datum->syntax
   #'here
   `(lambda (x dispatch)
      (list
       ,@(for*/list ([example (in-list constructor-examples)]
                     [n (in-list counts)]
                     #:when (accepts? (constructor-example-arity example) n))
           `(let ([result (,(constructor-example-name example) ,@(make-list n 'x))]) result))
       ,@(for/list ([example (in-list constructor-examples)])
           `(dispatch ,(constructor-example-name example) x))))))

;; lowered : syntax? symbol? symbol? boolean? -> list?
;;   Run the compiler through Wasm generation with fresh passes.
(define (lowered source arity-mode result-mode simplify?)
  (parameterize ([current-primitive-arity-mode arity-mode]
                 [current-primitive-single-result-mode result-mode]
                 [current-enable-simplify? simplify?]
                 [current-frontend-cache-enabled? #f]
                 [compiler:current-pass-dump-dir #f])
    (compiler:comp source)))

;; normalize-locals : list? -> list?
;;   Replace generated local names by their declaration positions.
(define (normalize-locals function)
  (define names
    (for/list ([form (in-list (cddr function))]
               #:when (match form [(list 'local (? symbol?) _ ...) #t] [_ #f]))
      (cadr form)))
  (define locals
    (for/hasheq ([name (in-list names)] [position (in-naturals)])
      (values name (string->symbol (format "$test-local.~a" position)))))
  ;; walk : datum? -> datum?
  ;;   Rename bindings and their local references while preserving instructions.
  (define (walk form)
    (match form
      [(list (and op (or 'local 'local.get 'local.set 'local.tee)) name body ...)
       (list* op (hash-ref locals name name) (map walk body))]
      [(cons head tail) (cons (walk head) (walk tail))]
      [_ form]))
  (walk function))

;; ordered-wasm : list? -> list?
;;   Normalize names and order that depend on the order of code generation.
(define (ordered-wasm wasm)
  (match-define (list 'module forms ...) wasm)
  (define-values (functions other-forms)
    (partition (lambda (form) (match form [(list 'func (? symbol?) _ ...) #t] [_ #f]))
               forms))
  (cons 'module (append other-forms (map normalize-locals (sort functions symbol<? #:key cadr)))))

;; digest : datum? -> string?
;;   Record a comparable digest of the Wasm text across test runs.
(define (digest data)
  (define out (open-output-bytes))
  (write data out)
  (sha1 (open-input-bytes (get-output-bytes out))))

(test-case "actual direct and first-class Wasm lowering agrees in every mode"
  (for ([simplify? '(#f #t)])
    (define original (digest (ordered-wasm (lowered lowering-source 'legacy 'legacy simplify?))))
    (for ([mode-pair '((compare compare) (metadata legacy) (legacy metadata) (metadata metadata))])
      (define candidate (ordered-wasm (lowered lowering-source (car mode-pair) (cadr mode-pair) simplify?)))
      (check-equal? (digest candidate)
                    original
                    (format "modes ~s, simplify ~s" mode-pair simplify?)))
    (printf "constructor Wasm lowering: simplify ~s, legacy SHA-1 ~a\n" simplify? original)))

(test-case "renamed core constructors reach both reviewed projections"
  (for ([example (in-list constructor-examples)])
    (define name (constructor-example-name example))
    (define key (list 'core name))
    (define id (datum->syntax #'here (constructor-call-alias name)))
    (check-equal? (primitive-arity-binding-key id compiler:simplify-primitive-identifier) key)
    (check-equal? (primitive-single-result-binding-key id compiler:simplify-primitive-identifier) key)
    (for ([mode (in-list modes)])
      (parameterize ([current-primitive-arity-mode mode]
                     [current-primitive-single-result-mode mode])
        (check-equal? (compiler:primitive-arity id) (constructor-example-arity example))
        (check-true (compiler:single-valued-primitive? (variable id)))))))

(test-case "same-named foreign bindings and FFI calls cannot use constructor proofs"
  (define lexical (let ([make-string values]) (quote-syntax make-string #:local)))
  (for ([mode (in-list modes)])
    (parameterize ([current-primitive-arity-mode mode]
                   [current-primitive-single-result-mode mode])
      (for ([id (list lexical foreign-make-string-id (datum->syntax #f 'make-string))])
        (check-false (compiler:primitive-arity id))
        (check-false (compiler:single-valued-primitive? (variable id))))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'make-string)])
        (check-false (compiler:primitive-arity #'batch:make-string))
        (check-false (compiler:single-valued-primitive? 'make-string)))
      (check-equal? (compiler:primitive-arity 'make-string) '(1 2))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign 'make-string "probe" "makeString" '(value value value) '()))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:primitive-arity #'batch:make-string))
            (check-equal? (compiler:primitive-arity 'make-string) 3)
            (check-false (compiler:single-valued-primitive? 'make-string))
            (check-false (compiler:single-valued-primitive? #'batch:make-string))))
        compiler:reset-ffi-primitives)
      (check-equal? (compiler:primitive-arity 'make-string) '(1 2))
      (check-true (compiler:single-valued-primitive? 'make-string)))))
