#lang racket/base

(require (only-in "support/primitive-reflection-reference.rkt"
                  enable-primitive-reflection-reference!))
(enable-primitive-reflection-reference!)

(require rackunit racket/list racket/set
         (only-in racket/base [char-alphabetic? renamed-char-alphabetic?]
                  [bytes-utf-8-length renamed-bytes-utf-8-length] [char-grapheme-step renamed-char-grapheme-step])
         "support/primitive-unicode-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-arity.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-single-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-boolean-result.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-ffi-foreigns current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign)
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      primitive-arity primitive-arity/legacy
                                      single-valued-primitive? single-valued-primitive?/legacy boolean-valued-primitive?
                                      primitive-direct-call-args primitive-inline-spec-ref
                                      primitive-inline-spec-covers-arity?
                                      discardable-primitive-call? repeatable-comparison-primitive?
                                      reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

;; simplify : datum? positive-integer? symbol? symbol? symbol? -> datum?
;;   Capture the simplifier result with independently selected migration modes.
(define (simplify source passes arity-mode result-mode boolean-mode)
  (parameterize ([current-primitive-arity-mode arity-mode]
                 [current-primitive-single-result-mode result-mode]
                 [current-primitive-boolean-result-mode boolean-mode])
    (compiler:reset-counter!)
    (define input (compiler:parse (compiler:unexpand (topexpand (datum->syntax #f source)))))
    (compiler:unparse-all
     (compiler:unparse-LFE
      (for/fold ([tree input]) ([_ (in-range passes)]) (compiler:simplify-LFE tree))))))

(define simplifier-contexts
  '((grapheme-two-values (lambda (c state) (let ([r (char-grapheme-step c state)]) r)))
    (invalid-utf-8 (lambda (b) (let ([r (bytes-utf-8-length b)]) r)))
    (predicate-check (lambda (x) (begin (char-blank? x) 'done)))
    (byte-range-check (lambda (b n) (begin (bytes-utf-8-length b #f 0 n) 'done)))
    (repeated-predicate (lambda (x) (boolean=? (char-numeric? x) (char-numeric? x))))))

(test-case "record independent arities and results for all nineteen Unicode entries"
  (check-equal? (length unicode-primitive-arities) 19)
  (parameterize ([current-primitive-boolean-result-mode 'legacy])
    (for ([entry (in-list unicode-primitive-arities)])
      (define name (car entry))
      (define arity (compiler:primitive-arity/legacy name))
      (define single? (compiler:single-valued-primitive?/legacy name))
      (define boolean? (compiler:boolean-valued-primitive? name))
      (check-equal? arity (cdr entry) (symbol->string name))
      (check-equal? single? (not (eq? name 'char-grapheme-step)))
      (check-false boolean?)
      (printf "unicode baseline ~s: arity ~s, one result ~s, boolean ~s\n" name arity single? boolean?))))

(test-case "record all optional direct call shapes"
  (parameterize ([current-primitive-arity-mode 'legacy])
    (for ([entry (in-list unicode-primitive-arities)] #:when (list? (cdr entry)))
      (define name (car entry))
      (define arity (cdr entry))
      (check-true (compiler:primitive-inline-spec-covers-arity? (compiler:primitive-inline-spec-ref name) arity))
      (for ([argc (in-list arity)])
        (define args (take '(operand second third fourth) argc))
        (define actual (compiler:primitive-direct-call-args name args))
        (check-equal? actual (append args (make-list (- (last arity) argc) '(global.get $missing))))
        (printf "unicode optional baseline ~s/~a: ~s\n" name argc actual)))))

(test-case "record independent single-value and contract contexts"
  (for ([entry (in-list simplifier-contexts)])
    (printf "unicode IR baseline ~s: ~s\n" (car entry) (simplify (cadr entry) 2 'legacy 'legacy 'legacy)))
  (define multiple (simplify (cadr (assq 'grapheme-two-values simplifier-contexts)) 2 'legacy 'legacy 'legacy))
  (check-not-false (memq 'let-values (flatten multiple))))

(test-case "the arity migration agrees in all modes including optional padding"
  (for ([entry (in-list unicode-primitive-arities)])
    (define name (car entry))
    (define arity (cdr entry))
    (parameterize ([current-primitive-arity-mode 'metadata])
      (check-equal? (primitive-arity-ref (list 'core name) (lambda () (error 'legacy "unexpected fallback")))
                    arity (symbol->string name)))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-arity-mode mode])
        (check-equal? (compiler:primitive-arity name) arity (symbol->string name))
        (when (list? arity)
          (for ([argc (in-list arity)])
            (define args (take '(operand second third fourth) argc))
            (check-equal? (compiler:primitive-direct-call-args name args)
                          (append args (make-list (- (last arity) argc) '(global.get $missing))))))))))

(test-case "arity adoption preserves simplified Unicode calls and checks"
  (for* ([entry (in-list simplifier-contexts)] [passes '(1 2)])
    (define source (cadr entry))
    (define before (simplify source passes 'legacy 'legacy 'legacy))
    (for ([mode '(compare metadata)])
      (check-equal? (simplify source passes mode 'legacy 'legacy) before))))

(test-case "eighteen Unicode queries agree with the legacy single-result proof"
  (for ([name (in-list unicode-primitives)])
    (define legacy (compiler:single-valued-primitive?/legacy name))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-single-result-mode mode])
        (check-equal? (compiler:single-valued-primitive? name) legacy (symbol->string name))))
    (parameterize ([current-primitive-single-result-mode 'metadata])
      (cond [legacy
             (check-true (primitive-single-result-ref (list 'core name)
                                                     (lambda () (error 'legacy "unexpected fallback"))))]
            [else
             (check-equal? name 'char-grapheme-step)
             (check-eq? (primitive-single-result-ref (list 'core name) (lambda () 'fallback)) 'fallback)])))
  (for ([id (in-list (list #'renamed-char-alphabetic? #'renamed-bytes-utf-8-length #'renamed-char-grapheme-step))]
        [name '(char-alphabetic? bytes-utf-8-length char-grapheme-step)])
    (check-equal? (compiler:primitive-arity id) (cdr (assq name unicode-primitive-arities)))
    (check-equal? (compiler:single-valued-primitive? id) (not (eq? name 'char-grapheme-step)))))

(test-case "single-result adoption retains the grapheme step's value count check"
  (for* ([entry (in-list simplifier-contexts)] [passes '(1 2)])
    (define source (cadr entry))
    (define before (simplify source passes 'legacy 'legacy 'legacy))
    (for ([mode '(compare metadata)])
      (check-equal? (simplify source passes mode mode 'legacy) before))))

(test-case "only the twelve character classifiers supply boolean results"
  (check-equal? (length unicode-boolean-primitives) 12)
  (for ([entry (in-list unicode-primitive-arities)])
    (define name (car entry))
    (define arity (cdr entry))
    (define boolean? (and (memq name unicode-boolean-primitives) #t))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-boolean-result-mode mode])
        (check-equal? (compiler:boolean-valued-primitive? name) (and (eq? mode 'metadata) boolean?))
        (check-false (compiler:repeatable-comparison-primitive? name))
        (for ([argc (in-list (if (list? arity) arity (list arity)))])
          (check-false (compiler:discardable-primitive-call? name argc))))))
  (check-true (compiler:boolean-valued-primitive? #'renamed-char-alphabetic?))
  (check-false (compiler:boolean-valued-primitive? #'renamed-bytes-utf-8-length))
  (check-false (compiler:boolean-valued-primitive? #'renamed-char-grapheme-step))
  (for ([entry (in-list simplifier-contexts)])
    (define source (cadr entry))
    (check-equal? (simplify source 2 'metadata 'metadata 'metadata)
                  (simplify source 2 'legacy 'legacy 'legacy))))

(test-case "a provider or FFI alias cannot inherit the core Unicode proof"
  (parameterize ([current-provider-owned-primitive-aliases (seteq 'char-alphabetic?)])
    (check-false (compiler:primitive-arity #'renamed-char-alphabetic?))
    (check-false (compiler:single-valued-primitive? #'renamed-char-alphabetic?))
    (check-false (compiler:boolean-valued-primitive? #'renamed-char-alphabetic?)))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-ffi-foreigns (list (foreign 'char-alphabetic? "probe" "foreignAlphabetic"
                                                         '(value value) '(value)))])
        (compiler:reset-ffi-primitives)
        (check-equal? (compiler:primitive-arity 'char-alphabetic?) 2)
        (check-false (compiler:single-valued-primitive? 'char-alphabetic?))
        (check-false (compiler:boolean-valued-primitive? 'char-alphabetic?))))
    compiler:reset-ffi-primitives))
