#lang racket

(require rackunit
         "../pkgs/webracket-lib/compiler/private/primitive-values-identity.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (prefix-in compiler: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                      parse unexpand simplify-LFE unparse-all unparse-LFE reset-counter!
                                      unary-values-identity? unary-values-identity?/legacy
                                      simplify-primitive-identifier reset-ffi-primitives))
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-provider-owned-primitive-aliases current-ffi-foreigns
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" foreign variable)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module foreign-provider racket/base
  (provide values-id)
  ;; values : any/c -> symbol?
  ;;   Supply an unrelated binding with the spelling of the core primitive.
  (define (values x) 'foreign)
  (define values-id #'values))
(require (submod "." foreign-provider) (only-in racket/base [values renamed-values]))

;; original-unary-values? : symbol? exact-nonnegative-integer? -> boolean?
;;   Retain the original two simplifier patterns independently of the metadata.
(define (original-unary-values? sym argc)
  (and (eq? sym 'values) (= argc 1)))

;; simplified : syntax? symbol? [boolean?] -> datum?
;;   Observe real simplification and optionally reprocess it with stable counters.
;; Optional again? defaults to #f: one simplifier pass.
(define (simplified source mode [again? #f])
  (parameterize ([current-primitive-values-identity-mode mode])
    (compiler:reset-counter!)
    (define input  (compiler:parse (compiler:unexpand (topexpand source))))
    (define result (compiler:simplify-LFE input))
    (compiler:unparse-all (compiler:unparse-LFE (if again? (compiler:simplify-LFE result) result)))))

(test-case "metadata agrees with both existing unary patterns before integration"
  (for ([argc '(0 1 2 3 4 8 1000)])
    (define previous (original-unary-values? 'values argc))
    (for ([mode '(legacy compare metadata)])
      (parameterize ([current-primitive-values-identity-mode mode])
        (check-equal? (primitive-values-identity-ref '(core values) argc (lambda () previous)) previous))))
  (for ([source (list #'(lambda (x) (values x))
                     #'(lambda (x) (values (values x)))
                     #'(lambda (x) (let ([y (values x)]) y)))])
    (check-equal? (simplified source 'legacy) (simplified #'(lambda (x) x) 'legacy))
    (printf "unary values baseline: ~s -> ~s\n" (syntax->datum source) (simplified source 'legacy))))

(test-case "the binding path keeps the check for an unknown producer"
  (define source #'(lambda (produce) (let ([x (values (produce))]) (list x x))))
  (define ir (simplified source 'legacy))
  (check-false (member 'values (flatten ir)))
  (check-not-false (member 'let-values (flatten ir)))
  (printf "unary values binding baseline: ~s -> ~s\n" (syntax->datum source) ir)
  ;; The standalone simplifier does not currently canonicalize this spelling.
  ;; Keep that conservative decision; query-level binding recognition is tested
  ;; independently and module expansion supplies the runtime rename coverage.
  (check-not-false (member 'renamed-values (flatten (simplified #'(lambda (x) (renamed-values x)) 'legacy)))))

(test-case "only the reviewed unary identity is adopted, not an ordinary one-result fact"
  (define projection (make-primitive-values-identity-table primitive-semantics-table))
  (check-equal? projection (hash '(core values) #t))
  (check-true (immutable? projection))
  (check-exn #rx"missing approved declaration"
             (lambda () (make-primitive-values-identity-table (hash-remove primitive-semantics-table '(core values)))))
  (define entry (primitive-semantics-ref primitive-semantics-table '(core values)))
  (define signature (car (primitive-semantics-signatures entry)))
  (define behavior (primitive-signature-behavior signature))
  (define stripped
    (struct-copy primitive-semantics entry
      [predicate 'unknown] [rewrites '()] [notes '()]
      [signatures (list (struct-copy primitive-signature signature
                         [behavior (struct-copy primitive-behavior behavior [fold '(portable arbitrary)])]))]))
  (check-equal? (make-primitive-values-identity-table (hash-set primitive-semantics-table '(core values) stripped)) projection)
  (define changed
    (append
     (for/list ([result '(unknown never (values) (values any) (values #:rest any)
                                 (same-values other) (result-rule future))])
       (struct-copy primitive-signature signature [results result]))
     (list (struct-copy primitive-signature signature [rest #f])
           (struct-copy primitive-signature signature [rest (primitive-argument 'xs 'fixnum)])
           (struct-copy primitive-signature signature [arguments (list (primitive-argument 'x 'any))])
           (struct-copy primitive-signature signature [last (primitive-argument 'tail 'any)])
           (struct-copy primitive-signature signature [keywords (list (primitive-keyword '#:x (primitive-argument 'x 'any) #t))])
           (struct-copy primitive-signature signature [requirements '((future-check xs))]))
     (for/list ([changed-behavior (list (struct-copy primitive-behavior behavior [effects 'unknown])
                                       (struct-copy primitive-behavior behavior [effects '((write parameters))])
                                       (struct-copy primitive-behavior behavior [termination 'unknown])
                                       (struct-copy primitive-behavior behavior [allocation '(fresh mutable)])
                                       (struct-copy primitive-behavior behavior [raises 'may]))])
       (struct-copy primitive-signature signature [behavior changed-behavior]))))
  (define changed-entries
    (append (for/list ([signatures (append (map list changed) (list '() (list signature signature) (cons signature changed)))])
              (struct-copy primitive-semantics entry [signatures signatures]))
            (list (struct-copy primitive-semantics entry [lowering 'unknown])
                  (struct-copy primitive-semantics entry [binding '(provider values)]))))
  (for ([changed-entry (in-list changed-entries)])
    (define table (make-primitive-values-identity-table (hash-set primitive-semantics-table '(core values) changed-entry)))
    (parameterize ([current-primitive-values-identity-mode 'metadata])
      (for ([argc '(0 1 2 1000)])
        (check-false (primitive-values-identity-ref '(core values) argc (lambda () (error 'legacy "unexpected fallback"))
                                                   #:identities table))))
    (parameterize ([current-primitive-values-identity-mode 'compare])
      (check-exn #rx"identity disagreement"
                 (lambda () (primitive-values-identity-ref '(core values) 1 (lambda () #t) #:identities table))))))

(test-case "comparison rejects every disagreement; unrelated entries keep their old path"
  (parameterize ([current-primitive-values-identity-mode 'compare])
    (for ([argc '(0 1 2 1000)])
      (check-exn #rx"identity disagreement"
                 (lambda () (primitive-values-identity-ref '(core values) argc
                               (lambda () (not (original-unary-values? 'values argc))))))))
  (for* ([mode '(legacy compare metadata)] [name '(not fixnum? append list* box vector-ref)])
    (parameterize ([current-primitive-values-identity-mode mode])
      (define calls 0)
      (check-equal? (primitive-values-identity-ref (list 'core name) 1
                     (lambda () (set! calls (add1 calls)) #f)) #f)
      (check-equal? calls 1)))
  (check-exn exn:fail:contract? (lambda () (current-primitive-values-identity-mode 'typo))))

(test-case "binding identity accepts core renaming and rejects lexical and foreign spellings"
  (check-equal? (primitive-values-identity-binding-key #'renamed-values compiler:simplify-primitive-identifier) '(core values))
  (define lexical (let ([values (lambda (x) 'local)]) (quote-syntax values #:local)))
  (for ([id (list lexical values-id (datum->syntax #f 'values))])
    (check-false (primitive-values-identity-binding-key id compiler:simplify-primitive-identifier))))

(test-case "compiler ownership guards precede the identity projection"
  (for ([mode '(legacy compare metadata)])
    (parameterize ([current-primitive-values-identity-mode mode])
      (for ([argc '(0 1 2 3 4 8 1000)])
        (define previous (original-unary-values? 'values argc))
        (check-equal? (compiler:unary-values-identity?/legacy 'values argc) previous)
        (for ([reference (list 'values #'renamed-values (variable #'renamed-values))])
          (check-equal? (compiler:unary-values-identity? reference argc) previous)))
      (define lexical (let ([values (lambda (x) 'local)]) (quote-syntax values #:local)))
      (for ([id (list lexical values-id (datum->syntax #f 'values))])
        (check-false (compiler:unary-values-identity? id 1))
        (check-false (compiler:unary-values-identity? (variable id) 1)))
      (parameterize ([current-provider-owned-primitive-aliases (seteq 'values)])
        (check-false (compiler:unary-values-identity? 'values 1))
        (check-false (compiler:unary-values-identity? #'renamed-values 1)))
      (dynamic-wind
        void
        (lambda ()
          (parameterize ([current-ffi-foreigns (list (foreign 'values "probe" "foreignValues" '(value) '(value)))])
            (compiler:reset-ffi-primitives)
            (check-false (compiler:unary-values-identity? 'values 1))
            (check-false (compiler:unary-values-identity? #'renamed-values 1))))
        compiler:reset-ffi-primitives)
      (for ([name '(not fixnum? append list* box vector-ref)])
        (check-false (compiler:unary-values-identity? name 1)))
      (check-true (compiler:unary-values-identity? 'values 1)))))

(define retention-sources
  (list #'(lambda () (values))
        #'(lambda () (values 1 2))
        #'(lambda (produce) (values (produce)))
        #'(lambda () (values (values)))
        #'(lambda () (values (values 1 2)))
        #'(lambda (values) (values 1))
        #'(lambda (produce) (let ([x (values (produce))]) x))
        #'(lambda (produce) (let ([x (values (produce))]) (if #t x #f)))
        #'(lambda (produce) (let ([x (values (produce))]) 42))
        #'(letrec ([x (values x)]) x)
        #'(letrec ([x (values later)] [later 1]) x)))

(test-case "unsafe forwarding retains the call or a single-value binding on repeated simplification"
  (for* ([source (in-list retention-sources)] [mode '(legacy compare metadata)] [again? '(#f #t)])
    (define ir (simplified source mode again?))
    (check-not-false (or (member 'values (flatten ir)) (member 'let-values (flatten ir))
                        (member 'letrec-values (flatten ir))) (~s ir))))

(test-case "both rewrite paths agree for effects, identity, unknown producers and repeated passes"
  (define sources
    (append retention-sources
            (list #'(lambda (x) (values x))
                  #'(lambda (x) (values (values x)))
                  #'(lambda (x) (let ([y (values x)]) y))
                  #'(lambda (x) (let ([y (values x)]) (list y y)))
                  #'(lambda (x) (values (box x)))
                  #'(lambda () (values (car #f)))
                  #'(lambda (x) (values (begin (display x) x)))
                  #'(lambda (x) (values (begin0 x (display x))))
                  #'(lambda (x) (values (if x 1 2)))
                  #'(lambda (x) (values (not x)))
                  #'(lambda (x) (values (renamed-values x)))
                  #'(lambda (produce) (let ([x (renamed-values (produce))]) (list x x)))
                  #'(lambda (x) (append x))
                  #'(lambda (x) (list* x)))))
  (for* ([source (in-list sources)] [again? '(#f #t)] [debug? '(#f #t)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (define previous (simplified source 'legacy again?))
      (for ([mode '(compare metadata)])
        (check-equal? (simplified source mode again?) previous (~s (list (syntax->datum source) again? debug?))))))
  (printf "unary values simplification: ~a contexts agree, including second passes and both debug settings\n" (length sources)))
