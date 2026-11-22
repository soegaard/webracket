#lang racket

(require rackunit
         "../pkgs/webracket-lib/compiler/webify/handler-normalization.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-extractor.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-input.rkt"
         "../pkgs/webracket-lib/compiler/module-phase.rkt")

(define origins '((invoke racket/private/more-scheme call-handled-body)
                  (select racket/private/more-scheme select-handler/no-breaks)))
(define scaffold
  '(let-values (((state) (continuation-mark-set-first #f break-enabled-key)))
     (invoke state (lambda (exn) (select exn state (list (cons pred handler))))
             (lambda () (raise 'boom)))))

;; unit : any/c [list?] -> list?
;;   Wrap a synthetic scaffold in normalized import groups.
(define (unit expr [exports '()])
  `(linklet (((invoke call-handled-body) (select select-handler/no-breaks))
             ((other other))) ,exports ,expr))

;; normalize : any/c [list?] -> list?
;;   Retain all results so tests inspect both the code and the import decisions.
(define (normalize code [owners origins])
  (call-with-values (lambda () (normalize-linklet-handlers code owners)) list))

(test-case "complete native expansion lowers with a deterministic primitive import"
  (match-define (list code removed introduced) (normalize (unit scaffold)))
  (check-equal? (sort removed symbol<?) '(invoke select))
  (match-define (list (list catcher '#%kernel 'catch*)) introduced)
  (check-equal? code `(linklet (() ((other other)) ((,catcher catch*))) ()
                       (,catcher (list pred) (list handler) (lambda () (raise 'boom)))))
  (check-equal? (normalize (unit scaffold)) (normalize (unit scaffold)))
  (check-equal? (normalize code) (list code '() '())))

(test-case "both native selectors lower"
  (define owners (list (car origins) '(select racket/private/more-scheme select-handler/breaks-as-is)))
  (check-equal? (sort (cadr (normalize (unit scaffold) owners)) symbol<?) '(invoke select)))

(for ([owners (list '() '((invoke user call-handled-body) (select user select-handler/no-breaks))
                    (list (car origins) '(select user select-handler/no-breaks))
                    '((invoke racket/private/more-scheme unrelated) (select racket/private/more-scheme select-handler/no-breaks)))])
  (test-case "unknown and same-name user bindings remain unchanged"
    (check-equal? (normalize (unit scaffold) owners) (list (unit scaffold) '() '()))))

(for ([name '(invoke select continuation-mark-set-first break-enabled-key list cons)])
  (for ([tag '(let-values letrec-values lambda case-lambda)])
    (test-case (format "~a shadowing ~a prevents the rewrite" tag name)
      (define expr
        (case tag
          [(let-values letrec-values) `(,tag (((,name) user-value)) ,scaffold)]
          [(lambda) `(lambda (arg . ,name) ,scaffold)]
          [(case-lambda) `(case-lambda ((,name) ,scaffold))]))
      (check-equal? (normalize (unit expr)) (list (unit expr) '() '())))))

(test-case "linklet definitions also shadow imported helper spellings"
  (define code (unit `(begin (define-values (invoke) user-value) ,scaffold)))
  (check-equal? (normalize code) (list code '() '())))

(test-case "a let-values RHS still sees the imported helper, unlike letrec-values"
  (define code (unit `(let-values (((invoke) ,scaffold)) invoke)))
  (check-not-equal? (car (normalize code)) code))

(test-case "a same-name imported list is not mistaken for the core constructor"
  (define code `(linklet ,(append (cadr (unit scaffold)) '(((list list)))) () ,scaffold))
  (check-equal? (normalize code) (list code '() '())))

(for ([replacement '((select wrong state (list (cons pred handler)))
                     (select exn wrong (list (cons pred handler)))
                     (select exn state (list (cons (effect) handler)))
                     (select exn state (list (cons exn handler)))
                     (begin (effect) (select exn state (list (cons pred handler)))))])
  (test-case "incomplete or effectful selector shapes are not guessed"
    (define code (unit `(let-values (((state) (continuation-mark-set-first #f break-enabled-key)))
                         (invoke state (lambda (exn) ,replacement) (lambda () 42)))))
    (check-equal? (normalize code) (list code '() '()))))

(test-case "a surviving helper reference or export retains its import"
  (define code (unit `(begin ,scaffold (invoke 1 2 3)) '(select)))
  (match-define (list normalized removed introduced) (normalize code))
  (check-equal? removed '())
  (check-equal? (car (cadr normalized)) (car (cadr code)))
  (check-equal? (length introduced) 1))

(test-case "literals do not retain eliminated helper imports"
  (define result (normalize (unit `(begin ,scaffold '(invoke select)))))
  (check-equal? (sort (cadr result) symbol<?) '(invoke select)))

(test-case "the primitive import cannot capture an existing identifier"
  (match-define (list _ _ (list (list catcher _ _)))
    (normalize (unit `(let-values (((webracket:handler-catch*:0) 99)) ,scaffold))))
  (check-not-eq? catcher 'webracket:handler-catch*:0))

(test-case "a removed break-state binding cannot remain free in the thunk"
  (define code (unit '(let-values (((state) (continuation-mark-set-first #f break-enabled-key)))
                       (invoke state (lambda (exn) (select exn state (list (cons pred handler))))
                               (lambda () state)))))
  (check-equal? (normalize code) (list code '() '())))

(for ([form '(with-handlers with-handlers*)])
  (test-case (format "compiled ~a provenance is consumed before private import resolution" form)
    (define report (webify-compile-module-report
                    `(module repro racket/base
                       (provide answer)
                       (define (answer) (,form ([exn:fail? (lambda (_) 'caught)]) (error 'probe "expected"))))))
    (define original (webify-module-report-phase0-linklet-datum report))
    (check-not-false (assoc 'call-handled-body (webify-module-report-linked-imports report)))
    (define input (webify-module-report->resolved-linklet-input/providers
                   report '() #:module-protocol-dependency 'module-protocol
                   #:dependencies
                   (for/list ([row (in-list (webify-module-report-linked-imports report))]
                               #:when (eq? (cadr row) 'racket/private/more-scheme))
                     (list (car row) 'eliminated-provider))
                   #:reflection-hints
                   (for/list ([row (in-list (webify-module-report-linked-imports report))]
                               #:when (eq? (cadr row) 'racket/private/more-scheme))
                     (list 'repro (car row) 'eliminated-provider (caddr row)))))
    (check-false (assoc 'call-handled-body (webify-module-linklet-input-imports input)))
    (check-not-false (member '(#%kernel catch*) (map cdr (webify-module-linklet-input-imports input))))
    (check-equal? (webify-module-report-phase0-linklet-datum report) original)))

(test-case "initialization flags do not erase expansion dependencies or legacy behavior"
  (define root (hasheq 'requires '((0 parent) (0 child) (0 inherited))
                       'initialization-requires '((0 child) (0 inherited))))
  (define leaf (hasheq 'requires '() 'code-phases '(0)))
  (define catalog (hasheq 'root root 'parent leaf 'child leaf 'inherited leaf))
  (check-equal? (phase-runtime-dependencies 'root 0 catalog) '(child inherited))
  (check-equal? (hash-ref root 'requires) '((0 parent) (0 child) (0 inherited)))
  (check-equal? (phase-runtime-dependencies 'root 0 (hash-set catalog 'root (hash-remove root 'initialization-requires)))
                '(parent child inherited)))
