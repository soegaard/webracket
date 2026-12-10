#lang racket

(require nanopass rackunit
         (only-in racket/base [+ addition])
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  LFE datum same-LFE-expression? parse reset-counter! unexpand simplify-LFE
                  unparse-all unparse-LFE current-simplify-profile-stats)
         (only-in "../pkgs/webracket-lib/compiler/private/structs.rkt" variable variable-id)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(module left racket/base
  (provide id)
  (define x 1)
  (define id #'x))
(module right racket/base
  (provide id)
  (define x 2)
  (define id #'x))
(require (prefix-in left: (submod "." left)) (prefix-in right: (submod "." right)))

(define source-a (datum->syntax #f 'source '("first.rkt" 1 0 1 1)))
(define source-b (datum->syntax #f 'source '("second.rkt" 20 4 200 1)))
(define outer-x (variable (let ([x 1]) (quote-syntax x #:local))))
(define inner-x (variable (let ([x 2]) (quote-syntax x #:local))))
(define outer-copy (variable (datum->syntax (variable-id outer-x) 'x source-b)))
(define unbound-x (variable (datum->syntax #f 'x)))
(define scoped-x (variable ((make-syntax-introducer) (variable-id unbound-x))))
(define rest-id (variable (datum->syntax #f 'rest)))

;; literal : any/c syntax? -> LFE Expr
;;   Build a literal while retaining its original value object.
(define (literal value source)
  (with-output-language (LFE Expr) `(quote ,source ,(datum source value))))

;; binding-forms : variable? variable? LFE Expr syntax? -> (listof LFE Expr)
;;   Exercise binding sites in all formal and local-binding shapes.
(define (binding-forms x rest e source)
  (define one (literal 1 source))
  (with-output-language (LFE Expr)
    (list `(λ ,source (formals (,x)) ,e)
          `(λ ,source (formals (,x . ,rest)) ,e)
          `(λ ,source (formals ,rest) ,e)
          `(case-lambda ,source ((formals (,x)) ,e) ((formals ,rest) ,one ,e))
          `(let-values ,source ([(,x) ,one]) ,e)
          `(letrec-values ,source ([(,x) ,one]) ,e))))

;; child-forms : variable? syntax? -> (listof LFE Expr)
;;   Exercise recursive children, assignment targets and top-level references.
(define (child-forms x source)
  (define one (literal 1 source))
  (with-output-language (LFE Expr)
    (list `(app ,source ,(variable #'+) ,x ,one)
          `(if ,source ,x ,one ,x)
          `(begin ,source ,x ,one)
          `(begin0 ,source ,x ,one)
          `(set! ,source ,x ,one)
          `(top ,source ,x)
          `(wcm ,source ,one ,x ,one))))

(test-case "same lexical binding ignores reference location, distinct bindings do not"
  (check-equal? (identifier-binding (variable-id outer-x)) 'lexical)
  (check-equal? (identifier-binding (variable-id inner-x)) 'lexical)
  (check-true (same-LFE-expression? outer-x outer-copy))
  (check-false (same-LFE-expression? outer-x inner-x)))

(test-case "module identity and renamed imports survive comparison"
  (check-equal? (syntax-e left:id) (syntax-e right:id))
  (check-not-false (identifier-binding left:id))
  (check-not-false (identifier-binding right:id))
  (check-false (same-LFE-expression? (variable left:id) (variable right:id)))
  (check-true (same-LFE-expression? (variable #'+) (variable #'addition))))

(test-case "unbound identifiers retain scopes and cannot match bound variables by name"
  (check-false (identifier-binding (variable-id unbound-x)))
  (check-false (identifier-binding (variable-id scoped-x)))
  (check-false (same-LFE-expression? unbound-x scoped-x))
  (check-false (same-LFE-expression? (variable left:id) unbound-x))
  (check-true (same-LFE-expression? scoped-x
                                   (variable (datum->syntax (variable-id scoped-x) 'x source-b)))))

(for ([a (in-list (child-forms outer-x source-a))]
      [copy (in-list (child-forms outer-copy source-b))]
      [different (in-list (child-forms inner-x source-a))]
      [i (in-naturals)])
  (test-case (format "recursive expression form ~a retains binding identity" i)
    (check-true (same-LFE-expression? a copy))
    (check-false (same-LFE-expression? a different))))

(for ([a (in-list (binding-forms outer-x rest-id outer-x source-a))]
      [copy (in-list (binding-forms outer-copy rest-id outer-copy source-b))]
      [different-body (in-list (binding-forms outer-x rest-id inner-x source-a))]
      [i (in-naturals)])
  (test-case (format "binding form ~a compares body references" i)
    (check-true (same-LFE-expression? a copy))
    (check-false (same-LFE-expression? a different-body))))

(test-case "different binding sites and formal shapes are conservatively distinct"
  (define constant (literal 42 source-a))
  (define left (binding-forms outer-x rest-id constant source-a))
  (define right (binding-forms inner-x scoped-x constant source-a))
  (for ([a (in-list left)] [b (in-list right)])
    (check-false (same-LFE-expression? a b)))
  (for* ([a (in-list (take left 3))] [b (in-list (take left 3))] #:unless (eq? a b))
    (check-false (same-LFE-expression? a b))))

(test-case "expression kinds and child counts remain significant"
  (define one (literal 1 source-a))
  (with-output-language (LFE Expr)
    (check-false (same-LFE-expression? `(begin ,source-a ,outer-x ,one)
                                     `(begin0 ,source-a ,outer-x ,one)))
    (check-false (same-LFE-expression? `(app ,source-a ,outer-x ,one)
                                     `(app ,source-a ,outer-x ,one ,one)))
    (check-false (same-LFE-expression? outer-x `(top ,source-a ,outer-x)))))

(test-case "literal data uses values and object identity instead of identifier rules"
  (check-true (same-LFE-expression? (literal 'x source-a) (literal 'x source-b)))
  (check-true (same-LFE-expression? (literal 42 source-a) (literal 42 source-b)))
  (check-false (same-LFE-expression? (literal -0.0 source-a) (literal 0.0 source-b)))
  (for ([make-value (in-list (list (lambda () (vector-immutable 'x))
                                 (lambda () (string-copy "x"))
                                 (lambda () (box-immutable 'x))
                                 (lambda () (string->uninterned-symbol "x"))))])
    (define a (make-value))
    (define b (make-value))
    (check-true (same-LFE-expression? (literal a source-a) (literal a source-b)))
    (check-false (same-LFE-expression? (literal a source-a) (literal b source-b)))))

(test-case "quoted syntax keeps its context and source information"
  (define data (datum source-a 'x))
  (define a (with-output-language (LFE Expr) `(quote-syntax ,source-a ,data)))
  (define b (with-output-language (LFE Expr) `(quote-syntax ,source-b ,data)))
  (check-true (same-LFE-expression? a a))
  (check-false (same-LFE-expression? a b)))

(test-case "core equality keeps the same-reference and false-operand rewrites"
  (for* ([name '(eq? eqv? equal? equal-always?)]
         [row '(((x x) (let-values ([(pf0) x]) (let-values ([(pf1) x]) '#t)))
                ((#f (x)) (if (x) '#f '#t))
                (((x) #f) (if (x) '#f '#t))
                (((x) (x)) #f))])
    (match-define (list operands rewritten) row)
    (define call (cons name operands))
    (define source (datum->syntax #f `(lambda (x) ,call)))
    (reset-counter!)
    (define actual
      (unparse-all (unparse-LFE (simplify-LFE (parse (unexpand (topexpand source)))))))
    (check-equal? actual `(#%expression (λ (x) ,(or rewritten call))) (format "~s" call))))

(for* ([profile? '(#f #t)]
       [entry (list (list #'(lambda (flag x) (if flag x x)) 'if)
                    (list #'(lambda (x) (string=? (string-copy x) (string-copy x))) 'string=?))])
  (test-case (format "valid rewrite for ~a remains enabled; profiling ~a" (second entry) profile?)
    (define stats (make-hasheq (list (cons 'rule-fires (make-hasheq)) (cons 'rule-deltas (make-hasheq)))))
    (define result
      (parameterize ([current-simplify-profile-stats (and profile? stats)])
        (simplify-LFE (parse (unexpand (topexpand (first entry)))))))
    (check-false (member (second entry) (flatten (unparse-all (unparse-LFE result)))))
    (when profile? (check-true (positive? (hash-ref stats 'same-expression-calls 0))))))
