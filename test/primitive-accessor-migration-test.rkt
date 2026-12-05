#lang racket/base

(require racket/list racket/set rackunit
         "support/primitive-accessor-cases.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-accessor-result.rkt"
         "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-debug-allocations? current-debug-procedures?)
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  parse unexpand simplify-LFE unparse-all unparse-LFE constructor-accessor/legacy)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define answers (make-primitive-accessor-table primitive-semantics-table))

;; key : symbol? -> list?
;;   Identify a compiler-owned primitive in adapter-level checks.
(define (key name) (list 'core name))

;; simplify : datum? positive-integer? symbol? -> datum?
;;   Return printable IR under the requested accessor lookup policy.
(define (simplify source passes mode)
  (parameterize ([current-primitive-accessor-result-mode mode])
    (define parsed (parse (unexpand (topexpand (datum->syntax #f source)))))
    (unparse-all
     (unparse-LFE
      (for/fold ([tree parsed]) ([_ (in-range passes)]) (simplify-LFE tree))))))

(define proof-controls
  '((lambda (x) (car (list* x)))
    (lambda (x) (cdr (list* x 7)))
    (lambda (x) (cadr (list* x 7)))
    (lambda (x) (list-ref (list* x 7) 1))
    (lambda (x) (rest (list* x 7)))
    (lambda (x tail) (rest (cons x tail)))
    (lambda (x) (rest (cons x '(22))))
    (lambda (x) (rest (list)))
    (lambda (x) (car (list)))
    (lambda (x) (car (cons x)))
    (lambda (x) (unbox (box x x)))
    (lambda (x y) (vector-ref (vector x y) -1))
    (lambda (x y) (vector-ref (vector x y) 2))
    (lambda (x i) (vector-ref (vector x) i))
    (lambda (x) (vector-length (vector (values 1 2) x)))
    (lambda (f) (car (cons 7 (f))))
    (lambda (f) (caar (list* (cons 7 (f)) 8 9)))
    (lambda (x) (let ([car (lambda (_) 'shadow)]) (car (cons x 7))))
    (lambda (x) (let ([cons (lambda (a d) (list d a))]) (car (cons x 7))))
    (lambda (x) (let ([vector (lambda (v) (list v))]) (vector-ref (vector x) 0)))))

(test-case "metadata and legacy preserve the exact simplified form"
  (for* ([debug? '(#f #t)] [passes '(1 2)])
    (parameterize ([current-debug-allocations? debug?] [current-debug-procedures? debug?])
      (for ([row (in-list accessor-fold-examples)])
        (define source `(lambda (x y z w) ,(caddr row)))
        (define expected (simplify source passes 'legacy))
        (for ([mode '(compare metadata)])
          (check-equal? (simplify source passes mode) expected (format "~s ~a" source mode)))
        (unless debug?
          (printf "accessor baseline ~a ~s ~s ~s\n" passes (car row) (cadr row) expected)))
      (for ([source (in-list proof-controls)])
        (define expected (simplify source passes 'legacy))
        (for ([mode '(compare metadata)])
          (check-equal? (simplify source passes mode) expected (format "~s ~a" source mode)))))))

(test-case "every adopted pair agrees across arities and literal indices"
  (define expected-keys
    (for/list ([row (in-list accessor-fold-examples)])
      (list (key (cadr row)) (key (car row)))))
  (check-equal? (length (remove-duplicates expected-keys)) 36)
  (check-equal? (list->set (hash-keys answers)) (list->set expected-keys))
  (for ([pair (in-list expected-keys)])
    (define constructor (cadar pair))
    (define accessor (cadadr pair))
    (for* ([argc '(0 1 2 3 4 5 9 10 11 20)] [index '(#f 0 1 2 3 4 9 10 11 20)] [proper? '(#f #t)])
      (define (legacy) (constructor-accessor/legacy constructor accessor argc index proper?))
      (for ([mode '(compare metadata)])
        (parameterize ([current-primitive-accessor-result-mode mode])
          (check-equal? (primitive-accessor-result-ref (car pair) (cadr pair) argc legacy
                                                       #:index index #:proper? proper?)
                        (legacy) (format "~a ~a at arity ~a" accessor constructor argc)))))
    (printf "accessor proof ~s ~s matches\n" accessor constructor))
  (printf "~a adopted accessor pairs\n" (hash-count answers)))

(test-case "the adapter declines missing relations, restricted layouts and foreign keys"
  (define vector-key (key 'vector))
  (define entry (primitive-semantics-ref primitive-semantics-table vector-key))
  (define signature (car (primitive-semantics-signatures entry)))
  (for ([edited (in-list
                 (list (struct-copy primitive-semantics entry [rewrites '()])
                       (struct-copy primitive-semantics entry [lowering 'box])
                       (struct-copy primitive-semantics entry [binding '(provider vector)])
                       (struct-copy primitive-semantics entry
                         [signatures
                          (list (struct-copy primitive-signature signature
                                  [rest (primitive-argument 'elements 'fixnum)]))])))])
    (define rules (make-primitive-accessor-table (hash-set primitive-semantics-table vector-key edited)))
    (define (legacy) '(argument 0))
    (check-false (primitive-accessor-result-ref vector-key (key 'vector-ref) 1 legacy #:index 0 #:rules rules))
    (parameterize ([current-primitive-accessor-result-mode 'compare])
      (check-exn #rx"accessor disagreement"
                 (lambda ()
                   (primitive-accessor-result-ref vector-key (key 'vector-ref) 1 legacy #:index 0 #:rules rules)))))
  (check-false (primitive-accessor-result-ref '(provider vector) (key 'vector-ref) 1 (lambda () #f) #:index 0))
  (check-false (primitive-accessor-result-ref vector-key '(provider vector-ref) 1 (lambda () #f) #:index 0)))
