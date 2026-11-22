#lang racket

(require rackunit racket/runtime-path
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                  substitute-require-spec webracket/base-substitute-module-requires
                  module-datum-direct-require-symbols module-datum-require-uses
                  current-webracket/base-provider-substitutions?))

(define-runtime-path original-for "../pkgs/webracket/private/for.rkt")
(define-runtime-path hash-checks "../pkgs/webracket/private/for-hash-checks.rkt")

(for* ([stem '(hash immutable-hash mutable-hash)] [suffix '("" "-keys" "-values" "-pairs")])
  (define name (string->symbol (format "check-in-~a~a" stem suffix)))
  (test-case (format "extracted ~a retains binding identity and contract behavior" name)
    (define check (dynamic-require hash-checks name))
    (check-eq? check (dynamic-require original-for name))
    (define valid (if (eq? stem 'mutable-hash) (make-hash) (hash)))
    (check-true (void? (check valid)))
    (check-exn exn:fail:contract? (lambda () (check 0)))
    (when (eq? stem 'hash) (check-true (void? (check (make-hash)))))
    (when (eq? stem 'immutable-hash) (check-exn exn:fail:contract? (lambda () (check (make-hash)))))
    (when (eq? stem 'mutable-hash) (check-exn exn:fail:contract? (lambda () (check (hash)))))))

(test-case "runtime and host imports of the same library keep distinct providers"
  (for ([phase (in-list '(0 1 -1 2 -2 #f))])
    (check-equal? (substitute-require-spec `(for-meta ,phase racket/list))
                  `(for-meta ,phase ,(if (eqv? phase 0) 'webracket/list 'racket/list))))
  (check-equal? (substitute-require-spec '(for-syntax racket/base racket/list syntax/name))
                '(for-syntax racket/base racket/list syntax/name))
  (check-equal? (substitute-require-spec '(lib "list.rkt" "racket")) 'webracket/list)
  (check-equal? (substitute-require-spec '(for-syntax (lib "list.rkt" "racket")))
                '(for-syntax (lib "list.rkt" "racket"))))

(test-case "nested shifts compose and label shifts are absorbing"
  (check-equal? (substitute-require-spec '(for-syntax (for-template racket/list)))
                '(for-syntax (for-template webracket/list)))
  (check-equal? (substitute-require-spec '(for-meta -2 (for-meta 2 racket/list)))
                '(for-meta -2 (for-meta 2 webracket/list)))
  (check-equal? (substitute-require-spec '(for-syntax (for-syntax racket/list)))
                '(for-syntax (for-syntax racket/list)))
  (for ([spec '((for-label racket/list)
               (for-label (for-syntax racket/list))
               (for-template (for-meta #f racket/list)))])
    (check-equal? (substitute-require-spec spec) spec)))

(test-case "phase filters select bindings without introducing a shift"
  (check-equal? (substitute-require-spec '(only-meta-in 0 racket/list racket/string))
                '(only-meta-in 0 webracket/list webracket/string))
  (for ([spec '((only-meta-in 1 racket/list)
               (only-meta-in #f racket/list)
               (only-meta-in 1 (for-syntax racket/list)))])
    (check-equal? (substitute-require-spec spec) spec))
  (check-equal? (substitute-require-spec '(for-template (only-meta-in 1 (for-syntax racket/list))))
                '(for-template (only-meta-in 1 (for-syntax webracket/list)))))

(test-case "combinators rewrite paths without touching exported or local identifiers"
  (check-equal?
   (substitute-require-spec
    '(combine-in (only-in racket/list [first racket/list])
                 (rename-in racket/list [first racket/string])
                 (except-in racket/list racket/list)
                 (prefix-in racket/list racket/list)
                 (for-space racket/list (only-space-in #f racket/list))))
   '(combine-in (only-in webracket/list [first racket/list])
                (rename-in webracket/list [first racket/string])
                (except-in webracket/list racket/list)
                (prefix-in racket/list webracket/list)
                (for-space racket/list (only-space-in #f webracket/list)))))

(define declarations
  '(module root racket/base
     (begin (require racket/list))
     (begin-for-syntax
       (require racket/list)
       (begin-for-syntax (#%require racket/list))
       (require (for-template racket/string)))
     (module child racket/base (require racket/list) (require (for-syntax racket/list)))
     (module* sibling #f (begin (require racket/list)))
     (module+ test (require (for-label racket/list)))
     (define datum '(require racket/list))
     (define (f) '(begin-for-syntax (require racket/list)))))

(test-case "declaration traversal respects phase and submodule scope boundaries"
  (check-equal?
   (syntax->datum (webracket/base-substitute-module-requires (datum->syntax #f declarations)))
   '(module root racket/base
      (begin (require webracket/list))
      (begin-for-syntax
        (require racket/list)
        (begin-for-syntax (#%require racket/list))
        (require (for-template webracket/string)))
      (module child racket/base (require webracket/list) (require (for-syntax racket/list)))
      (module* sibling #f (begin (require webracket/list)))
      (module+ test (require (for-label racket/list)))
      (define datum '(require racket/list))
      (define (f) '(begin-for-syntax (require racket/list)))))
  (check-equal? (module-datum-require-uses declarations)
                '((() racket/list 0 #t) (() racket/list 1 #t) (() racket/list 2 #t)
                  (() racket/string 0 #t) ((child) racket/list 0 #t) ((child) racket/list 1 #t)
                  ((sibling) racket/list 0 #t) ((test) racket/list #f #t))))

(test-case "runtime stubs never replace bindings executed by the host expander"
  (check-equal?
   (module-datum-direct-require-symbols
    '(module root racket/base
       (require (for-syntax racket/list racket/string)
                (for-label racket/hash)
                (only-meta-in 1 racket/format)
                (for-syntax (for-template racket/list))
                (prefix-in p: racket/function))))
   '(racket/list racket/function)))

(test-case "disabling substitutions preserves every original provider path"
  (parameterize ([current-webracket/base-provider-substitutions? #f])
    (check-equal? (substitute-require-spec '(for-syntax (for-template racket/list)))
                  '(for-syntax (for-template racket/list)))
    (check-equal? (syntax->datum (webracket/base-substitute-module-requires (datum->syntax #f declarations)))
                  declarations)))
