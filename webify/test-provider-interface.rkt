#lang racket/base

(require rackunit
         racket/set
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                  module-bridge-top-define-symbols
                  module-bridge-provider-program-interface-symbols))

(test-case "the queue sequence's nested export cell crosses the provider boundary"
  ;; Minimal shape of the reverse export cell used by the expanded for/list.
  (define provider
    '(begin
       (begin
         (define webify-export-cell0 (module-variable-make 'reverse))
         (module-variable-define! webify-export-cell0 reverse 'consistent))))
  (define program '(begin (module-variable-ref webify-export-cell0)))
  (check-equal?
   (module-bridge-provider-program-interface-symbols provider program (seteq))
   (seteq 'webify-export-cell0)))

(test-case "nested top-level begins retain ordinary and multiple-value definitions"
  (check-equal?
   (module-bridge-top-define-symbols
    '(begin
       (define plain 1)
       (begin
         (define nested 2)
         (begin
           (define-values (first second) (values 3 4))))
       (begin)))
   (seteq 'plain 'nested 'first 'second)))

(test-case "definition discovery respects procedure, expression, and quotation boundaries"
  (check-equal?
   (module-bridge-top-define-symbols
    '(begin
       (define procedure
         (lambda () (begin (define local 1) local)))
       (define-values (result)
         (let () (define hidden 2) hidden))
       (quote (begin (define quoted 3)))
       (let () (define expression-local 4) expression-local)))
   (seteq 'procedure 'result)))

(test-case "only demanded provider exports and owned aliases enter the interface"
  (define provider
    '(begin
       (begin
         (define-values (webify-export-value0 webify-export-value1) (values 1 2))
         (define read 3)
         (define private-value 4))))
  (define program
    '(begin (list webify-export-value0 webify-export-cell-missing read private-value)))
  (check-equal?
   (module-bridge-provider-program-interface-symbols provider program (seteq 'read))
   (seteq 'webify-export-value0 'read)))
