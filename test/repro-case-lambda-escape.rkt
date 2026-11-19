;; Returning a procedure from an immediately invoked case-lambda preserves it.
(displayln
 (let ([f (lambda () 42)])
   (procedure? ((case-lambda [() f] [(x) f])))))
