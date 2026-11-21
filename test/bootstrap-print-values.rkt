;; Bootstrap-only checks for direct calls and the existing indirect call paths.
;; The host runner checks every result and the complete default-printer output.
(define original-printer (current-print))
(define seen             '())
(define events           '())

;; record-value : any/c -> void?
;;   Record each value passed to the custom printer, including void.
(define (record-value value)
  (set! seen (cons value seen))
  (set! events (cons 'print events)))

;; mark : symbol? any/c -> any/c
;;   Record operand evaluation or a following effect before returning value.
(define (mark tag value)
  (set! events (cons tag events))
  value)

;; check-call : procedure? list? list? list? -> boolean?
;;   Check returned values, printer arguments, and the complete event order.
(define (check-call thunk expected-values expected-printed expected-events)
  (set! seen '())
  (set! events '())
  (define actual (call-with-values thunk list))
  (and (equal? actual expected-values)
       (equal? (reverse seen) expected-printed)
       (equal? (reverse events) expected-events)))

(define custom-results
  (dynamic-wind
   (lambda () (current-print record-value))
   (lambda ()
     (list
      (list "zero tail"
            (check-call (lambda () (print-values)) '() '() '()))
      (list "zero non-tail"
            (check-call (lambda () (begin0 (print-values) (mark 'after #t)))
                        '() '() '(after)))
      (list "zero effect"
            (check-call (lambda () (print-values) (mark 'after #t))
                        '(#t) '() '(after)))
      (list "zero binding"
            (check-call (lambda () (let-values ([() (print-values)]) #t))
                        '(#t) '() '()))
      (list "one direct"
            (check-call (lambda () (print-values 'one))
                        '(one) '(one) '(print)))
      (list "one void is one value"
            (check-call (lambda () (print-values (void)))
                        (list (void)) (list (void)) '(print)))
      (list "multiple direct and evaluation order"
            (check-call (lambda ()
                          (print-values (mark 'left 'first)
                                        (mark 'middle (void))
                                        (mark 'right 'last)))
                        (list 'first (void) 'last)
                        (list 'first (void) 'last)
                        '(left middle right print print print)))
      (list "apply zero"
            (check-call (lambda () (apply print-values '())) '() '() '()))
      (list "apply multiple"
            (check-call (lambda () (apply print-values (list 'a (void) 'b)))
                        (list 'a (void) 'b) (list 'a (void) 'b)
                        '(print print print)))
      (list "consumer zero"
            (check-call (lambda () (call-with-values (lambda () (values)) print-values))
                        '() '() '()))
      (list "consumer multiple"
            (check-call (lambda ()
                          (call-with-values (lambda () (values 'a (void) 'b)) print-values))
                        (list 'a (void) 'b) (list 'a (void) 'b)
                        '(print print print)))))
   (lambda () (current-print original-printer))))

(define restored? (eq? (current-print) original-printer))
(define default-values
  (call-with-values
   (lambda () (print-values (void) "direct-default" (void) 42))
   list))
(format "~s"
        (append custom-results
                (list (list "restored printer" restored?)
                      (list "default preserves values and suppresses void"
                            (equal? default-values (list (void) "direct-default" (void) 42))))))
