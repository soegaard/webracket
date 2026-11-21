;; Bootstrap-only fixture for default printing and custom printer dispatch.
;; The host runner checks the complete output, including the final result tree.
(define default-printer (current-print))
(define stable-printer? (eq? default-printer (current-print)))
(define silent-result (default-printer (void)))
(define printed-result (default-printer "default-nonvoid"))
(define false-result (default-printer #f))
;; Use print-values as the result receiver, as expanded module bodies do.
(define printed-values
  (call-with-values
   (lambda ()
     (call-with-values (lambda () (values (void) 17 (void) "after-void")) print-values))
   list))
(define seen '())
(define custom-values
  (dynamic-wind
   (lambda ()
     (current-print (lambda (v) (set! seen (cons v seen)))))
   (lambda ()
     (call-with-values
      (lambda () (call-with-values (lambda () (values (void) 'custom)) print-values))
      list))
   (lambda () (current-print default-printer))))
(define restored-printer? (eq? (current-print) default-printer))
(define restored-result ((current-print) (void)))
;; An explicit JavaScript log still prints void as undefined.
(js-log "explicit-log")
(js-log (void))
(format "~s"
        (list
         (list "stable default" stable-printer?)
         (list "one argument"
               (and (procedure-arity-includes? default-printer 1)
                    (not (procedure-arity-includes? default-printer 0))
                    (not (procedure-arity-includes? default-printer 2))))
         (list "suppressed return" (void? silent-result))
         (list "printed return" (and (void? printed-result) (void? false-result)))
         (list "print-values preserves void and order"
               (equal? printed-values (list (void) 17 (void) "after-void")))
         (list "custom printer receives void" (equal? seen (list 'custom (void))))
         (list "custom printer preserves values" (equal? custom-values (list (void) 'custom)))
         (list "restored default" restored-printer?)
         (list "restored suppression" (void? restored-result))))
