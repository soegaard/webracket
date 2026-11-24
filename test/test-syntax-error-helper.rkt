;; Bootstrap checks for the kernel helper used by native keyword wrappers.

;; syntax-failure : any/c string? any/c any/c list? string? [procedure?] -> exn?
;;   Catch a kernel syntax error with an explicit constructor (default: exn:fail:syntax).
(define (syntax-failure name message expr sub extra suffix [constructor exn:fail:syntax])
  (with-handlers ([exn? (lambda (e) e)])
    (do-raise-syntax-error 'syntax-probe constructor name message expr sub extra suffix)))

;; syntax-contract? : (-> any/c) string? -> boolean?
;;   Require a contract failure with the requested diagnostic text.
(define (syntax-contract? thunk text)
  (with-handlers ([exn:fail:contract? (lambda (e) (string-contains? (exn-message e) text))])
    (thunk)
    #f))

;; with-syntax-setting : procedure? any/c (-> any/c) -> any/c
;;   Restore a printer setting using only bootstrap procedures, without macros.
(define (with-syntax-setting setting value thunk)
  (define old (setting))
  (dynamic-wind (lambda () (setting value)) thunk (lambda () (setting old))))

(define syntax-original (datum->syntax #f '(form x) '("sample.rkt" 3 4 21 8)))
(define syntax-sub (datum->syntax #f 'x '("sample.rkt" 3 10 27 1)))
(define syntax-extra (datum->syntax #f 'extra))

(list
 (list "kernel helper has exactly eight arguments"
       (= (procedure-arity do-raise-syntax-error) 8)
       (procedure-arity-includes? do-raise-syntax-error 8)
       (not (procedure-arity-includes? do-raise-syntax-error 7))
       (not (procedure-arity-includes? do-raise-syntax-error 9))
       (map (lambda (n)
              (syntax-contract? (lambda () (apply do-raise-syntax-error (make-list n #f))) "arity mismatch"))
            '(7 9)))
 (list "direct and first-class helper calls construct syntax exceptions"
       (let ([e (syntax-failure 'probe "bad syntax" #f #f '() "")])
         (and (exn:fail:syntax? e) (equal? (exn-message e) "probe: bad syntax")
              (continuation-mark-set? (exn-continuation-marks e))
              (null? (exn:fail:syntax-exprs e))))
       (with-handlers ([exn:fail:syntax? (lambda (e) (equal? (exn-message e) "probe: applied"))])
         (apply do-raise-syntax-error (list 'syntax-probe exn:fail:syntax 'probe "applied" #f #f '() ""))
         #f))
 (list "names come from syntax identifiers, not bare datum symbols"
       (equal? (exn-message (syntax-failure #f "bad" 'x #f '() "")) "?: bad\n  in: x")
       (equal? (exn-message (syntax-failure #f "bad" '(form x) #f '() "")) "?: bad\n  in: (form x)")
       (equal? (exn-message (syntax-failure #f "bad" (datum->syntax #f 'x) #f '() "")) "x: bad\n  in: x")
       (equal? (exn-message (syntax-failure #f "bad" (datum->syntax #f '(form x)) #f '() ""))
               "form: bad\n  in: (form x)"))
 (list "sub-expression data and location survive exception construction"
       (let ([e (syntax-failure #f "bad" syntax-original syntax-sub (list syntax-extra) " suffix")])
         (and (equal? (exn-message e) "sample.rkt:3:10: form: bad\n  at: x\n  in: (form x) suffix")
              (= (length (exn:fail:syntax-exprs e)) 2)
              (equal? (syntax->datum (car (exn:fail:syntax-exprs e))) 'x)
              (= (syntax-column (car (exn:fail:syntax-exprs e))) 10)
              (equal? (syntax->datum (cadr (exn:fail:syntax-exprs e))) 'extra)))
       (equal? (exn-message (syntax-failure 'form "bad" syntax-original 'x '() ""))
               "sample.rkt:3:4: form: bad\n  at: x\n  in: (form x)"))
 (list "source prefixes handle positions and missing source names"
       (equal? (exn-message (syntax-failure 'f "bad"
                                          (datum->syntax #f 'x '("sample.rkt" #f #f 14 1))
                                          #f '() ""))
               "sample.rkt::14: f: bad\n  in: x")
       (equal? (exn-message (syntax-failure 'f "bad"
                                          (datum->syntax #f 'x '(#f 3 4 14 1))
                                          #f '() ""))
               "f: bad\n  in: x")
       (equal? (exn-message (syntax-failure 'form "bad" syntax-original
                                          (datum->syntax #f 'x) '() ""))
               "sample.rkt:3:4: form: bad\n  at: x\n  in: (form x)"))
 (list "raw expressions are converted for the exception record"
       (equal? (map syntax->datum (exn:fail:syntax-exprs
                                  (syntax-failure 'f "bad" '(form x) 'x (list syntax-extra) "")))
               '(x extra))
       (equal? (syntax->datum (car (exn:fail:syntax-exprs
                                    (syntax-failure 'f "bad" #f #f (list syntax-extra) ""))))
               'extra))
 (list "source display can be disabled without discarding exception syntax"
       (with-syntax-setting error-print-source-location #f
         (lambda ()
           (define e (syntax-failure 'form "bad" syntax-original syntax-sub '() " suffix"))
           (and (equal? (exn-message e) "form: bad suffix")
                (equal? (syntax->datum (car (exn:fail:syntax-exprs e))) 'x)))))
 (list "custom syntax handlers affect name and expression text"
       (with-syntax-setting error-syntax->name-handler (lambda (stx) 'custom)
         (lambda ()
           (with-syntax-setting error-syntax->string-handler (lambda (stx width) "CUSTOM")
             (lambda ()
               (equal? (exn-message (syntax-failure #f "bad" (datum->syntax #f '(form x)) 'x '() ""))
                       "custom: bad\n  at: CUSTOM\n  in: CUSTOM"))))))
 (list "custom exception constructor receives message, marks, and syntax"
       (let ([seen #f])
         (define e
           (syntax-failure 'f "bad" #f syntax-sub '() ""
                           (lambda (message marks exprs)
                             (set! seen (and (string? message) (continuation-mark-set? marks)
                                             (equal? (syntax->datum (car exprs)) 'x)
                                             (= (syntax-column (car exprs)) 10)))
                             (exn:fail:syntax:unbound message marks exprs))))
         (and seen (exn:fail:syntax:unbound? e)))
       (exn:fail:contract:arity? (syntax-failure 'f "bad" #f #f '() "" (lambda () #f)))
       (exn:fail:contract:arity? (syntax-failure 'f "bad" #f #f '() "" (lambda (m c s) (values 1 2))))
       (let ([e (syntax-failure 'f "bad" #f #f '() "" (lambda (m c s) 'bad))])
         (and (exn:fail:contract? e) (string-contains? (exn-message e) "syntax-probe")
              (string-contains? (exn-message e) "exn:fail:syntax?")
              (string-contains? (exn-message e) "result: 'bad")))
       (exn:fail:contract? (syntax-failure 'f "bad" #f #f '() "" 12)))
 (list "invalid arguments are rejected before invoking the constructor"
       (map (lambda (index bad)
              (define called? #f)
              (define args (list 'syntax-probe (lambda (m c s) (set! called? #t) (exn:fail:syntax m c s))
                                 'form "bad" #f #f '() ""))
              (define bad-args
                (let loop ([xs args] [i 0])
                  (if (null? xs) '() (cons (if (= i index) bad (car xs)) (loop (cdr xs) (+ i 1))))))
              (and (syntax-contract? (lambda () (apply do-raise-syntax-error bad-args)) "syntax-probe")
                   (not called?)))
            '(2 3 6 6 7) (list 12 12 '(x) 'not-a-list 12))))
