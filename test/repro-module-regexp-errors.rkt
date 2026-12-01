#lang webracket/base

(require (only-in racket/string string-trim string-contains?))

;; Invalid regexp construction used to reach an unbound abort-current-continuation.
;; Check the public error and callback behavior, including the string-trim repros.
(define checks 0)

;; check : any/c any/c symbol? -> void?
;;   Count successful comparisons and stop at the first incorrect result.
(define (check actual expected label)
  (unless (equal? actual expected)
    (error 'regexp-errors "~s: expected ~s, got ~s" label expected actual))
  (set! checks (add1 checks)))

;; catch-value : (-> any) -> any/c
;;   Preserve the exact raised value so callback exceptions can be compared by identity.
(define (catch-value thunk)
  (with-handlers ([(lambda (_value) #t) values])
    (thunk)))

;; check-error : (-> any) (listof string?) symbol? -> void?
;;   Check the exception kind and diagnostic fields, allowing runtime message prefixes.
(define (check-error thunk fields label)
  (define e (catch-value thunk))
  (define correct?
    (and (exn:fail:contract? e)
         (not (exn:fail:contract:variable? e))
         (andmap (lambda (field) (string-contains? (exn-message e) field)) fields)))
  (check (if correct? #t (list 'unexpected-error (if (exn? e) (exn-message e) e)))
         #t label))

(define empty-message "`*`, `+`, or `{...}` operand could be empty")
(define syntax-message "missing closing parenthesis in pattern")

(for ([row (in-list (list (list 'regexp regexp regexp? #f)
                         (list 'pregexp pregexp pregexp? #f)
                         (list 'byte-regexp byte-regexp byte-regexp? #t)
                         (list 'byte-pregexp byte-pregexp byte-pregexp? #t)))])
  (define who       (car row))
  (define construct (cadr row))
  (define recognize (caddr row))
  (define bytes?    (cadddr row))
  (define empty    (if bytes? #"(?:)+" "(?:)+"))
  (define invalid  (if bytes? #"(" "("))
  (define valid    (if bytes? #"a+" "a+"))
  (define prefix   (string-append (symbol->string who) ": "))
  (define quoted-empty (if bytes? "#\"(?:)+\"" "\"(?:)+\""))
  (define quoted-invalid (if bytes? "#\"(\"" "\"(\""))
  (check-error (lambda () (construct empty))
               (list prefix empty-message (string-append "pattern: " quoted-empty)) who)
  (check-error (lambda () (construct invalid))
               (list prefix syntax-message (string-append "pattern: " quoted-invalid)) who)
  (define calls 0)
  (check (construct empty (lambda (message)
                            (set! calls (add1 calls))
                            (list 'handled message)))
         (list 'handled empty-message) who)
  (check calls 1 who)
  (check (construct invalid (lambda (message) (list 'syntax message)))
         (list 'syntax syntax-message) who)
  (check (construct empty (lambda (_message) #f)) #f who)
  (check (void? (construct empty (lambda (_message) (void)))) #t who)
  (check (call-with-values
          (lambda () (construct empty (lambda (message) (values 'handled message))))
          list)
         (list 'handled empty-message) who)
  (check (call-with-values
          (lambda () (construct empty (lambda (_message) (values))))
          list)
         '() who)
  ;; A callback runs outside the private catch, so its exception must propagate.
  (define raised (box who))
  (check (eq? (catch-value (lambda () (construct empty (lambda (_message) (raise raised)))))
               raised)
         #t who)
  ;; Nested constructor errors use their own callback and preserve the outer result.
  (check (construct empty
                    (lambda (message)
                      (list message (construct invalid (lambda (inner) (list 'inner inner))))))
         (list empty-message (list 'inner syntax-message)) who)
  (check-error (lambda () (construct empty (lambda (_message) (construct invalid))))
               (list prefix syntax-message (string-append "pattern: " quoted-invalid)) who)
  (check (recognize (construct valid (lambda (_message) (error 'regexp-errors "unexpected callback"))))
         #t who)
  (check-error (lambda () (construct 42 (lambda (_message) 'wrongly-handled)))
               (list prefix "contract violation"
                     (string-append "expected: " (if bytes? "bytes?" "string?"))
                     "given: 42") who))

(check-error (lambda () (string-trim "Save" "" #:repeat? #t))
             (list "regexp: " empty-message "pattern: \"(?:)+\"")
             'trim-empty-repeat)
(check-error (lambda () (string-trim "Save" #px"(?=S)" #:repeat? #t))
             (list "pregexp: " empty-message "pattern: \"(?:(?:(?=S)))+\"")
             'trim-zero-width-repeat)
(check (string-trim "Save" "") "Save" 'trim-empty-separator)
(check (string-trim "xxSavexxxx" "xx" #:repeat? #t) "Save" 'trim-valid-repeat)
(unless (= checks 60)
  (error 'regexp-errors "unexpected check count: ~s" checks))
(js-log "regexp-errors-ok: 60 checks")
