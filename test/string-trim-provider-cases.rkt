#lang racket/base

(provide check-string-trim-provider)

;; Each row contains a label, positional arguments, sorted keywords, keyword
;; values, and the result established with the installed racket/string provider.
(define value-cases
  (list
   (list 'default '(" \t\nSave\r\n ") '() '() "Save")
   (list 'unicode-space '("\u00a0Save\u00a0") '() '() "\u00a0Save\u00a0")
   (list 'literal-once '("xxxxSavexxxx" "xx") '() '() "xxSavexx")
   (list 'literal-metacharacters '(".*Save.*" ".*") '() '() "Save")
   (list 'literal-repeat '("xxxxSavexxxx" "xx") '(#:repeat?) '(#t) "Save")
   (list 'left-only '("xxSavexx" "xx") '(#:right?) '(#f) "Savexx")
   (list 'right-only '("xxSavexx" "xx") '(#:left?) '(#f) "xxSave")
   (list 'neither '("xxSavexx" "xx") '(#:left? #:right?) '(#f #f) "xxSavexx")
   (list 'repeat-right '("xxSavexxxx" "xx") '(#:left? #:repeat?) '(#f #t) "xxSave")
   (list 'truthy '(" Save ") '(#:left? #:right?) '(yes #f) "Save ")
   (list 'truthy-repeat '("xxxxSavexxxx" "xx") '(#:repeat?) '(yes) "Save")
   (list 'overlap '("ababa" "aba") '() '() "")
   (list 'empty-input '("" "xx") '() '() "")
   (list 'empty-separator '("Save" "") '() '() "Save")
   (list 'no-match '("Save" "xx") '() '() "Save")
   (list 'regexp (list "abSaveab" #rx"[ab]+") '() '() "Save")
   (list 'regexp-alternation (list "ab" #rx"a|b") '() '() "")
   (list 'regexp-captures (list "abSaveab" #rx"(a)(b)") '() '() "Save")
   (list 'regexp-repeat (list "ababSaveabab" #rx"ab") '(#:repeat?) '(#t) "Save")
   (list 'pregexp (list "ABSaveab" #px"(?i:ab)") '() '() "Save")
   (list 'zero-width (list "Save" #px"(?=S)") '() '() "Save")))

;; Error rows also check which public operation reports the contract violation.
(define error-cases
  (list
   (list 'bad-string '(42) '() '() 'contract #rx"string-trim:.*")
   (list 'bad-separator '("Save" 42) '() '() 'contract #rx"or/c string[?] regexp[?]")
   (list 'byte-regexp (list "Save" #rx#"x") '() '() 'contract #rx"or/c string[?] regexp[?]")
   (list 'validate-disabled '(42 "x") '(#:left? #:right?) '(#f #f) 'contract #rx"string-trim:")
   (list 'validation-order '(42 43) '() '() 'contract #rx"or/c string[?] regexp[?]")
   (list 'missing-string '() '() '() 'arity #rx"arity mismatch")
   (list 'extra-positional '("Save" "x" #t) '() '() 'arity #rx"arity mismatch")
   (list 'unknown-keyword '("Save") '(#:unknown) '(#t) 'contract #rx"keyword")
   (list 'empty-repeat '("Save" "") '(#:repeat?) '(#t) 'regexp #rx"operand could be empty")
   (list 'zero-width-repeat (list "Save" #px"(?=S)") '(#:repeat?) '(#t) 'regexp #rx"operand could be empty")))

;; check-string-trim-provider : procedure? -> exact-nonnegative-integer?
;;   Check public values, errors, and procedure metadata using the same cases on host and Wasm.
(define (check-string-trim-provider trim)
  (for ([row (in-list value-cases)])
    (define actual (keyword-apply trim (caddr row) (cadddr row) (cadr row)))
    (define expected (list-ref row 4))
    (unless (equal? actual expected)
      (error 'string-trim-provider "~s: expected ~s, got ~s" (car row) expected actual)))
  (for ([row (in-list error-cases)])
    (define caught
      (with-handlers ([exn:fail? values])
        (keyword-apply trim (caddr row) (cadddr row) (cadr row))))
    (define expected-kind (list-ref row 4))
    (define correct-kind?
      (case expected-kind
        [(contract) (exn:fail:contract? caught)]
        [(arity)    (exn:fail:contract:arity? caught)]
        [(regexp)   (exn:fail:contract? caught)]))
    (unless (and correct-kind? (regexp-match? (list-ref row 5) (exn-message caught)))
      (error 'string-trim-provider "~s: unexpected result/error ~s"
             (car row) (if (exn? caught) (exn-message caught) caught))))
  (unless (equal? (procedure-arity trim) '(1 2))
    (error 'string-trim-provider "unexpected public arity ~s" (procedure-arity trim)))
  (define-values (required allowed) (procedure-keywords trim))
  (unless (and (null? required) (equal? allowed '(#:left? #:repeat? #:right?)))
    (error 'string-trim-provider "unexpected keyword metadata ~s ~s" required allowed))
  (+ (length value-cases) (length error-cases) 2))
