#lang racket/base

(require racket/match)

(provide unicode-primitive-arities unicode-primitives unicode-boolean-primitives unicode-arity-checks
         unicode-arguments unicode-cases-for unicode-imports unicode-comparable-observation)

(define unicode-boolean-primitives
  '(char-alphabetic? char-lower-case? char-upper-case? char-title-case? char-numeric? char-symbolic?
    char-punctuation? char-graphic? char-whitespace? char-blank? char-iso-control? char-extended-pictographic?))

(define unicode-primitive-arities
  (append (for/list ([name (in-list unicode-boolean-primitives)]) (cons name 1))
          '((char-general-category . 1) (char-grapheme-break-property . 1) (char-utf-8-length . 1)
            (string-grapheme-span . (2 3)) (string-utf-8-length . (1 2 3))
            (bytes-utf-8-length . (1 2 3 4)) (char-grapheme-step . 2))))
(define unicode-primitives (map car unicode-primitive-arities))

(define unicode-arity-checks
  (for/list ([entry (in-list unicode-primitive-arities)])
    (define arity (cdr entry))
    (for/list ([n '(0 1 2 3 6)])
      (if (list? arity) (and (memv n arity) #t) (= n arity)))))

;; unicode-arguments : symbol? -> (listof list?)
;;   Supply stable Unicode samples and invalid inputs independently of metadata.
(define (unicode-arguments name)
  (case name
    [(char-alphabetic?) '((#\A) (#\u0345) (#\1) (#f) (42))]
    [(char-lower-case?) '((#\λ) (#\u00AA) (#\A) (#f))]
    [(char-upper-case?) '((#\Λ) (#\u2160) (#\a) (#f))]
    [(char-title-case?) '((#\u01C5) (#\u01C4) (#f))]
    [(char-numeric?) '((#\u0660) (#\u00B2) (#\a) (#f))]
    [(char-symbolic?) '((#\$) (#\u2605) (#\a) (#f))]
    [(char-punctuation?) '((#\.) (#\u2014) (#\a) (#f))]
    [(char-graphic?) '((#\u0301) (#\λ) (#\space) (#f))]
    [(char-whitespace?) '((#\u0085) (#\u00A0) (#\u200B) (#f))]
    [(char-blank?) '((#\tab) (#\u00A0) (#\newline) (#f))]
    [(char-iso-control?) '((#\u001F) (#\space) (#\u009F) (#\u00A0) (#f))]
    [(char-extended-pictographic?) '((#\U0001F600) (#\u2708) (#\a) (#f))]
    [(char-general-category) '((#\A) (#\u0301) (#\uE000) (#f))]
    [(char-grapheme-break-property) '((#\return) (#\u0301) (#\u200D) (#\U0001F1E9) (#f))]
    [(char-utf-8-length)
     '((#\u007F) (#\u0080) (#\u07FF) (#\u0800) (#\uFFFF) (#\U00010000) (#\U0010FFFF) (#f))]
    [(string-grapheme-span)
     '(("e\u0301x" 0) ("e\u0301x" 0 1) ("\r\nx" 0) ("x" 1 1) (#f 0) ("x" #f) ("x" 0 2) ("x" 1 0))]
    [(string-utf-8-length)
     '(("Aλ🙂") ("Aλ🙂" 1) ("Aλ🙂" 1 2) ("Aλ🙂" 3 3) (#f) ("x" #f) ("x" 0 2) ("x" 1 0))]
    [(bytes-utf-8-length)
     '(((bytes #xC3 #xA9 #x41)) ((bytes #xFF)) ((bytes #xFF) #\?)
       ((bytes #xFF #xC3 #xA9) #f 1) ((bytes #xC3 #xA9) #f 0 2)
       ((bytes #xC3 #xA9) #\? 0 1) (#f) (#"x" #t) (#"x" #f 0 2))]
    [(char-grapheme-step) '((#\a 0) (#\return 0) (#f 0) (#\a #f) (#\a 18446744073709551616))]
    [else (error 'unicode-arguments "missing sample inputs for ~s" name)]))

;; unicode-call : symbol? symbol? list? -> list?
;;   Exercise either direct lowering or first-class dispatch through apply.
(define (unicode-call style name arguments)
  (if (eq? style 'direct)
      (cons name arguments)
      `(runtime-apply ,name (list ,@arguments))))

(define unicode-discrepancies
  '((unicode-variation-selector-property char-grapheme-break-property (#\uFE0F) Extend Other)
    (unicode-variation-selector-span string-grapheme-span ("a\uFE0Fx" 0) 2 1)
    (unicode-compatibility-ideograph-numeric char-numeric? (#\uF96B) #t #f)
    (unicode-truncated-byte-slice bytes-utf-8-length ((bytes #xC3 #xA9) #f 0 1) #f 1)))

(define unicode-result-cases
  '((unicode-grapheme-stream
     (let*-values ([(first state) (char-grapheme-step #\a 0)]
                   [(combining next) (char-grapheme-step #\u0301 state)]
                   [(boundary last) (char-grapheme-step #\b next)])
       (list first combining boundary (fixnum? last) (zero? last)))
     (returned (#f #f #t #t #f)))
    (unicode-grapheme-ranges
     (list (string-grapheme-span "🇩🇰x" 0) (string-grapheme-span "\r\nx" 0 1)
           (string-grapheme-span "e\u0301x" 0) (string-grapheme-span "x" 1 1))
     (returned (2 1 2 0)))
    (unicode-invalid-byte-result
     (let ([result (bytes-utf-8-length (bytes #xFF))]) result)
     (returned #f))
    (unicode-replacement-byte-result
     (let ([result (bytes-utf-8-length (bytes #xFF) #\?)]) result)
     (returned 1))
    (unicode-discarded-character-check (begin (char-blank? #f) 'done) contract)
    (unicode-character-operand-once
     (let ([calls 0])
       (define outcome
         (observe-single-result
          (lambda () (char-alphabetic? (begin (set! calls (add1 calls)) #f)))))
       (list outcome calls))
     (returned (contract 1)))
    (unicode-discarded-byte-range-check
     (begin (bytes-utf-8-length #"x" #f 0 2) 'done) contract)
    (unicode-character-operand-value-count
     (char-alphabetic? (values #\a #\b)) arity)
    (unicode-shadowed-length
     (let ([char-utf-8-length (lambda (c) (values c c))])
       (let ([result (char-utf-8-length #\x)]) result))
     arity)
    (unicode-shadowed-predicate
     (let ([char-numeric? (lambda (c) 'non-boolean)]) (char-numeric? #\a))
     (returned non-boolean))))

(define module-unicode-cases
  '((unicode-renamed-character-predicate (renamed-char-alphabetic? #\λ) (returned #t))
    (unicode-renamed-byte-length (runtime-apply renamed-bytes-utf-8-length (list (bytes #xFF))) (returned #f))
    (unicode-renamed-grapheme-step
     (let ([result (renamed-char-grapheme-step #\a 0)]) result)
     arity)))

(define unicode-imports
  '((require (only-in racket/base [char-alphabetic? renamed-char-alphabetic?]
                                  [bytes-utf-8-length renamed-bytes-utf-8-length]
                                  [char-grapheme-step renamed-char-grapheme-step]))))

;; unicode-cases-for : boolean? boolean? -> list?
;;   Retain explicit native and target results for the existing Unicode differences.
(define (unicode-cases-for native? module?)
  (append
   (for*/list ([repro (in-list unicode-discrepancies)] [style '(direct first-class)])
     (match-define (list label name arguments native target) repro)
     (list (string->symbol (format "~a-~a" label style))
           (unicode-call style name arguments)
           `(returned ,(if native? native target))))
   (for/list ([style '(direct first-class)])
     (list (string->symbol (format "unicode-grapheme-step-one-value-~a" style))
           `(let ([result ,(unicode-call style 'char-grapheme-step '(#\a 0))]) result)
           'arity))
   unicode-result-cases
   (if module? module-unicode-cases '())))

;; unicode-comparable-observation : datum? -> datum?
;;   Compare the grapheme boundary and the zero-state sentinel across runtimes.
(define (unicode-comparable-observation observation)
  (match observation
    [`(observation ,id char-grapheme-step ,style ,args ,after ,same-port? ,events
                   (returned (,boundary (,tags ,state)) ,aliases))
     `(observation ,id char-grapheme-step ,style ,args ,after ,same-port? ,events
                   (returned (,boundary (,tags ,(zero? state))) ,aliases))]
    [_ observation]))
