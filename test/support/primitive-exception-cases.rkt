#lang racket/base

(require racket/list)

(provide exception-arities exception-primitives exception-arity-checks
         exception-boolean-primitives exception-single-refinements
         exception-arguments exception-imports native-exception-imports
         exception-cases-for exception-library-raise exception-consumer-check
         exception-consumer-expected)

(define exception-families
  '((exn)
    (exn:fail)
    (exn:fail:contract)
    (exn:fail:contract:arity)
    (exn:fail:contract:continuation)
    (exn:fail:contract:divide-by-zero)
    (exn:fail:contract:non-fixnum-result)
    (exn:fail:contract:variable 'example-id)
    (exn:fail:read (list (srcloc 'subject 1 0 1 2)))
    (exn:fail:read:eof '())
    (exn:fail:read:non-char '())))

;; exception-name : symbol? string? string? -> symbol?
;;   Spell an exception constructor alias or predicate from its type name.
(define (exception-name name prefix suffix)
  (string->symbol (string-append prefix (symbol->string name) suffix)))

(define constructor-examples
  (for*/list ([family (in-list exception-families)] [prefix (in-list '("" "make-"))])
    (cons (exception-name (car family) prefix "") (cdr family))))

(define exception-boolean-primitives
  (for/list ([family (in-list exception-families)])
    (exception-name (car family) "" "?")))

(define exception-arities
  (append (for/list ([entry (in-list constructor-examples)])
            (cons (car entry) (+ 2 (length (cdr entry)))))
          (for/list ([name (in-list exception-boolean-primitives)]) (cons name 1))
          '((exn-message . 1) (exn-continuation-marks . 1)
            (exn:fail:contract:variable-id . 1) (exn:fail:read-srclocs . 1))))
(define exception-primitives (map car exception-arities))
(define exception-single-refinements (remove* exception-boolean-primitives exception-primitives))
(define exception-arity-checks
  (for/list ([entry (in-list exception-arities)])
    (for/list ([count '(0 1 2 3 6)]) (= count (cdr entry)))))

;; exception-arguments : symbol? -> (listof list?)
;;   Exercise the inherited fields, checked subtype fields, and invalid receivers.
(define (exception-arguments name)
  (define constructor (assq name constructor-examples))
  (define predicate-family
    (for/first ([family (in-list exception-families)]
                #:when (eq? name (exception-name (car family) "" "?")))
      family))
  (cond
    [constructor
     (define payload (cdr constructor))
     (append `(("message" (current-continuation-marks) ,@payload)
               ((string-copy "mutable") (current-continuation-marks) ,@payload)
               (#f (current-continuation-marks) ,@payload)
               ("message" #f ,@payload))
             (case (car constructor)
               [(exn:fail:contract:variable make-exn:fail:contract:variable)
                '(("message" (current-continuation-marks) 7))]
               [(exn:fail:read make-exn:fail:read exn:fail:read:eof make-exn:fail:read:eof
                 exn:fail:read:non-char make-exn:fail:read:non-char)
                '(("message" (current-continuation-marks) (list 'invalid-location)))]
               [else '()]))]
    [predicate-family
     `(((,(car predicate-family) "message" (current-continuation-marks) ,@(cdr predicate-family)))
       ((exn "base" (current-continuation-marks))) (#f) ((box 1)))]
    [else
     (case name
       [(exn-message exn-continuation-marks)
        '(((exn "message" (current-continuation-marks)))
          ((make-exn:fail:read:eof "eof" (current-continuation-marks) '())) (#f) ((box 1)))]
       [(exn:fail:contract:variable-id)
        '(((make-exn:fail:contract:variable "message" (current-continuation-marks) 'binding))
          ((exn "wrong subtype" (current-continuation-marks))) (#f))]
       [(exn:fail:read-srclocs)
        '(((exn:fail:read "message" (current-continuation-marks) (list (srcloc 'source 2 0 3 1))))
          ((make-exn:fail:read:eof "eof" (current-continuation-marks) '()))
          ((exn "wrong subtype" (current-continuation-marks))) (#f))]
       [else (error 'exception-arguments "missing sample inputs for ~s" name)])]))

(define exception-imports
  '((require (only-in webracket/primitives [exn renamed-exn] [exn? renamed-exn?]
                      [make-exn:fail:read:eof renamed-make-read-eof]
                      [exn:fail:read-srclocs renamed-read-srclocs]))))

(define native-exception-imports
  '((require (only-in racket/base [exn renamed-exn] [exn? renamed-exn?]
                      [make-exn:fail:read:eof renamed-make-read-eof]
                      [exn:fail:read-srclocs renamed-read-srclocs]))))

;; constructor-call : symbol? list? boolean? -> list?
;;   Build a direct call or pass the constructor as a first-class procedure.
(define (constructor-call name arguments indirect?)
  (if indirect? `(runtime-apply ,name (list ,@arguments)) `(,name ,@arguments)))

(define constructor-contract-cases
  (append*
   (for*/list ([entry (in-list constructor-examples)] [indirect? '(#f #t)])
     (define name (car entry))
     (define payload (cdr entry))
     (define path (if indirect? 'indirect 'direct))
     (list
      (list (exception-name name "invalid-marks/" (format "/~a" path))
            `(exn-continuation-marks ,(constructor-call name (list* "message" #f payload) indirect?))
            'contract)
      (list (exception-name name "mutable-message/" (format "/~a" path))
            `(let* ([text (string-copy "before")]
                     [marks (current-continuation-marks)]
                     [e ,(constructor-call name (list* 'text 'marks payload) indirect?)])
               (string-set! text 0 #\X)
               (list (exn? e) (continuation-mark-set? (exn-continuation-marks e))
                     (eq? marks (exn-continuation-marks e)) (immutable? (exn-message e))
                     (string->symbol (exn-message e)) (string->symbol text)))
            '(returned (#t #t #t #t before Xefore)))))))

(define exception-context-cases
  '((empty-list-is-not-a-mark-set (let ([e (exn "message" '())]) e) contract)
    (exception-guard-survives-unused-value (begin (make-exn "message" #f) 'unreachable) contract)
    (exception-constructor-keeps-single-valued-operands
     (let ([e (exn (values "first" "second") (current-continuation-marks))]) e) arity)
    (exception-predicate-keeps-single-valued-operand
     (boolean=? (exn? (values 1 2)) #t) arity)
    (shadowed-exception-predicate
     (let ([exn? (lambda (x) 'truthy)]) (boolean=? (exn? #f) #t)) contract)
    (shadowed-exception-accessor
     (let ([exn-message (lambda (x) (values 1 2))]) (let ([v (exn-message #f)]) v)) arity)
    (exception-variable-id
     (let* ([e (make-exn:fail:contract:variable "message" (current-continuation-marks) 'example-id)]
            [id (exn:fail:contract:variable-id e)])
       (list (exn? e) (exn:fail? e) (exn:fail:contract? e) (exn:fail:contract:variable? e) id))
     (returned (#t #t #t #t example-id)))
    (reader-exception-fields-across-raise
     (let ([marks (current-continuation-marks)]
           [locations (list (srcloc 'subject 1 0 1 2))])
       (with-handlers ([exn:fail:read:eof?
                        (lambda (e)
                          (list (exn:fail:read? e) (exn:fail? e)
                                (exn:fail:read:non-char? e)
                                (eq? marks (exn-continuation-marks e))
                                (map srcloc-source (exn:fail:read-srclocs e))))])
         (raise (make-exn:fail:read:eof "eof" marks locations))))
     (returned (#t #t #f #t (subject))))
    (improper-reader-location-list
     (make-exn:fail:read "message" (current-continuation-marks)
                         (cons (srcloc 'subject 1 0 1 2) 'invalid-tail))
     contract)))

(define module-exception-cases
  '((renamed-exception-constructors-and-accessors
     (let* ([marks (current-continuation-marks)]
            [base (renamed-exn "base" marks)]
            [read (runtime-apply renamed-make-read-eof (list "eof" marks '()))])
       (list (boolean=? (renamed-exn? base) #t) (exn:fail:read:eof? read) (renamed-read-srclocs read)))
     (returned (#t #t ())))))

;; exception-cases-for : boolean? -> list?
;;   Add renamed imports in module programs.
(define (exception-cases-for module?)
  (append constructor-contract-cases exception-context-cases
          (if module? module-exception-cases '())))

(define exception-library-raise
  '(define (raise-library-exception)
     (raise (make-exn:fail:read:eof
             (string-copy "published") (current-continuation-marks)
             (list (srcloc 'published-source 2 3 4 5))))))

(define exception-consumer-check
  '(with-handlers ([exn:fail:read:eof?
                    (lambda (e)
                      (define locations (exn:fail:read-srclocs e))
                      (list (exn? e) (exn:fail:read? e) (immutable? (exn-message e))
                            (string->symbol (exn-message e))
                            (continuation-mark-set? (exn-continuation-marks e))
                            (and (pair? locations) (null? (cdr locations))
                                 (list (srcloc-source (car locations))))))])
     (raise-library-exception)))

(define exception-consumer-expected '(#t #t #t published #t (published-source)))
