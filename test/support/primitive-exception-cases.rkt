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
    (exn:fail:read:non-char '())
    (exn:fail:out-of-memory)
    (exn:fail:unsupported)
    (exn:fail:user)
    (exn:fail:filesystem)
    (exn:fail:filesystem:exists)
    (exn:fail:filesystem:version)
    (exn:fail:filesystem:errno (cons 2 'posix))
    (exn:fail:filesystem:missing-module 'subject)
    (exn:fail:network)
    (exn:fail:network:errno (cons 3 'gai))
    (exn:fail:syntax (list (datum->syntax #f 'subject)))
    (exn:fail:syntax:missing-module (list (datum->syntax #f 'subject)) 'subject)
    (exn:fail:syntax:unbound (list (datum->syntax #f 'subject)))))

(define exception-accessor-examples
  '((exn:fail:filesystem:errno-errno
     (exn:fail:filesystem:errno "message" (current-continuation-marks) (cons 2 'posix)))
    (exn:fail:filesystem:missing-module-path
     (make-exn:fail:filesystem:missing-module "message" (current-continuation-marks) 17))
    (exn:fail:network:errno-errno
     (make-exn:fail:network:errno "message" (current-continuation-marks) (cons 3 'gai)))
    (exn:fail:syntax-exprs
     (exn:fail:syntax:unbound "message" (current-continuation-marks) (list (datum->syntax #f 'subject))))
    (exn:fail:syntax:missing-module-path
     (make-exn:fail:syntax:missing-module "message" (current-continuation-marks) '() 17))))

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
            (exn:fail:contract:variable-id . 1) (exn:fail:read-srclocs . 1))
          (for/list ([example (in-list exception-accessor-examples)]) (cons (car example) 1))))
(define exception-primitives (map car exception-arities))
(define exception-single-refinements
  (append (remove* exception-boolean-primitives exception-primitives)
          '(exn:fail:filesystem:missing-module? exn:fail:syntax?
            exn:fail:syntax:missing-module? exn:fail:syntax:unbound?)))
(define exception-arity-checks
  (for/list ([entry (in-list exception-arities)])
    (for/list ([count '(0 1 2 3 6)]) (= count (cdr entry)))))

;; exception-arguments : symbol? -> (listof list?)
;;   Exercise the inherited fields, checked subtype fields, and invalid receivers.
(define (exception-arguments name)
  (define constructor (assq name constructor-examples))
  (define accessor (assq name exception-accessor-examples))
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
               [(exn:fail:filesystem:errno make-exn:fail:filesystem:errno
                 exn:fail:network:errno make-exn:fail:network:errno)
                '(("message" (current-continuation-marks) 17)
                  ("message" (current-continuation-marks) (cons 1/2 'posix))
                  ("message" (current-continuation-marks) (cons 1 'invalid-domain)))]
               [(exn:fail:syntax make-exn:fail:syntax exn:fail:syntax:unbound make-exn:fail:syntax:unbound)
                '(("message" (current-continuation-marks) (list 'invalid-expression)))]
               [(exn:fail:syntax:missing-module make-exn:fail:syntax:missing-module)
                '(("message" (current-continuation-marks) (list 'invalid-expression) 'subject))]
               [else '()]))]
    [predicate-family
     `(((,(car predicate-family) "message" (current-continuation-marks) ,@(cdr predicate-family)))
       ((exn "base" (current-continuation-marks))) (#f) ((box 1)))]
    [accessor
     `(,(cdr accessor) ((exn "wrong subtype" (current-continuation-marks))) (#f))]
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

;; exception-imports-from : symbol? -> list?
;;   Keep native and WebRacket binding aliases paired in the matrix.
(define (exception-imports-from source)
  `((require (only-in ,source [exn renamed-exn] [exn? renamed-exn?]
                      [make-exn:fail:read:eof renamed-make-read-eof]
                      [exn:fail:read-srclocs renamed-read-srclocs]
                      [make-exn:fail:filesystem:missing-module renamed-make-filesystem-missing]
                      [exn:fail:filesystem:missing-module? renamed-filesystem-missing?]
                      [exn:fail:filesystem:missing-module-path renamed-filesystem-missing-path]
                      [make-exn:fail:syntax:missing-module renamed-make-syntax-missing]))))

(define exception-imports (exception-imports-from 'webracket/primitives))
(define native-exception-imports (exception-imports-from 'racket/base))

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
     contract)
    (filesystem-missing-constructor-binding
     (exn? (runtime-apply make-exn:fail:filesystem:missing-module
                          (list "message" (current-continuation-marks) 'subject)))
     (returned #t))
    (filesystem-missing-predicate-binding
     (exn:fail:filesystem:missing-module?
      (exn:fail:filesystem:missing-module "message" (current-continuation-marks) 'subject))
     (returned #t))
    (filesystem-missing-path-binding
     (exn:fail:filesystem:missing-module-path
      (exn:fail:filesystem:missing-module "message" (current-continuation-marks) 17))
     (returned 17))
    (errno-fields-and-inheritance
     (let* ([marks (current-continuation-marks)]
            [file-error (make-exn:fail:filesystem:errno "message" marks (cons 2 'windows))]
            [network-error (exn:fail:network:errno "message" marks (cons 3 'gai))])
       (list (exn:fail:filesystem? file-error) (exn:fail:network? network-error)
             (exn:fail:filesystem:errno-errno file-error) (exn:fail:network:errno-errno network-error)))
     (returned (#t #t (2 . windows) (3 . gai))))
    (remaining-exception-guard-survives-unused-value
     (begin (make-exn:fail:network "message" #f) 'unreachable)
     contract)
    (four-argument-syntax-constructor
     (let* ([ctor make-exn:fail:syntax:missing-module]
            [marks (current-continuation-marks)]
            [stx (datum->syntax #f 'subject)]
            [e (runtime-apply ctor (list "message" marks (list stx) 17))])
       (list (procedure-arity-includes? ctor 3) (procedure-arity-includes? ctor 4)
             (procedure-arity-includes? ctor 5) (exn:fail:syntax? e)
             (exn:fail:syntax:missing-module? e) (eq? stx (car (exn:fail:syntax-exprs e)))
             (exn:fail:syntax:missing-module-path e)))
     (returned (#f #t #f #t #t #t 17)))
    (improper-exception-syntax-list
     (make-exn:fail:syntax "message" (current-continuation-marks)
                          (cons (datum->syntax #f 'subject) 'invalid-tail))
     contract)
    (syntax-constructor-keeps-single-valued-operands
     (let ([result (exn:fail:syntax:missing-module "message" (current-continuation-marks)
                                                   '() (values 'subject 'other))]) result)
     arity)))

(define module-exception-cases
  '((renamed-exception-constructors-and-accessors
     (let* ([marks (current-continuation-marks)]
            [base (renamed-exn "base" marks)]
            [read (runtime-apply renamed-make-read-eof (list "eof" marks '()))])
       (list (boolean=? (renamed-exn? base) #t) (exn:fail:read:eof? read) (renamed-read-srclocs read)))
     (returned (#t #t ())))
    (renamed-filesystem-and-syntax-exception-bindings
     (let* ([marks (current-continuation-marks)]
            [file-error (renamed-make-filesystem-missing "file" marks 'subject)]
            [syntax-error (runtime-apply renamed-make-syntax-missing (list "syntax" marks '() 17))])
       (list (boolean=? (renamed-filesystem-missing? file-error) #t)
             (renamed-filesystem-missing-path file-error)
             (exn:fail:syntax:missing-module-path syntax-error)))
     (returned (#t subject 17)))))

;; exception-cases-for : boolean? -> list?
;;   Add renamed imports in module programs.
(define (exception-cases-for module?)
  (append constructor-contract-cases exception-context-cases
          (if module? module-exception-cases '())))

(define exception-library-raise
  '(define (raise-library-exception kind)
     (define message (string-copy "published"))
     (define marks (current-continuation-marks))
     (case kind
       [(filesystem) (raise (make-exn:fail:filesystem:missing-module message marks 17))]
       [(syntax) (raise (make-exn:fail:syntax:missing-module
                         message marks (list (datum->syntax #f 'published-form)) 'published-module))]
       [else (raise (make-exn:fail:read:eof message marks (list (srcloc 'published-source 2 3 4 5))))])))

(define exception-consumer-check
  '(let ()
     (define (fields e)
       (list (immutable? (exn-message e)) (string->symbol (exn-message e))
             (continuation-mark-set? (exn-continuation-marks e))))
     (list
      (with-handlers ([exn:fail:read:eof?
                       (lambda (e)
                         (define locations (exn:fail:read-srclocs e))
                         (list (exn? e) (exn:fail:read? e) (fields e)
                               (and (pair? locations) (null? (cdr locations))
                                    (srcloc-source (car locations)))))])
        (raise-library-exception 'reader))
      (with-handlers ([exn:fail:filesystem:missing-module?
                       (lambda (e) (list (exn:fail:filesystem? e) (fields e)
                                         (exn:fail:filesystem:missing-module-path e)))])
        (raise-library-exception 'filesystem))
      (with-handlers ([exn:fail:syntax:missing-module?
                       (lambda (e)
                         (define exprs (exn:fail:syntax-exprs e))
                         (list (exn:fail:syntax? e) (fields e) (exn:fail:syntax:missing-module-path e)
                               (and (pair? exprs) (null? (cdr exprs)) (syntax-e (car exprs)))))])
        (raise-library-exception 'syntax)))))

(define exception-consumer-expected
  '((#t #t (#t published #t) published-source)
    (#t (#t published #t) 17)
    (#t (#t published #t) published-module published-form)))
