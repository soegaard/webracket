#lang racket

;; Interned encodings keep the existing eq?-based runtime catalogs. The root and
;; submodule path remain distinct components; no file identity contains '#'.
(provide module-id module-id-file module-id-submodules module-id-valid?
         module-phase-id module-id-base module-id-phase
         module-id-name module-name-normalize module-name-file module-name-submodules
         module-id-stem)
(require file/sha1)

;; module-id-base : symbol? -> symbol?
;;   Recover the declaration identity shared by its phase-specific instances.
(define (module-id-base id)
  (string->symbol (car (string-split (symbol->string id) "@" #:trim? #f))))

;; module-id-phase : symbol? -> exact-integer?
;;   Read the selected code phase; existing identities select phase zero.
(define (module-id-phase id)
  (match (string-split (symbol->string id) "@" #:trim? #f)
    [(list _) 0]
    [(list _ phase) (string->number phase)]
    [_ #f]))

;; module-phase-id : symbol? exact-integer? -> symbol?
;;   Give each code phase distinct cells while preserving phase-zero identities.
(define (module-phase-id id phase)
  (unless (exact-integer? phase) (raise-argument-error 'module-phase-id "exact-integer?" phase))
  (define base (module-id-base id))
  (if (zero? phase) base (string->symbol (format "~a@~a" base phase))))

;; module-id : symbol? (listof symbol?) -> symbol?
;;   Encode a complete identity without collisions with file paths or other names.
(define (module-id file children)
  (if (null? children) file
      (string->symbol
       (string-append (symbol->string file) "#"
                      (string-join (map (lambda (name) (bytes->hex-string (string->bytes/utf-8 (symbol->string name)))) children) ".")))))

;; module-id-file : symbol? -> symbol?
;;   Recover the logical identity of the containing source file.
(define (module-id-file id)
  (string->symbol (car (string-split (symbol->string (module-id-base id)) "#" #:trim? #f))))

;; module-id-submodules : symbol? -> (listof symbol?)
;;   Decode the sequence of submodule names, including empty or Unicode symbols.
(define (module-id-submodules id)
  (match (string-split (symbol->string (module-id-base id)) "#" #:trim? #f)
    [(list _) '()]
    [(list _ names)
     (map (lambda (name) (string->symbol (bytes->string/utf-8 (hex-string->bytes name))))
          (if (equal? names "") '("") (string-split names "." #:trim? #f)))]
    [_ (error 'module-identity "invalid encoded identity: ~s" id)]))

;; module-id-valid? : any/c -> boolean?
;;   Accept canonical complete identities and existing top-level identities.
(define (module-id-valid? id)
  (and (symbol? id)
       (with-handlers ([exn:fail? (lambda (_) #f)])
         (define file (module-id-file id))
         (and (regexp-match? #px"^[A-Za-z0-9_-]+(?:/[A-Za-z0-9_-]+)*$" (symbol->string file))
              (not (eq? file 'providers))
              (exact-integer? (module-id-phase id))
              (eq? (module-phase-id (module-id file (module-id-submodules id)) (module-id-phase id)) id)))))

;; module-name-normalize : any/c -> any/c
;;   Normalize reflected and resolved paths without consulting the filesystem.
(define (module-name-normalize name)
  (match name
    [(? path?) (simplify-path name #f)]
    [`(submod ,(? path? path) ,children ...) (cons (simplify-path path #f) children)]
    [(cons (? path? path) children) (cons (simplify-path path #f) children)]
    [_ name]))

;; module-name-file : any/c -> (or/c path? #f)
;;   Locate a resolved module's containing file.
(define (module-name-file name)
  (define n (module-name-normalize name))
  (cond [(path? n) n] [(and (pair? n) (path? (car n))) (car n)] [else #f]))

;; module-name-submodules : any/c -> (listof symbol?)
;;   Extract the submodule chain from a resolved module name.
(define (module-name-submodules name)
  (define n (module-name-normalize name))
  (if (and (pair? n) (path? (car n))) (cdr n) '()))

;; module-id-name : path? symbol? -> (or/c path? pair?)
;;   Attach the identity's submodule chain to a logical or relocated source path.
(define (module-id-name file id)
  (define children (module-id-submodules id))
  (if (null? children) file (cons file children)))

;; module-id-stem : symbol? -> string?
;;   Use a short readable basename plus a full-identity digest for artifact files.
(define (module-id-stem id)
  (string-append (last (string-split (symbol->string (module-id-file id)) "/")) "-"
                 (substring (sha1 (open-input-string (symbol->string id))) 0 12)))
