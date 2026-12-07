#lang racket/base

(provide path-arities path-arity-checks path-primitives path-boolean-primitives path-single-refinements
         path-arguments path-imports path-cases-for)

(define path-arities
  `((path? . 1) (path-for-some-system? . 1) (path-string? . 1) (path-element? . 1)
    (absolute-path? . 1) (relative-path? . 1) (complete-path? . 1)
    (path-has-extension? . 2)
    (string->path . 1) (bytes->path . (1 2)) (path->string . 1) (path->bytes . 1)
    (string->path-element . (1 2)) (bytes->path-element . (1 2 3))
    (path-element->string . 1) (path-element->bytes . 1) (path-convention-type . 1)
    (build-path . ,(arity-at-least 1)) (build-path/convention-type . ,(arity-at-least 2))
    (split-path . 1) (explode-path . 1) (path->directory-path . 1) (cleanse-path . 1)
    (path-only . 1) (path-replace-extension . 2) (path-add-extension . (2 3))
    (path-get-extension . 1) (path-replace-suffix . 2) (path-add-suffix . 2)))

(define path-primitives (map car path-arities))
(define path-arity-checks
  (for/list ([spec (in-list path-arities)])
    (define arity (cdr spec))
    (for/list ([count '(0 1 2 3 6)])
      (cond [(arity-at-least? arity) (>= count (arity-at-least-value arity))]
            [(list? arity) (and (memv count arity) #t)]
            [else (= count arity)]))))

(define path-boolean-primitives
  '(path? path-for-some-system? path-string? path-element? absolute-path?
    relative-path? complete-path? path-has-extension?))
(define path-single-refinements
  '(path-string? path-element? path-has-extension?
    path->string string->path-element bytes->path-element path-element->string
    explode-path path-only path-replace-extension path-add-extension
    path-get-extension path-replace-suffix path-add-suffix))

;; path-arguments : symbol? -> (listof list?)
;;   Sample each positional shape with lexical paths and invalid arguments.
(define (path-arguments name)
  (case name
    [(path? path-for-some-system? path-string? path-element?)
     '(((bytes->path #"leaf" 'unix)) ((bytes->path #"C:\\leaf" 'windows))
       ((bytes->path #"a/b" 'unix)) ("leaf") ("") (#f)
       ((bytes->path #"C:leaf" 'windows)) ((bytes->path #"leaf///" 'unix)))]
    [(absolute-path? relative-path? complete-path?)
     '(("/a") ("a/") ((bytes->path #"C:\\leaf" 'windows))
       ((bytes->path #"C:leaf" 'windows)) ((bytes->path #"1:leaf" 'windows))
       ((bytes->path #"\\leaf" 'windows)) ((bytes->path #"\\\\server\\share\\leaf" 'windows))
       ("") ((string #\a #\nul)) (#f))]
    [(path-has-extension?) '(("leaf.txt" #".txt") ("leaf.txt" "txt") ("leaf" #".txt")
                             (".txt" #".txt") ("leaf.txt/" #".txt") ("leaf.txt///" #".txt")
                             ("leaf" #"") ("." #"") (#f #".txt"))]
    [(string->path) '(("λ") ("") (#f))]
    [(bytes->path) '((#"a/b") (#"C:\\leaf" 'windows) (#"a" 'unix) (#"" 'unix) (#"a" 'other) (#f))]
    [(path->string)
     '(((bytes->path #"leaf" 'unix)) ((bytes->path #"C:\\leaf" 'windows))
       ((bytes->path (bytes 255 65) 'unix)) ("leaf") (#f))]
    [(path->bytes path-convention-type)
     '(((bytes->path #"leaf" 'unix)) ((bytes->path #"C:\\leaf" 'windows)) ("leaf") (#f))]
    [(string->path-element) '(("leaf") ("leaf" #t) ("a/b" #t) ("a/b" #f) ("" #t) (#f))]
    [(bytes->path-element)
     '((#"leaf") (#"leaf" 'windows) (#"a/b" 'unix #t) (#"a/b" 'unix #f)
       (#"leaf" 'unix #t) (#"C:leaf" 'windows) (#"" 'unix) (#f))]
    [(path-element->string path-element->bytes)
     '(((bytes->path #"leaf/" 'unix)) ((bytes->path #"leaf\\" 'windows))
       ((bytes->path #"a/b" 'unix)) ("leaf") (#f)
       ((bytes->path #"C:leaf" 'windows)) ((bytes->path #"leaf///" 'unix))
       ((bytes->path (bytes 255 65) 'unix)))]
    [(build-path) '(("a") ("a" "b" 'up "leaf") ("a" "/b") ("a" #f))]
    [(build-path/convention-type)
     '(('unix "leaf") ('windows "C:\\a" "leaf")
       ('windows (bytes->path #"C:\\a" 'windows) (bytes->path #"leaf" 'windows))
       ('unix "a" 'same 'up "leaf") ('other "leaf") ('unix #f))]
    [(split-path explode-path)
     '(("leaf") ("a/b/") ("/") ("a/../b") ("a/leaf///")
       ((bytes->path #"C:\\a\\leaf" 'windows)) ((bytes->path #"C:leaf" 'windows))
       ((bytes->path #"C:\\" 'windows)) ((bytes->path #"\\\\server\\share\\leaf" 'windows)) (#f))]
    [(path->directory-path)
     '(("leaf") ("a/b/") ("/") ("a/../b") ((bytes->path #"C:\\a\\leaf" 'windows)) (#f))]
    [(cleanse-path)
     '(("leaf") ("a/b/") ("a//b/") ("/") ("a/../b") ((bytes->path #"C:\\a\\leaf" 'windows))
       ((bytes->path #"C:leaf" 'windows)) ((bytes->path #"\\\\server\\share\\leaf" 'windows))
       ((bytes->path #"\\\\server\\share\\\\leaf" 'windows)) (#f))]
    [(path-only) '(("a/leaf.txt") ("leaf") (".hidden") ("a.txt/") (#f))]
    [(path-get-extension) '(("a/leaf.txt") ("leaf") (".hidden") ("a.txt/") ("a.txt///")
                            ("a.") ((bytes->path #"C:\\leaf.txt" 'windows)) (#f))]
    [(path-replace-extension path-replace-suffix path-add-suffix)
     '(("a/leaf.tar.gz" #".txt") ("leaf" ".txt") (".hidden" #".txt") ("leaf" #f) (#f #".txt"))]
    [(path-add-extension) '(("a/leaf.tar.gz" #".txt") ("a/leaf.txt" ".new" "--")
                            (".hidden" #".txt") ("leaf" #f) ("leaf.txt" ".new" #f) (#f #".txt"))]
    [else (error 'path-arguments "missing sample inputs for ~s" name)]))

(define path-cases
  '((path-bytes-mutable-snapshot
     (let* ([p (bytes->path #"leaf" 'unix)] [saved (path->bytes p)])
       (bytes-set! saved 0 90)
       (list (immutable? saved) (bytes->list saved) (bytes->list (path->bytes p))))
     (returned (#f (90 101 97 102) (108 101 97 102))))
    (path-bytes-snapshots-input
     (let* ([input (bytes-copy #"leaf")] [p (bytes->path input 'unix)])
       (bytes-set! input 0 90)
       (bytes->list (runtime-apply path->bytes (list p))))
     (returned (108 101 97 102)))
    (path-string-mutable-snapshots
     (let* ([p (string->path "leaf")] [s (path->string p)]
            [element (runtime-apply path-element->string (list p))])
       (string-set! s 0 #\Z)
       (string-set! element 0 #\X)
       (list (string=? s "Zeaf") (string=? element "Xeaf") (string=? (path->string p) "leaf")))
     (returned (#t #t #t)))
    (path-string-invalid-utf8
     (let ([p (bytes->path (bytes 255 65) 'unix)])
       (list (map char->integer (string->list (path->string p)))
             (map char->integer (string->list (path-element->string p)))))
     (returned ((65533 65) (63 65))))
    (cleanse-preserves-existing-path
     (let ([p (bytes->path #"C:\\a\\leaf" 'windows)])
       (eq? p (cleanse-path p)))
     (returned #t))
    (bytes->path-element-first-class
     (list (string=? (path-element->string (runtime-apply bytes->path-element (list #"leaf"))) "leaf")
           (bytes->list (path-element->bytes (runtime-apply bytes->path-element (list #"leaf" 'windows))))
           (runtime-apply bytes->path-element (list #"a/b" 'unix #t)))
     (returned (#t (108 101 97 102) #f)))
    (path-element-first-class-contract
     (runtime-apply bytes->path-element (list #"a/b" 'unix #f)) contract)
    (path-element-first-class-arity (runtime-apply bytes->path-element '()) arity)
    (windows-drive-looking-element
     (let ([p (bytes->path-element #"C:leaf" 'windows)])
       (let-values ([(base name directory?) (split-path p)])
         (list (relative-path? p) (eq? base 'relative) (path-element? name)
               (bytes=? (path-element->bytes name) #"C:leaf") directory?)))
     (returned (#t #t #t #t #f)))
    (path-conventions
     (let ([p (build-path/convention-type 'windows
                                         (bytes->path #"C:\\a" 'windows)
                                         (bytes->path #"leaf" 'windows))])
       (list (path? p) (path-for-some-system? p) (complete-path? p)
             (path-convention-type p) (bytes=? (path->bytes p) #"C:\\a\\leaf")))
     (returned (#f #t #t windows #t)))
    (windows-root-kinds
     (for/list ([p (in-list (list (bytes->path #"C:leaf" 'windows)
                                  (bytes->path #"\\leaf" 'windows)
                                  (bytes->path #"leaf" 'windows)
                                  (bytes->path #"\\\\server\\share\\leaf" 'windows)))])
       (list (absolute-path? p) (relative-path? p) (complete-path? p)))
     (returned ((#t #f #t) (#t #f #f) (#f #t #f) (#t #f #t))))
    (invalid-path-predicates
     (list (observe-single-result (lambda () (absolute-path? #f)))
           (observe-single-result (lambda () (relative-path? #f)))
           (observe-single-result (lambda () (complete-path? #f)))
           (absolute-path? "") (relative-path? "") (complete-path? ""))
     (returned (contract contract contract #f #f #f)))
    (explode-windows-root
     (let ([parts (explode-path (bytes->path #"C:\\a\\leaf" 'windows))])
       (map bytes->list (map path->bytes parts)))
     (returned ((67 58 92) (97) (108 101 97 102))))
    (directory-extension
     (list (path-has-extension? "a.txt/" #".txt")
           (path-has-extension? "a.txt///" #".txt")
           (path-has-extension? ".txt/" #".txt")
           (bytes=? (path-get-extension "a.txt/") #".txt")
           (bytes=? (path-get-extension "a.txt///") #".txt")
           (path-get-extension "a."))
     (returned (#t #t #f #t #t #f)))
    (split-path-three-values
     (let-values ([(base name directory?) (split-path "a/leaf/")])
       (list (string=? (path->string base) "a/") (string=? (path->string name) "leaf") directory?))
     (returned (#t #t #t)))
    (split-path-single-binder (let ([part (split-path "a/leaf")]) part) arity)
    (path-result-keeps-contract
     (let ([result (path->string "leaf")]) result)
     contract)
    (path-predicate-keeps-contract (boolean=? (path-has-extension? "leaf" #f) #t) contract)
    (path-predicate-evaluates-arguments-once
     (let ([count 0])
       (define result
         (boolean=? (path-has-extension? (begin (set! count (add1 count)) "leaf.txt") #".txt") #t))
       (list result count))
     (returned (#t 1)))
    (shadowed-path-predicate
     (let ([path-string? (lambda (p) 'truthy)]) (boolean=? (path-string? "leaf") #t)) contract)
    (shadowed-path-converter
     (let ([path->string (lambda (p) (values p p))])
       (let ([result (path->string "leaf")]) result))
     arity)))

(define path-imports
  '((require (only-in racket/base [path? renamed-path?] [path->bytes renamed-path->bytes]
                      [split-path renamed-split-path]
                      [path-string? renamed-path-string?]
                      [path-replace-extension renamed-path-replace-extension]
                      [path-add-extension renamed-path-add-extension])
             (only-in racket/path path-element? path-has-extension? path-get-extension
                      path-only [path-only renamed-path-only]))))

;; path-cases-for : boolean? -> list?
;;   Share the runtime repros and add module-only import checks.
(define (path-cases-for module?)
  (append
   path-cases
   (if module?
       '((renamed-path-predicate (boolean=? (renamed-path? (string->path "leaf")) #t) (returned #t))
         (renamed-path-converter (bytes=? (renamed-path->bytes (string->path "leaf")) #"leaf") (returned #t))
         (renamed-path-only (string=? (path->string (renamed-path-only "a/leaf")) "a/") (returned #t))
         (module-path-string
          (list (path-string? "a")
                (runtime-apply renamed-path-string? (list #f)))
          (returned (#t #f)))
         (module-path-replace-extension
          (let ([p (renamed-path-replace-extension "a.txt" #".bin")])
            (bytes=? (path->bytes p) #"a.bin"))
          (returned #t))
         (module-path-add-extension
          (let ([p (runtime-apply renamed-path-add-extension (list "a.txt" #".bin" #"--"))])
            (bytes=? (path->bytes p) #"a--txt.bin"))
          (returned #t))
         (renamed-split-path-single-binder (let ([part (renamed-split-path "leaf")]) part) arity))
       '())))
