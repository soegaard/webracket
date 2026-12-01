#lang racket/base

;; Shared phase arithmetic and require-combinator traversal for source and includes.
(provide require-phase+ map-require-spec-paths lib-module-path->symbol module-path-compile-stub-name)
(require racket/match)

;; require-phase+ : phase? phase? -> phase?
;;   Compose integer shifts; the label phase is absorbing.
(define (require-phase+ phase shift)
  (and phase shift (+ phase shift)))

;; map-require-spec-paths : procedure? any/c [phase?] [boolean?] -> any/c
;;   Visit module paths, preserving identifiers, filters, spaces, and composed shifts.
(define (map-require-spec-paths visit spec [phase 0] [selected? #t]) ; Defaults: unfiltered runtime bindings.
  ;; recur : any/c [phase?] [boolean?] -> any/c
  ;;   Keep the enclosing filter when descending through a require combinator.
  (define (recur inner [at phase] [select? selected?])
    (map-require-spec-paths visit inner at select?))
  (match spec
    [(? module-path?) (visit spec phase selected?)]
    [`(,(and form (or 'only-in 'except-in 'rename-in)) ,inner ,identifiers ...)
     `(,form ,(recur inner) ,@identifiers)]
    [`(prefix-in ,prefix ,inner) `(prefix-in ,prefix ,(recur inner))]
    [`(combine-in ,inner ...) `(combine-in ,@(map recur inner))]
    [`(,(and form (or 'for-space 'only-space-in)) ,space ,inner ...)
     `(,form ,space ,@(map recur inner))]
    [`(only-meta-in ,mode ,inner ...)
     `(only-meta-in ,mode
        ,@(map (lambda (part) (recur part phase (and selected? (eqv? (require-phase+ phase mode) 0)))) inner))]
    [`(for-meta ,shift ,inner ...)
     `(for-meta ,shift ,@(map (lambda (part) (recur part (require-phase+ phase shift))) inner))]
    [`(,(and form (or 'for-syntax 'for-template 'for-label)) ,inner ...)
     (define shift (case form [(for-syntax) 1] [(for-template) -1] [else #f]))
     `(,form ,@(map (lambda (part) (recur part (require-phase+ phase shift))) inner))]
    [_ spec]))


;; lib-module-path->symbol : any/c -> (or/c symbol? #f)
;;   Convert simple `(lib "x.rkt" "collection" ...)` paths to shorthand names.
(define (lib-module-path->symbol module-path)
  (define (join-path-parts parts)
    (cond
      [(null? parts) ""]
      [(null? (cdr parts)) (car parts)]
      [else (string-append (car parts) "/" (join-path-parts (cdr parts)))]))
  (match module-path
    [`(lib ,file ,collections ...)
     (and (string? file)
          (andmap string? collections)
          (regexp-match? #rx"[.]rkt$" file)
          (string->symbol
           (join-path-parts
            (append collections
                    (list (regexp-replace #rx"[.]rkt$" file ""))))))]
    [_ #f]))

;; module-path-compile-stub-name : any/c -> (or/c symbol? #f)
;;   Recognize module-path spellings that should resolve to a local stub.
(define (module-path-compile-stub-name module-path)
  (cond
    [(symbol? module-path) module-path]
    [else (lib-module-path->symbol module-path)]))

