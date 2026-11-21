#lang webracket/base

(require racket/list
         "sort-provider-direct.rkt"
         "sort-provider-included.rkt")

;; check-sort : any/c any/c symbol? -> void?
;;   Check sort results without depending on generated provider names.
(define (check-sort actual expected who)
  (unless (equal? actual expected)
    (error who "expected ~s, got ~s" expected actual)))

;; Both minimal repros failed with opposite two/four-argument mismatches.
(check-sort (sort-direct '(3 1 2) <) '(1 2 3) 'direct-repro)
(check-sort (sort-included '(3 1 2) <) '(1 2 3) 'included-repro)
(check-sort (sort-companion-assq 'answer '((answer . 42))) '(answer . 42) 'companion-assq)
(check-sort (sort-companion-filter positive? '(-1 0 1 2)) '(1 2) 'companion-filter)
(check-sort (sort '(3 1 2) <) '(1 2 3) 'public-sort)
(check-sort (procedure-arity-includes? sort 2) #t 'public-arity-two)
(check-sort (procedure-arity-includes? sort 4) #f 'public-arity-four)
(check-sort (sort '((3 c) (1 a) (1 b)) < #:key car)
            '((1 a) (1 b) (3 c)) 'public-key)
(check-sort (sort-included/key '((3 c) (1 a) (1 b)) < car)
            '((1 a) (1 b) (3 c)) 'included-key)
(define key-count 0)
(check-sort (sort-included/cached
             '((3 c) (1 a) (2 b)) <
             (lambda (value)
               (set! key-count (add1 key-count))
               (car value)))
            '((1 a) (2 b) (3 c)) 'included-cached-key)
(check-sort key-count 3 'cached-key-count)
(check-sort (sort-included '() <) '() 'empty-sort)
(js-log "module-sort-provider-ok")
