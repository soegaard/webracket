#lang racket/base

(require racket/list racket/match racket/set)
(provide normalize-linklet-handlers linklet-free-variables)

;; formal-names : any/c -> (listof symbol?)
;;   Include dotted and rest arguments when tracking lexical scope.
(define (formal-names formals)
  (cond [(symbol? formals) (list formals)]
        [(pair? formals) (cons (car formals) (formal-names (cdr formals)))]
        [else '()]))

;; definition-names : list? -> (listof symbol?)
;;   Collect definitions in a linklet body, including spliced begins.
(define (definition-names body)
  (append-map (lambda (form)
                (match form
                  [`(define-values ,names ,_) names]
                  [`(begin ,forms ...) (definition-names forms)]
                  [_ '()])) body))

;; map-expression : any/c set? (any/c set? -> any/c) -> any/c
;;   Traverse executable forms with their lexical scope, leaving literals alone.
(define (map-expression expr bound walk)
  (match expr
    [`(,(and tag (or 'quote 'quote-syntax)) ,_) expr]
    [`(lambda ,formals ,body ...)
     `(lambda ,formals ,@(map (lambda (e) (walk e (set-union bound (list->seteq (formal-names formals))))) body))]
    [`(case-lambda (,formalss ,bodiess ...) ...)
     `(case-lambda
        ,@(for/list ([formals (in-list formalss)] [body (in-list bodiess)])
            `(,formals ,@(map (lambda (e) (walk e (set-union bound (list->seteq (formal-names formals))))) body))))]
    [`(,(and tag (or 'let-values 'letrec-values)) ((,namess ,rhss) ...) ,body ...)
     (define inside (set-union bound (list->seteq (append* namess))))
     `(,tag ,(for/list ([names (in-list namess)] [rhs (in-list rhss)])
               `(,names ,(walk rhs (if (eq? tag 'letrec-values) inside bound))))
            ,@(map (lambda (e) (walk e inside)) body))]
    [`(define-values ,names ,rhs) `(define-values ,names ,(walk rhs bound))]
    [(? pair?) (map (lambda (e) (walk e bound)) expr)]
    [_ expr]))

;; free-names : any/c -> set?
;;   Find free references without mistaking literals or binding names for uses.
(define (free-names expr)
  (define names (mutable-seteq))
  ;; walk : any/c set? -> any/c
  ;;   Accumulate references outside the current lexical scope.
  (define (walk e bound)
    (when (and (symbol? e) (not (set-member? bound e))) (set-add! names e))
    (map-expression e bound walk))
  (walk expr (seteq))
  names)

;; linklet-free-variables : linklet? [#:normalized? boolean?] -> (listof symbol?)
;;   Find intrinsic references, excluding imports, definitions, and lexical binders.
(define (linklet-free-variables linklet #:normalized? [normalized? #f]) ; Default: native external/local import pairs.
  (match-define `(linklet ,groups ,_exports ,body ...) linklet)
  (define bound
    (list->seteq
     (append (definition-names body)
             (for*/list ([group (in-list groups)] [binding (in-list group)])
               (match binding [(list first second) (if normalized? first second)] [(? symbol? local) local])))))
  (sort (for/list ([name (in-set (free-names `(begin ,@body)))] #:unless (set-member? bound name)) name) symbol<?))

;; normalize-linklet-handlers : normalized-linklet? list? -> (values linklet? list? list?)
;;   Lower complete native handler scaffolding before resolving private imports.
;;   Linked rows supply exact compiled owners; the host expansion artifact is untouched.
(define (normalize-linklet-handlers linklet linked-imports)
  (define helpers
    (for/hasheq ([row (in-list linked-imports)]
                 #:when (and (eq? (cadr row) 'racket/private/more-scheme)
                             (memq (caddr row) '(call-handled-body select-handler/no-breaks select-handler/breaks-as-is))))
      (values (car row) (caddr row))))
  (if (zero? (hash-count helpers))
      (values linklet '() '())
      (normalize-handler-body linklet helpers)))

;; normalize-handler-body : normalized-linklet? hash? -> (values linklet? list? list?)
;;   Traverse only modules whose compiled imports include native handler helpers.
(define (normalize-handler-body linklet helpers)
  (match-define `(linklet ,groups ,exports ,body ...) linklet)
  (define imported (list->seteq (map car (append* groups))))
  (define rewritten (mutable-seteq))
  ;; Use a deterministic, capture-free import instead of inserting a bare catch*.
  (define symbols (mutable-seteq))
  ;; collect : any/c -> void?
  ;;   Reserve even quoted spellings to keep introduced names deterministic.
  (define (collect value)
    (cond [(symbol? value) (set-add! symbols value)]
          [(pair? value) (collect (car value)) (collect (cdr value))]))
  (collect linklet)
  (define catcher
    (let loop ([n 0])
      (define name (string->symbol (format "webracket:handler-catch*:~a" n)))
      (if (set-member? symbols name) (loop (add1 n)) name)))
  ;; primitive? : any/c symbol? set? -> boolean?
  ;;   Accept an unshadowed linklet primitive, never a same-name imported binding.
  (define (primitive? name expected bound)
    (and (eq? name expected) (not (set-member? bound name)) (not (set-member? imported name))))
  ;; helper? : any/c symbol? set? -> boolean?
  ;;   Require exact compiled provenance and absence of lexical shadowing.
  (define (helper? name expected bound)
    (and (not (set-member? bound name)) (eq? (hash-ref helpers name #f) expected)))
  ;; recognize : any/c set? -> (or/c pair? #f)
  ;;   Check the whole scaffold before dropping the break-state and selector thunks.
  (define (recognize expr bound)
    (match expr
      [`(let-values (((,bpz) (,cms #f ,key)))
          (,call ,bpz-use
                 (lambda (,exception) (,select ,exception-use ,bpz-select (,lst ,pairs ...)))
                 ,(and thunk `(lambda () ,_ ...))))
       (define inside (set-add bound bpz))
       (define selector-scope (set-add inside exception))
       (and (symbol? bpz) (symbol? exception) (not (eq? bpz exception))
            (eq? bpz bpz-use) (eq? bpz bpz-select) (eq? exception exception-use)
            (primitive? cms 'continuation-mark-set-first bound)
            (primitive? key 'break-enabled-key bound)
            (helper? call 'call-handled-body inside)
            (or (helper? select 'select-handler/no-breaks selector-scope)
                (helper? select 'select-handler/breaks-as-is selector-scope))
            (primitive? lst 'list selector-scope)
            (not (set-member? (free-names thunk) bpz))
            (for/and ([pair (in-list pairs)])
              (match pair
                [`(,cons-name ,(? symbol? pred) ,(? symbol? handler))
                 (and (primitive? cons-name 'cons selector-scope)
                      (not (memq pred (list bpz exception)))
                      (not (memq handler (list bpz exception))))]
                [_ #f]))
            (begin
              (set-add! rewritten call)
              (set-add! rewritten select)
              `(,catcher (list ,@(map cadr pairs)) (list ,@(map caddr pairs)) ,thunk)))]
      [_ #f]))
  ;; walk : any/c set? -> any/c
  ;;   Normalize nested handlers while preserving all surrounding bindings.
  (define (walk expr bound)
    (define replacement (recognize expr bound))
    (map-expression (or replacement expr) bound walk))
  (define top-bound (list->seteq (definition-names body)))
  (define new-body (map (lambda (form) (walk form top-bound)) body))
  (define referenced (free-names `(begin ,@new-body)))
  (define exported
    (list->seteq (map (lambda (binding) (if (pair? binding) (car binding) binding)) exports)))
  (define removed
    (for/list ([name (in-set rewritten)]
                #:unless (or (set-member? referenced name) (set-member? exported name))) name))
  (define changed? (not (set-empty? rewritten)))
  (values
   `(linklet ,(append (for/list ([group (in-list groups)])
                       (filter (lambda (binding) (not (memq (car binding) removed))) group))
                     (if changed? (list (list (list catcher 'catch*))) '()))
             ,exports ,@new-body)
   removed
   (if changed? (list (list catcher '#%kernel 'catch*)) '())))
