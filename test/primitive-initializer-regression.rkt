#lang racket

;; Run through verify-separate.py with an explicit Racket executable.
(require rackunit racket/runtime-path
         (only-in webracket/primitives [not renamed-not])
         (prefix-in c: (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                                primitive-behavior-binding-name
                                current-simplify-profile-stats reset-counter! parse unexpand
                                simplify-LFE flatten-topbegin infer-names convert-quotations
                                explicit-begin explicit-case-lambda α-rename/prepare α-rename/finish
                                current-assigned-analysis uncover-assigned! lower-letrec-values
                                unparse-all unparse-LFE unparse-LFE2+))
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-letrec-strategy current-provider-owned-primitive-aliases)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-inventory.rkt" runtime-primitive-symbol-names)
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-initializer.rkt"
                  primitive-initializer-call-kind)
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm/core/runtime-symbol-constants.rkt"
                  core-runtime-primitive-symbol-constants))

(define-runtime-path repo "..")
(define-runtime-path local-root "../local")

;; parsed : any/c -> LFE T
;;   Parse one isolated program through the normal expander.
(define (parsed expression)
  (c:reset-counter!)
  (c:parse (c:unexpand (topexpand (datum->syntax #f expression)))))

;; lowered : any/c -> datum?
;;   Observe Waddell lowering with the real assigned-variable analysis.
(define (lowered expression)
  (define named (c:infer-names (c:flatten-topbegin (parsed expression))))
  (define ecl (c:explicit-case-lambda (c:explicit-begin (c:convert-quotations named))))
  (define-values (prepared environment) (c:α-rename/prepare ecl))
  (define renamed (c:α-rename/finish prepared environment))
  (define ir
    (parameterize ([current-letrec-strategy 'waddell]
                   [c:current-assigned-analysis (c:uncover-assigned! renamed)])
      (c:lower-letrec-values renamed)))
  (c:unparse-all (c:unparse-LFE2+ ir)))

;; call-order : any/c (listof symbol?) -> (listof symbol?)
;;   Extract the selected calls from lowered IR without inspecting generated names.
(define (call-order ir operators)
  (cond
    [(not (pair? ir)) '()]
    [(memq (car ir) operators) (cons (car ir) (call-order (cdr ir) operators))]
    [else (append (call-order (car ir) operators) (call-order (cdr ir) operators))]))

;; profile : any/c (or/c hash? #f) -> datum?
;;   Collect profiling data and return the simplified program for comparison.
(define (profile expression stats)
  (parameterize ([c:current-simplify-profile-stats stats])
    (c:unparse-all (c:unparse-LFE (c:simplify-LFE (parsed expression))))))

;; profile-count : hash? symbol? symbol? -> exact-nonnegative-integer?
;;   Read a single operator count from an application bucket.
(define (profile-count stats bucket operator)
  (hash-ref (hash-ref (hash-ref stats bucket (hasheq)) operator (hasheq)) 'count 0))

;; compile-and-run : path? path? symbol? boolean? boolean? [list?] -> values
;;   Compile with the selected lowering and inspect actual Node output before cleanup.
(define (compile-and-run source work strategy split? simplify? [extra '()])
  (define dest (make-temporary-file "output-~a" 'directory work))
  (dynamic-wind
    void
    (lambda ()
      (define transcript (open-output-string))
      (define args
        (append (list "--node" "--no-stdlib" "--no-io-format-provider" "--dest" (path->string dest)
                      (if split? "--split-runtime" "--no-split-runtime") (format "--letrec-~a" strategy))
                (if simplify? '("--enable-simplify") '())
                extra (list (path->string source))))
      (define compiled
        (with-handlers ([exn:fail?
                         (lambda (e) (error 'primitive-initializers "~a\n~a" (exn-message e)
                                            (get-output-string transcript)))])
          (parameterize ([current-directory repo]
                         [current-output-port transcript] [current-error-port transcript])
            (cond
              [(null? extra) (run-webracket-cli-command (parse-webracket-cli (list->vector args)))]
              [else
               ;; CLI FFI registration is process-wide. Give explicit foreign imports a fresh host.
               (apply system*/exit-code (find-system-path 'exec-file) "-y" (build-path repo "webracket.rkt") args)]))))
      (unless (zero? compiled) (error 'primitive-initializers "~a" (get-output-string transcript)))
      (define stdout (open-output-string))
      (define stderr (open-output-string))
      (define host (build-path dest (path-replace-extension (file-name-from-path source) ".js")))
      (define status
        (parameterize ([current-output-port stdout] [current-error-port stderr])
          (system*/exit-code (find-executable-path "node") host)))
      (values status (get-output-string stdout) (get-output-string stderr)))
    (lambda () (delete-directory/files dest))))

(module+ test
  (test-case "the runtime receives the ordered primitive name inventory"
    (check-false (check-duplicates runtime-primitive-symbol-names eq?))
    (check-equal? core-runtime-primitive-symbol-constants runtime-primitive-symbol-names))

  (test-case "portions of the profile count describe no effects or allocation"
    (define source
      `(lambda (consume not x index)
         (consume (, #'renamed-not x))
         (consume (fixnum? x))
         (consume (not x))
         (consume (box x))
         (consume (vector-ref x index))
         (consume (+ x index))))
    (define stats (make-hasheq))
    (check-equal? (profile source stats) (profile source #f))
    (check-equal? (profile-count stats 'unsimplified-apps 'consume) 6)
    (check-equal? (profile-count stats 'unsimplified-pure-apps 'consume) 2)
    (check-equal? (profile-count stats 'unsimplified-foldable-looking-apps 'consume) 1)
    (check-equal? (c:primitive-behavior-binding-name #'renamed-not) 'not)
    (parameterize ([current-provider-owned-primitive-aliases (seteq 'not)])
      (check-false (c:primitive-behavior-binding-name #'renamed-not))))

  (test-case "only a matching reviewed signature grants an initializer class"
    (for ([row '((not 1 pure) (fixnum? 1 pure) (box 1 allocates)
                 (box-immutable 1 allocates) (cons 2 allocates) (vector 3 allocates)
                 (vector-ref 2 #f) (make-vector 1 #f) (make-vector 2 #f) (+ 2 #f)
                 (not 0 #f) (not 2 #f) (chaperone-struct 2 #f))])
      (match-define (list name argc expected) row)
      (check-equal? (primitive-initializer-call-kind name argc 1) expected (~s row)))
    (check-false (primitive-initializer-call-kind 'not 1 2)))

  (test-case "lowering moves safe predicates and keeps allocating operands in order"
    (for ([name '(not fixnum?)])
      (define expr `(lambda (x) (letrec ([a (js-log "before")] [b (,name x)]) (list a b))))
      (check-equal? (call-order (lowered expr) (list 'js-log name)) (list name 'js-log)))
    (for ([expr '((letrec ([a (js-log "before")] [b (not 1099511627776)]) (list a b))
                  (let ([x #f])
                    (letrec ([a (begin (js-log "before") (set! x #t))] [b (not x)]) (list a b))))])
      (check-equal? (call-order (lowered expr) '(js-log not)) '(js-log not))))

  (define failures
    '((live-arithmetic
       (letrec ([x (begin (js-log "before") 1)] [y (+ #f 1)]) (list x y))
       "exn:fail:contract [+]: contract violation")
      (bounds
       (letrec ([x (begin (js-log "before") 1)] [y (vector-ref '#(1) 3)]) (list x y))
       "exn:fail:contract vector-ref:")
      (forward
       (letrec ([x (begin (js-log "before") 1)] [y (not later)] [later #f]) (list x y later))
       "exn:fail:contract:variable later:")
      (zero-operand
       (letrec ([x (begin (js-log "before") 1)] [y (not (values))]) (list x y))
       "exn:fail:contract:arity ")
      (multiple-operand
       (letrec ([x (begin (js-log "before") 1)] [y (not (values 1 2))]) (list x y))
       "exn:fail:contract:arity ")
      (binding-arity
       (letrec-values ([(x) (begin (js-log "before") 1)] [(y z) (not #f)]) (list x y z))
       "exn:fail:contract:arity ")))

  (define work (make-temporary-file "primitive-initializers-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (for ([row (in-list failures)])
        (match-define (list label expr _) row)
        (call-with-output-file (build-path work (format "~a.rkt" label))
          (lambda (out) (writeln expr out))))
      (define normal (build-path work "normal.rkt"))
      (display-to-file
       #<<RKT
(displayln
 (list (let ([x #f])
         (define (change!) (js-log "assign") (set! x #t) 'done)
         (letrec ([a (change!)] [b (not x)]) (list a b)))
       (letrec ([first (box (begin (js-log "box-1") 7))]
                [second (box (begin (js-log "box-2") 7))]
                [third (box 7)] [fourth (box 7)])
         (list (unbox first) (unbox second) (eq? first second) (eq? third fourth)))
       (letrec ([box-a (box-immutable 7)] [box-b (box-immutable 7)]
                [pair-a (cons 7 '())] [pair-b (cons 7 '())]
                [vector-a (vector 7)] [vector-b (vector 7)])
         (list (eq? box-a box-b) (eq? pair-a pair-b) (eq? vector-a vector-b)))))
RKT
       normal)
      (define module-source (build-path work "imports.rkt"))
      (display-to-file
       #<<RKT
#lang webracket/base
(require (only-in webracket/primitives [not core-not]) (prefix-in provider: "negation.rkt"))
(define (run x)
  (letrec ([a (begin (js-log "init") 'done)] [b (core-not x)] [c (provider:not x)]) (list a b c)))
(displayln (run #f))
RKT
       module-source)
      (display-to-file "#lang webracket/base\n(provide not)\n(define (not v) (js-log \"provider\") 'provider)\n"
                       (build-path work "negation.rkt"))
      (define foreign-source (build-path work "foreign.rkt"))
      (display-to-file "(letrec ([x (begin (js-log \"before\") 1)] [y (not #f)]) (displayln (list x y)))\n"
                       foreign-source)
      (define ffi (build-path work "foreign.ffi"))
      (display-to-file "(define-foreign not #:module \"standard\" #:name \"truthy?\" (-> (boolean) (boolean)))\n" ffi)

      (for* ([strategy '(waddell scc)] [split? '(#f #t)] [simplify? '(#f #t)])
        (define mode (list strategy (if split? 'split 'monolithic) simplify?))
        (for ([row (in-list failures)])
          (match-define (list label _ diagnostic) row)
          (test-case (~s (cons label mode))
            (define-values (status stdout stderr)
              (compile-and-run (build-path work (format "~a.rkt" label)) work strategy split? simplify?))
            (printf "INITIALIZER-ERROR ~s ~s ~s\n" (cons label mode) status stdout)
            (check-not-equal? status 0 stderr)
            (check-regexp-match (regexp (string-append "^before\n#\\(struct " diagnostic))
                                stdout stderr)))
        (for ([row (in-list
                    (list (list 'normal normal '() "assign\nbox-1\nbox-2\n((done #f) (7 7 #f #f) (#f #f #f))\n#<void>\n")
                          (list 'imports module-source '() "init\nprovider\n(done #t provider)\n#<void>\n")
                          (list 'ffi foreign-source (list "--ffi" (path->string ffi)) "before\n(1 #f)\n#<void>\n")))])
          (match-define (list label source extra expected) row)
          (test-case (~s (cons label mode))
            (define-values (status stdout stderr) (compile-and-run source work strategy split? simplify? extra))
            (printf "INITIALIZER-OUTPUT ~s ~s\n" (cons label mode) stdout)
            (check-equal? status 0 stderr)
            (check-equal? stderr "")
            (check-equal? stdout expected)))))
    (lambda () (delete-directory/files work))))
