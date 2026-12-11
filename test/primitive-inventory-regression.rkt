#lang racket

;; Run with an explicit Racket executable through tools/verify-separate.py.
(require json rackunit racket/runtime-path
         (only-in "../pkgs/webracket-lib/compiler/cli-lib.rkt"
                  parse-webracket-cli run-webracket-cli-command)
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" primitives)
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt" list-available-primitives)
         (only-in "../pkgs/webracket-lib/compiler/private/define-foreign.rkt" ffi-wrapper-name)
         "../pkgs/webracket-lib/compiler/private/primitive-inventory.rkt"
         (only-in "../pkgs/webracket-lib/compiler/private/primitive-semantics.rkt"
                  primitive-semantics-table)
         (only-in "../pkgs/webracket-lib/compiler/webify/primitive-demands.rkt"
                  webify-primitive-name-ownership))

(define-runtime-path repo "..")
(define-runtime-path local-root "../local")
(define racket-exe (find-system-path 'exec-file))
(define node (find-executable-path "node"))

;; observe : path? list? -> (list/c integer? string? string?)
;;   Capture the normal CLI or a generated Node program.
(define (observe exe args)
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-directory repo]
                   [current-output-port stdout] [current-error-port stderr])
      (apply system*/exit-code exe (map ~a args))))
  (list status (get-output-string stdout) (get-output-string stderr)))

;; compile! : list? -> void?
;;   Run the compiler in a fresh process so one test's FFI cannot affect another.
(define (compile! options)
  (match-define (list status stdout stderr)
    (observe racket-exe (append (list "-y" (build-path repo "webracket.rkt")) options)))
  (unless (zero? status)
    (error 'primitive-inventory "compilation failed\n~a~a" stdout stderr)))

;; check-output! : string? path-string? string? -> void?
;;   Check the entire transcript, including the absence of diagnostics.
(define (check-output! label host expected)
  (define actual (observe node (list host)))
  (printf "~a actual output ~s\n" label actual)
  (check-equal? actual (list 0 expected "") label))

;; build-separately! : path? path? path? (listof path-string?) -> hash?
;;   Compile and link an inventory fixture, returning the recorded build work.
(define (build-separately! source dest cache extra)
  (compile! (append (list "--node" "--separate-modules" "--jobs" "1"
                          "--prefix" "inventory-test" "--project-root" (path-only source)
                          "--artifact-cache" cache "--dest" dest)
                    extra (list source)))
  (call-with-input-file (build-path dest "build.json") read-json))

;; check-work! : string? hash? (listof exact-nonnegative-integer?) -> void?
;;   Require the expected expansion, Wasm, and linking counters.
(define (check-work! label result expected)
  (define fields '(expansions compilerInvocations compilations assemblies links))
  (define actual (for/list ([field (in-list fields)]) (hash-ref result field)))
  (define compiled
    (for/list ([event (in-list (hash-ref result 'events))]
               #:when (equal? (hash-ref event 'stage) "compile"))
      (hash-ref event 'module)))
  (printf "~a work ~s compiled ~s\n" label (map list fields actual) compiled)
  (check-equal? actual expected label))

(module+ test
  (test-case "the compiler and semantics cover the same registered names"
    (define semantic-names
      (for/seteq ([key (in-hash-keys primitive-semantics-table)]
                  #:when (eq? (car key) 'core))
        (cadr key)))
    (check-false (check-duplicates core-primitive-registration-names eq?))
    (check-equal? (list->seteq core-primitive-registration-names) semantic-names)
    (check-equal? primitives (reverse core-primitive-registration-names)))

  (test-case "preserve the distinctions between registration and kernel ownership"
    (define registration (list->seteq core-primitive-registration-names))
    (define kernel (list->seteq kernel-primitive-names))
    (define compatibility
      (seteq 'collection-file-path 'collection-path 'prop:procedure 'raise-syntax-error
             'syntax-binding-set 'syntax-binding-set->syntax 'syntax-binding-set-extend
             'syntax-binding-set? 'syntax-deserialize 'syntax-serialize))
    (define registration-only
      (seteq 'alt-reverse 'arity-at-least 'boxed 'boxed? 'denominator 'error 'format 'fprintf
             'inclusive-range 'initialize-boxed! 'make-reader-graph 'non-empty-string? 'numerator
             'raise-unbound-variable-reference 'read-bytes-line 'regexp-match-positions
             'set-boxed! 'unboxed))
    (check-false (check-duplicates runtime-primitive-symbol-names eq?))
    (check-equal? runtime-primitive-symbol-names kernel-primitive-names)
    (check-equal? (set-subtract kernel registration) compatibility)
    (check-equal? (set-subtract registration kernel) registration-only)
    (check-equal? (webify-primitive-name-ownership 'format) 'provider-owned)
    (check-equal? (webify-primitive-name-ownership 'prop:procedure) 'runtime-owned)
    (for ([name (in-set (set-union registration kernel))])
      (check-true (primitive-ffi-name-reserved? name) (~a name)))
    (check-equal? (ffi-wrapper-name 'error) '$ffi:primitive:error)
    (check-equal? (ffi-wrapper-name 'prop:procedure) '$ffi:primitive:prop:procedure)
    (check-equal? (ffi-wrapper-name 'ffi:primitive:error) '$ffi:primitive:ffi:primitive:error)
    (check-equal? (ffi-wrapper-name 'inventory-test-foreign) '$inventory-test-foreign))

  (define work (make-temporary-file "primitive-inventory-checks-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (define ffi-source (build-path work "ffi.rkt"))
      (define ffi (build-path work "collision.ffi"))
      (display-to-file "(displayln (list (error #t) (apply error (list #f))))\n" ffi-source)
      (display-to-file
       "(define-foreign error #:module \"standard\" #:name \"truthy?\" (-> (boolean) (boolean)))\n"
       ffi)
      (test-case "a second compilation in the same process restores core error"
        (define core-source (build-path work "core-error.rkt"))
        (define listed-core-names (list-available-primitives))
        (display-to-file
         "(displayln (catch exn:fail? (lambda (e) 'core-error) (lambda () (error \"probe\"))))\n"
         core-source)
        (for* ([runtime '("--split-runtime" "--no-split-runtime")]
               [simplify? '(#f #t)])
          (for ([source (in-list (list ffi-source core-source))]
                [extra (in-list (list (list "--ffi" ffi) '()))]
                [expected (in-list '("(#t #f)\n#<void>\n" "core-error\n#<void>\n"))])
            (define dest (make-temporary-file "same-process-~a" 'directory work))
            (define filename (file-name-from-path source))
            (define label (format "same process ~a ~a simplify=~a" filename runtime simplify?))
            (define options
              (append (list "--node" "--no-stdlib" "--no-io-format-provider" runtime "--dest" dest)
                      (if simplify? '("--enable-simplify") '())
                      extra (list source)))
            (check-equal?
             (parameterize ([current-directory repo])
               (run-webracket-cli-command (parse-webracket-cli (list->vector (map ~a options)))))
             0 label)
            (check-output! label (build-path dest (path-replace-extension filename ".js")) expected)
            (check-equal? (list-available-primitives) listed-core-names label))))
      (define bootstrap (build-path work "bootstrap.rkt"))
      (display-to-file "(displayln (format \"value=~a\" 7))\n(displayln (primitive-result-arity cons))\n" bootstrap)
      (define property (build-path work "property.rkt"))
      (display-to-file
       #<<RKT
#lang webracket/base
(require (only-in racket/base [prop:procedure property]))
(struct apply-me (f) #:property property (struct-field-index f))
(define (make-step initial)
  (lambda () (set! initial (add1 initial)) initial))
(define step (make-step 3))
(displayln (list ((apply-me (lambda (x) (+ x 1))) 4) (step) (step)))
RKT
       property)
      (define provider (build-path work "provider.rkt"))
      (display-to-file "#lang webracket/base\n(displayln (format \"a~\\n    b\"))\n" provider)
      (define arity-error-source
        #<<RKT
(define events '())
(define (operand name)
  (set! events (cons name events))
  name)
(define result
  (catch exn:fail:contract:arity?
         (lambda (error-value) 'arity)
         (lambda () (cons (operand 'first) (operand 'second) (operand 'third)))))
(displayln (list result (reverse events) (primitive-result-arity cons)))

(define (caught thunk)
  (catch exn:fail? (lambda (e) 'raised) thunk))
(define tag (unsafe-root-continuation-prompt-tag))
(define inst (make-instance 'probe))
(displayln
 (list (continuation-prompt-available? tag)
       (caught (lambda () (continuation-prompt-available? tag #f)))
       (floating-point-bytes->real #"\x3f\xe0\0\0\0\0\0\0" #t)
       (fx-/wraparound 7 3)
       (void? (instance-set-variable-value! inst 'x 7))
       (instance-variable-value inst 'x)
       (make-inspector #f)
       (caught (lambda () (make-inspector)))
       (caught (lambda () (error "probe")))
       (catch symbol? (lambda (v) v) (lambda () (raise 'raised)))
       (caught (lambda () (raise-argument-error 'probe "string?" 7)))
       (caught (lambda () (raise-argument-error* 'probe 'racket "string?" 7)))
       (caught (lambda () (raise-arguments-error 'probe "probe failure" "value" 7)))
       (unsafe-fl/ 12.0 3.0) (unsafe-flmax 1.0 2.0) (unsafe-flmin 1.0 2.0)
       (unsafe-fx-/wraparound 7 3)
       (unsafe-fx< 1 2) (unsafe-fx<= 1 1) (unsafe-fx= 1 2) (unsafe-fx> 2 1) (unsafe-fx>= 1 1)
       (unsafe-fxand 6 3) (unsafe-fxior 6 3) (unsafe-fxxor 6 3)
       (caught (lambda () (apply unsafe-fl/ '(12.0 3.0))))
       (caught (lambda () (apply unsafe-fx< '(1))))
       (caught (lambda () (apply unsafe-fxand '())))))
RKT
        )
      (for* ([module? '(#f #t)]
             [runtime '("--no-split-runtime" "--split-runtime")]
             [simplify? '(#f #t)])
        (define label (format "arity error module=~a ~a simplify=~a" module? runtime simplify?))
        (test-case label
          (define dest (make-temporary-file "arity-error-~a" 'directory work))
          (define source (build-path dest "arity-error.rkt"))
          (define header
            (if module?
                (string-append "#lang webracket/base\n"
                               "(require (only-in webracket/primitives catch unsafe-root-continuation-prompt-tag\n"
                               "  make-instance instance-set-variable-value! instance-variable-value\n"
                               "  fx-/wraparound unsafe-fx-/wraparound unsafe-fl/ unsafe-flmax unsafe-flmin\n"
                               "  unsafe-fx< unsafe-fx<= unsafe-fx= unsafe-fx> unsafe-fx>= unsafe-fxand unsafe-fxior unsafe-fxxor))\n")
                ""))
          (display-to-file (string-append header arity-error-source) source)
          (compile! (append (list "--node" "--no-stdlib" "--no-io-format-provider" runtime "--dest" dest)
                            (if simplify? '("--enable-simplify") '())
                            (list source)))
          (check-output! label (build-path dest "arity-error.js")
                         (string-append "(arity (first second third) #f)\n"
                                        "(#t raised 0.5 4 #t 7 #f raised raised raised raised raised raised 4.0 2.0 1.0 4 #t #t #f #t #t 2 7 5 raised raised raised)\n"
                                        "#<void>\n"))))
      (define ordinary-cases
        (list (list 'ffi ffi-source (list "--no-io-format-provider" "--ffi" ffi) "(#t #f)\n#<void>\n")
              (list 'bootstrap bootstrap '("--no-io-format-provider") "value=7\n#f\n#<void>\n")
              (list 'property property '("--no-io-format-provider") "(5 4 5)\n#<void>\n")
              (list 'provider provider '("--io-format-provider") "ab\n#<void>\n")))
      (for* ([runtime '(monolithic split)]
             [row (in-list ordinary-cases)])
        (match-define (list name source options expected) row)
        (define label (format "~a ~a" runtime name))
        (test-case label
          (define dest (make-temporary-file "ordinary-~a" 'directory work))
          (compile!
           (append (list "--node" "--no-stdlib" "--dest" dest)
                   (if (eq? runtime 'split)
                       '("--split-runtime")
                       '("--no-split-runtime"))
                   options (list source)))
          (check-output! label (build-path dest (path-replace-extension (file-name-from-path source) ".js"))
                         expected)))

      (test-case "the separate FFI sidecar reserves the core name too"
        (define dest (make-temporary-file "sidecar-~a" 'directory work))
        (compile! (list "--node" "--no-stdlib" "--no-io-format-provider" "--enable-simplify"
                        "--split-runtime" "--split-runtime-ffi-module" "--dest" dest
                        "--ffi" ffi ffi-source))
        (check-true
         (for/or ([path (in-list (directory-list dest))])
           (regexp-match? #rx"^webracket-ffi-.*[.]wasm$" path)))
        (check-output! "FFI sidecar" (build-path dest "ffi.js") "(#t #f)\n#<void>\n"))

      (test-case "a published module using the procedure property links without its source"
        (define producer (build-path work "producer"))
        (define consumer (build-path work "consumer"))
        (make-directory producer)
        (make-directory consumer)
        (define library (build-path producer "library.rkt"))
        (define entry (build-path producer "main.rkt"))
        (define new-entry (build-path consumer "main.rkt"))
        (display-to-file
         #<<RKT
#lang webracket/base
(require (only-in racket/base [prop:procedure property]))
(provide answer)
(struct apply-me (f) #:property property (struct-field-index f))
(define (answer n)
  (define increment
    (apply-me (lambda () (set! n (add1 n)) n)))
  (list (increment) (increment)))
RKT
         library)
        (define entry-source "#lang webracket/base\n(require \"library.rkt\")\n(displayln (answer 7))\n")
        (display-to-file entry-source entry)
        (display-to-file entry-source new-entry)
        (define published (build-path work "published"))
        (define cache (build-path work "cache"))
        (define initial (build-separately! entry published cache '()))
        (check-work! "publish" initial '(3 3 3 3 1))
        (check-output! "publish" (hash-ref initial 'host) "(8 9)\n#<void>\n")
        (delete-file library)
        (check-false (file-exists? library))
        (check-false (file-exists? (build-path consumer "library.rkt")))
        (define index-path (build-path published "artifact-index.rktd"))
        (define index (call-with-input-file index-path read))
        (define dependency-index
          (hash-update index 'modules (lambda (modules) (hash-remove modules 'inventory-test/main))))
        (display-to-file (format "~s\n" dependency-index) index-path #:exists 'truncate/replace)
        (define dest (build-path work "source-free"))
        (define fresh-cache (build-path work "source-free-cache"))
        (define options (list "--artifact-only" "--artifact-index" index-path))
        (define source-free (build-separately! new-entry dest fresh-cache options))
        (check-work! "source-free" source-free '(1 1 1 1 1))
        (check-output! "source-free" (hash-ref source-free 'host) "(8 9)\n#<void>\n")
        (define warm (build-separately! new-entry dest fresh-cache options))
        (check-work! "source-free no-op" warm '(0 0 0 0 0))
        (check-output! "source-free no-op" (hash-ref warm 'host) "(8 9)\n#<void>\n")))
    (lambda () (delete-directory/files work))))
