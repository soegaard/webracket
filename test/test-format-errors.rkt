;; Shared checks for the supported bootstrap formatting subset and its errors.
;; The basics runner disables io/format; the provider runner explicitly enables it.
;; Provider-only directives and regexp rendering have separate fixtures.
;; Compile the bootstrap version with `--no-stdlib --no-io-format-provider`.

(define (catch-contract/contains? thunk . needles)
  (let ([message
         (with-handlers ([exn:fail:contract?
                          (lambda (exn)
                            (exn-message exn))])
           (thunk)
           #f)])
    (and message
         (andmap (lambda (needle)
                   (string-contains? message needle))
                 needles))))

(struct format-plain (a b))
(struct format-writable ()
  #:property prop:custom-write
  (lambda (_self out _mode)
    (display "writable" out)))
(struct format-mode-writable ()
  #:property prop:custom-write
  (lambda (_self out mode)
    (display mode out)))

(list
 (list "format string type errors are catchable with who"
       (catch-contract/contains?
        (lambda () (format 42))
         "format: contract violation"
        "string?"
        "given: 42"))
 (list "fprintf string type errors are catchable with who"
       (and
        (catch-contract/contains?
         (lambda () (fprintf 42 "~a" 1))
         "fprintf"
         "output-port?"
         "given: 42")
        (catch-contract/contains?
         (lambda ()
           (let ([out (open-output-string)])
             (fprintf out 42)))
         "fprintf: contract violation"
         "string?"
         "given: 42")))
 (list "fprintf reports its own name for format errors"
       (let ([out (open-output-string)])
         (and (catch-contract/contains?
               (lambda () (fprintf out "~a"))
               "fprintf: format string requires 1 arguments, given 0")
              (catch-contract/contains?
               (lambda () (fprintf out "~q" 1))
               "fprintf: ill-formed pattern string"
               "tag `~q` not allowed")
              (catch-contract/contains?
               (lambda () (fprintf out "~c" 42))
               "fprintf: format string requires a character"
               "bad argument: 42"))))
 (list "format argument count errors are catchable"
       (and
        (catch-contract/contains?
         (lambda () (format "~a"))
         "format"
         "format string requires 1 arguments, given 0")
        (catch-contract/contains?
         (lambda () (format "" 1))
         "format"
         "format string requires 0 arguments, given 1"
         "arguments were: 1")
        (catch-contract/contains?
         (lambda () (format "~a" 1 2))
         "format"
         "format string requires 1 arguments, given 2"
         "arguments were: 1 2")
        (catch-contract/contains?
         (lambda () (format "~a ~s" 1))
         "format"
         "format string requires 2 arguments, given 1"
         "arguments were: 1")))
 (list "format ill-formed pattern errors are catchable"
       (and
        (catch-contract/contains?
         (lambda () (format "~"))
         "format"
         "ill-formed pattern string"
         "cannot end in `~`")
        (catch-contract/contains?
         (lambda () (format "~q" 1))
         "format"
         "ill-formed pattern string"
         "tag `~q` not allowed"
         "arguments were: 1")
        (catch-contract/contains?
         (lambda () (format "~." 1))
         "format"
         "ill-formed pattern string"
         "tag `~.` not followed by"
         "arguments were: 1")
        (catch-contract/contains?
         (lambda () (format "~.q" 1))
         "format"
         "ill-formed pattern string"
         "tag `~.` not followed by"
         "arguments were: 1")))
 (list "format print mode quotes expressions"
       (and (equal? (format "~v" '(1 2)) "'(1 2)")
            (equal? (format "~v" 'sample) "'sample")
            (equal? (format "~v" (box "x")) "'#&\"x\"")
            (equal? (format "~v" (mcons 'x 'y)) "(mcons 'x 'y)")))
 (list "format accepts uppercase value directives"
       (and (equal? (format "~A" 'sample) "sample")
            (equal? (format "~S" "x") "\"x\"")
            (equal? (format "~V" 'sample) "'sample")))
 (list "format accepts character and numeric directives"
       (and (equal? (format "~c/~C" #\A #\Z) "A/Z")
            (equal? (format "~b ~B ~o ~O ~x ~X" 5 5 9 9 31 31)
                    "101 101 11 11 1f 1f")))
 (list "format character and numeric directive errors are catchable"
       (and
        (catch-contract/contains?
         (lambda () (format "~c" 1))
         "format"
         "requires a character"
         "bad argument: 1"
         "arguments were: 1")
        (catch-contract/contains?
         (lambda () (format "~b" 1.5))
         "format"
         "requires a exact integer"
         "bad argument: 1.5"
         "arguments were: 1.5")
        (catch-contract/contains?
         (lambda () (format "~x" #f))
         "format"
         "requires a exact integer"
         "bad argument: #f"
         "arguments were: #f")))
 (list "format diagnostics use error-value->string-handler"
       (let ([old (error-value->string-handler)])
         (error-value->string-handler
          (lambda (v _width)
            (cond
              [(number? v) "CUSTOM-NUMBER"]
              [(boolean? v) "CUSTOM-BOOLEAN"]
              [else "CUSTOM-VALUE"])))
         (let ([ok (and
                    (catch-contract/contains?
                     (lambda () (format "" 1))
                     "format"
                     "format string requires 0 arguments, given 1"
                     "arguments were: CUSTOM-NUMBER")
                    (catch-contract/contains?
                     (lambda () (format "~a" 1 2))
                     "format"
                     "format string requires 1 arguments, given 2"
                     "arguments were: CUSTOM-NUMBER CUSTOM-NUMBER")
                    (catch-contract/contains?
                     (lambda () (format "~c" 1))
                     "format"
                     "requires a character"
                     "bad argument: CUSTOM-NUMBER"
                     "arguments were: CUSTOM-NUMBER")
                    (catch-contract/contains?
                     (lambda () (format "~x" #f))
                     "format"
                     "requires a exact integer"
                     "bad argument: CUSTOM-BOOLEAN"
                     "arguments were: CUSTOM-BOOLEAN")
                    (catch-contract/contains?
                     (lambda () (fprintf 42 "~a" 1))
                     "fprintf"
                     "output-port?"
                     "given: CUSTOM-NUMBER"))])
           (error-value->string-handler old)
           ok)))
 (list "format truncation directives use error-print-width"
       (let ([old (error-print-width)])
         (error-print-width 5)
         (let ([ok (and (equal? (format "~.a" "abcdef") "ab...")
                        (equal? (format "~.A" "abcdef") "ab...")
                        (equal? (format "~.s" "abcdef") "\"a...")
                        (equal? (format "~.S" "abcdef") "\"a...")
                        (equal? (format "~.v" "abcdef") "\"a...")
                        (equal? (format "~.V" '(1 2 3)) "'(...")
                        (equal? (format "~.a" '(1 2 3)) "(1..."))])
           (error-print-width old)
           ok)))
 (list "format truncation accepts bignum error-print-width"
       (let ([old (error-print-width)])
         (error-print-width 536870912)
         (let ([ok (and (equal? (format "~.a" "abcdef") "abcdef")
                        (equal? (format "~e" "abcdef") "\"abcdef\""))])
           (error-print-width old)
           ok)))
 (list "format error-value directive uses Racket-style default printing"
       (and (equal? (format "~e" "abcdef") "\"abcdef\"")
            (equal? (format "~E" (string->symbol "a b")) "'|a b|")
            (equal? (format "~e" '(1 "x" #:k)) "'(1 \"x\" #:k)")
            (equal? (format "~e" (box "x")) "'#&\"x\"")
            (equal? (format "~e" (mcons 1 (mcons 2 '())))
                    "(mcons 1 (mcons 2 '()))")))
 (list "format error-value directive uses error-print-width"
       (let ([old (error-print-width)])
         (error-print-width 5)
         (let ([ok (and (equal? (format "~e" "abcdef") "\"a...")
                        (equal? (format "~e" '(1 2 3)) "'(..."))])
           (error-print-width old)
           ok)))
 (list "format error-value directive uses error-value->string-handler"
       (let ([old (error-value->string-handler)]
             [width-text (number->string (error-print-width))])
         (error-value->string-handler
          (lambda (v width)
            (string-append
             "custom:"
             (cond
               [(symbol? v) (symbol->string v)]
               [(number? v) (number->string v)]
               [else "value"])
             "/"
             (number->string width))))
         (let ([ok (and (equal? (format "~e" 'abc)
                                (string-append "custom:abc/" width-text))
                        (catch-contract/contains?
                         (lambda () (format 42))
                         "format"
                         "string?"
                         (string-append "given: custom:42/" width-text)))])
           (error-value->string-handler old)
           ok)))
 (list "format error-value directive handles byte and non-string handler results"
       (let ([old (error-value->string-handler)])
         (error-value->string-handler (lambda (_v _width) #"bytes-result"))
         (let ([bytes-ok (equal? (format "~e" 'abc) "bytes-result")])
           (error-value->string-handler (lambda (_v _width) #f))
           (let ([ok (and bytes-ok
                          (equal? (format "~e" 'abc) "..."))])
             (error-value->string-handler old)
             ok))))
 (list "format renders mutable pairs without traps"
       (and (equal? (format "~a" (mcons 'x 'y)) "{x . y}")
            (equal? (format "~s" (mcons 'x 'y)) "{x . y}")
            (equal? (format "~a" (mcons 1 (mcons 2 '()))) "{1 2}")))
 (list "format error messages render mutable pairs"
       (catch-contract/contains?
        (lambda () (format (mcons 'x 'y)))
        "format" "string?" "given: (mcons 'x 'y)"))
 (list "format error messages render byte converters"
       (catch-contract/contains?
        (lambda () (format (bytes-open-converter "UTF-8" "UTF-8")))
        "format" "string?" "given: #<bytes-converter>"))
 (list "format error messages render uninterruptible locks"
       (catch-contract/contains?
        (lambda () (format (unsafe-make-uninterruptible-lock)))
        "format" "string?" "given: #<uninterruptible-lock>"))
 (list "format renders opaque runtime values without traps"
       (let ([sema (make-semaphore)]
             [will (make-will-executor)]
             [logger (make-logger)]
             [receiver (make-log-receiver (current-logger) 'debug)]
             [converter (bytes-open-converter "UTF-8" "UTF-8")]
             [lock (unsafe-make-uninterruptible-lock)])
         (and (equal? (format "~a" sema) "#<semaphore>")
              (equal? (format "~s" (semaphore-peek-evt sema)) "#<semaphore-peek-evt>")
              (equal? (format "~a" will) "#<will-executor>")
              (equal? (format "~a" logger) "#<logger>")
              (equal? (format "~a" receiver) "#<log-receiver>")
              (equal? (format "~a" converter) "#<bytes-converter>")
              (equal? (format "~a" lock) "#<uninterruptible-lock>"))))
 (list "format renders thread and custodian values without traps"
       (let ([thread-text (format "~a" (current-thread))]
             [cust (current-custodian)])
         (and (string-contains? thread-text "#<thread")
              (equal? (format "~a" (current-thread-group)) "#<thread-group>")
              (equal? (format "~a" (make-thread-cell 1)) "#<thread-cell>")
              (equal? (format "~a" cust) "#<custodian>")
              (equal? (format "~a" (make-custodian-box cust 1)) "#<custodian-box>")
              (equal? (format "~a" (current-security-guard)) "#<security-guard>"))))
 (list "format renders weak boxes and control values without traps"
       (let-values ([(prop pred acc) (make-impersonator-property 'demo)])
         (and (equal? (format "~a" (make-weak-box 1)) "#<weak-box>")
              (equal? (format "~s" (make-continuation-mark-key 'k))
                      "#<continuation-mark-key>")
              (equal? (format "~a" (current-continuation-marks))
                      "#<continuation-mark-set>")
              (equal? (format "~a" (current-parameterization))
                      "#<parameterization>")
              (equal? (format "~s" prop)
                      "#<impersonator-property>"))))
 (list "format error messages render weak boxes and control values"
       (and
        (catch-contract/contains?
         (lambda () (format (make-weak-box 1)))
         "format" "string?" "given: #<weak-box>")
        (catch-contract/contains?
         (lambda () (format (make-continuation-mark-key 'k)))
         "format" "string?" "given: #<continuation-mark-key>")
        (catch-contract/contains?
         (lambda () (format (current-parameterization)))
         "format" "string?" "given: #<parameterization>")
        (catch-contract/contains?
         (lambda ()
           (let-values ([(prop pred acc) (make-impersonator-property 'demo)])
             (format prop)))
         "format" "string?" "given: #<impersonator-property>")))
 (list "format renders graph and location values without traps"
       (let ([sv       (stencil-vector #b101 'a "b")]
             [empty-sv (stencil-vector 0)]
             [loc      (srcloc "file" 1 2 3 4)])
         (and (equal? (format "~a" (make-ephemeron 'k 'v)) "#<ephemeron>")
              (equal? (format "~s" (make-placeholder 'x)) "#<placeholder>")
              (equal? (format "~a" (make-hash-placeholder '((a . 1)))) "#<hash-placeholder>")
              (equal? (format "~a" sv) "#<stencil 5: a b>")
              (equal? (format "~s" sv) "#<stencil 5: a \"b\">")
              (equal? (format "~a" empty-sv) "#<stencil 0>")
              (equal? (format "~a" loc) "#(struct:srcloc file 1 2 3 4)")
              (equal? (format "~s" loc) "#(struct:srcloc \"file\" 1 2 3 4)"))))
 (list "format error messages render graph and location values"
       (and
        (catch-contract/contains?
         (lambda () (format (make-ephemeron 'k 'v)))
         "format" "string?" "given: #<ephemeron>")
        (catch-contract/contains?
         (lambda () (format (make-placeholder 'x)))
         "format" "string?" "given: #<placeholder>")
        (catch-contract/contains?
         (lambda () (format (make-hash-placeholder '((a . 1)))))
         "format" "string?" "given: #<hash-placeholder>")
        (catch-contract/contains?
         (lambda () (format (stencil-vector #b1 'x)))
         "format" "string?" "given: #<stencil 1: x>")
        (catch-contract/contains?
         (lambda () (format (srcloc "file" 1 2 3 4)))
         "format" "string?" "given: #(struct:srcloc \"file\" 1 2 3 4)")))
 (list "format write mode preserves container element quoting"
       (and (equal? (format "~a" #"abc") "abc")
            (equal? (format "~s" #"abc") "#\"abc\"")
            (equal? (format "~s" (box "x")) "#&\"x\"")
            (equal? (format "~s" (hash 'a "x")) "#hash((a . \"x\"))")
            (equal? (format "~s" (hasheq 'a "x")) "#hasheq((a . \"x\"))")))
 (list "format error messages render write-mode containers"
       (and
        (catch-contract/contains?
         (lambda () (format #"abc"))
         "format" "string?" "given: #\"abc\"")
        (catch-contract/contains?
         (lambda () (format (box "x")))
         "format" "string?" "given: '#&\"x\"")
        (catch-contract/contains?
         (lambda () (format (hash 'a "x")))
         "format" "string?" "given: '#hash((a . \"x\"))")))
 (list "format renders symbols in display and write modes"
       (and (equal? (format "~a" (string->symbol "a b")) "a b")
            (equal? (format "~s" 'abc) "abc")
            (equal? (format "~s" (string->symbol "a b")) "|a b|")
            (equal? (format "~s" (string->symbol "")) "||")
            (equal? (format "~s" (string->symbol "#:x")) "|#:x|")
            (equal? (format "~s" (string->symbol "a|b")) "a\\|b")
            (equal? (format "~s" (string->symbol "|")) "\\|")
            (equal? (format "~s" (string->symbol ".")) "|.|")
            (equal? (format "~s" (string->symbol "1")) "|1|")))
 (list "format error messages render symbols in write mode"
       (catch-contract/contains?
        (lambda () (format (string->symbol "a b")))
        "format" "string?" "given: '|a b|"))
 (list "format renders keywords in display and write modes"
       (and (equal? (format "~a" (quote #:x)) "#:x")
            (equal? (format "~s" (quote #:x)) "#:x")
            (equal? (format "~a" (string->keyword "a b")) "#:a b")
            (equal? (format "~s" (string->keyword "a b")) "#:|a b|")
            (equal? (format "~s" (string->keyword "")) "#:")
            (equal? (format "~s" (string->keyword "a|b")) "#:a\\|b")
            (equal? (format "~s" (string->keyword ".")) "#:|.|")
            (equal? (format "~s" (string->keyword "1")) "#:1")
            (equal? (format "~s" (string->keyword "#x")) "#:|#x|")))
 (list "format error messages render keywords in write mode"
       (catch-contract/contains?
        (lambda () (format (string->keyword "a b")))
        "format" "string?" "given: '#:|a b|"))
 (list "format renders ordinary structs with write-mode fields"
       (let ([plain (format-plain "x" 'a)]
             [kw    (format-plain (quote #:k) "x")])
         (and (equal? (format "~a" plain) "#(struct format-plain x a)")
              (equal? (format "~s" plain) "#(struct format-plain \"x\" a)")
              (equal? (format "~s" kw) "#(struct format-plain #:k \"x\")")
              (equal? (format "~s" (format-writable)) "writable"))))
 (list "format passes custom-write mode argument"
       (let ([v (format-mode-writable)])
         (and (equal? (format "~a" v) "#f")
              (equal? (format "~s" v) "#t")
              (equal? (format "~v" v) "0")
              (equal? (format "~V" v) "0"))))
 (list "format error messages render ordinary struct fields in write mode"
       (catch-contract/contains?
        (lambda () (format (format-plain "x" 'a)))
        "format" "string?" "given: #(struct format-plain \"x\" a)"))
 (list "format renders treelists with write-mode elements"
       (let ([plain (treelist 1 "x" 'a)]
             [kw    (treelist (quote #:k) "x")])
         (and (equal? (format "~a" plain) "#<treelist: 1 x a>")
              (equal? (format "~s" plain) "#<treelist: 1 \"x\" a>")
              (equal? (format "~s" kw) "#<treelist: #:k \"x\">"))))
 (list "format error messages render treelist elements in write mode"
       (catch-contract/contains?
        (lambda () (format (treelist "x")))
        "format" "string?" "given: #<treelist: \"x\">"))
 (list "format renders characters in display and write modes"
       (and (equal? (format "~a" #\a) "a")
            (equal? (format "~s" #\a) "#\\a")
            (equal? (format "~a" #\space) " ")
            (equal? (format "~s" #\space) "#\\space")))
 (list "format error messages render characters in write mode"
       (catch-contract/contains?
        (lambda () (format #\a))
        "format" "string?" "given: #\\a"))
 (list "format renders module-path reflection values without traps"
       (let* ([mpi (module-path-index-join 'racket/base #f)]
              [resolved (module-path-index-resolve mpi)])
         (and (equal? (format "~a" mpi) "#<module-path-index>")
              (equal? (format "~s" resolved) "#<resolved-module-path>"))))
 (list "format renders date and environment values without traps"
       (let ([d (date 0 0 0 1 1 1970 4 0 #f 0)]
             [ds (seconds->date 0 #f)]
             [env (current-environment-variables)])
         (and (equal? (format "~a" d)
                      "#(struct:date 0 0 0 1 1 1970 4 0 #f 0)")
              (equal? (format "~a" ds)
                      "#(struct:date* 0 0 0 1 1 1970 4 0 #f 0 0 UTC)")
              (equal? (format "~s" ds)
                      "#(struct:date* 0 0 0 1 1 1970 4 0 #f 0 0 \"UTC\")")
              (equal? (format "~a" env) "#<environment-variables>")
              (equal? (format "~s" env) "#<environment-variables>"))))
 (list "format error messages render date and environment values"
       (and
        (catch-contract/contains?
         (lambda () (format (seconds->date 0 #f)))
         "format" "string?" "given: #(struct:date*" "UTC")
        (catch-contract/contains?
         (lambda () (format (current-environment-variables)))
         "format" "string?" "given: #<environment-variables>")))
 (list "format renders event values without traps"
       (let ([ch (make-channel)])
         (and (equal? (format "~a" always-evt) "#<always-evt>")
              (equal? (format "~s" never-evt) "#<never-evt>")
              (equal? (format "~a" ch) "#<channel>")
              (equal? (format "~s" (channel-put-evt ch 'x)) "#<channel-put-evt>")
              (equal? (format "~a" (handle-evt always-evt values)) "#<handle-evt>"))))
 (list "format renders port, namespace, reflection, and random values"
       (let ([ns-text (format "~a" (current-namespace))])
         (and (equal? (format "~a" (current-input-port)) "#<input-port>")
              (equal? (format "~s" (open-output-string)) "#<output-port>")
              (string-contains? ns-text "#<namespace")
              (equal? (format "~a" (#%variable-reference)) "#<variable-reference>")
              (equal? (format "~a" prop:procedure)
                      "#<struct-type-property:procedure>")
              (equal? (format "~a" prop:checked-procedure)
                      "#<struct-type-property:checked-procedure>")
              (equal? (format "~s" (make-pseudo-random-generator))
                      "#<pseudo-random-generator>"))))
 (list "format error messages render port, namespace, reflection, and random values"
       (and
        (catch-contract/contains?
         (lambda () (format (current-input-port)))
         "format" "string?" "given: #<input-port>")
        (catch-contract/contains?
         (lambda () (format (open-output-string)))
         "format" "string?" "given: #<output-port>")
        (catch-contract/contains?
         (lambda () (format (current-namespace)))
         "format" "string?" "given: #<namespace")
        (catch-contract/contains?
         (lambda () (format (#%variable-reference)))
         "format" "string?" "given: #<variable-reference>")
        (catch-contract/contains?
         (lambda () (format prop:procedure))
         "format" "string?" "given: #<struct-type-property:procedure>")
        (catch-contract/contains?
         (lambda () (format (make-pseudo-random-generator)))
         "format" "string?" "given: #<pseudo-random-generator>")))
 (list "format success still works"
       (equal? (format "~a/~s" "x" "y") "x/\"y\"")))
