#lang racket

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require json rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define-runtime-path fixture "test-compiler-safety.rkt")
(define work (simplify-path (make-temporary-file "compiler-safety-~a" 'directory (build-path repo "local"))))
(define compiler (build-path repo "webracket.rkt"))
(define native (build-path work "native.rkt"))
(define bootstrap (build-path work "bootstrap.rkt"))
(define module-source (build-path work "module.rkt"))
(define operations '())
(define expected
  '((mutable-local #f) (mutable-formal #f) (assigned-after-reference #f) (captured-assignment #f)
    (untaken-assignment #f) (constant-local #t) (constant-formal #t)
    (shadowed-constant #t) (shadowed-mutable #t) (recursive-constant #t) (letrec-initialization (#t #t))
    (repeat-boolean-cas #f) (repeat-char-cas #f) (repeat-string-cas #f) (repeat-symbol-cas #f)
    (repeat-effects (#f #t)) (repeat-string-copy #t) (repeat-copy-error contract) (repeat-read #f)
    (fixnum-upper #f) (fixnum-lower #f) (fixnum-max #t) (fixnum-min #t)
    (fixnum-computed #f) (fixnum-computed-negative #f) (fixnum-huge #f) (fixnum-inexact #f) (fixnum-nonnumeric #f)
    (immutable-hash #t) (immutable-hasheq #t) (immutable-hasheqv #t) (immutable-hashalw #t)
    (immutable-empty-hash #t) (mutable-hash #f) (immutable-vector #t) (immutable-box #t)
    (immutable-string #t) (immutable-bytes #t) (immutable-number #f)
    (rest-cons contract) (rest-list-star contract) (rest-quoted contract) (rest-empty contract)
    (rest-unknown contract) (rest-proper (2 3)) (rest-proper-star (2 3)) (rest-proper-list (2 3))
    (rest-singleton ()) (rest-effects (contract (head tail)))
    (division divide-by-zero) (division-prefix divide-by-zero) (division-suffix divide-by-zero)
    (division-effects (divide-by-zero #t)) (division-valid 4) (division-rational 1/6) (unused-division ok)
    (boolean-one (arity 2 1)) (boolean-three (arity 2 3))
    (symbol-one-apply (arity 2 1)) (symbol-three-apply (arity 2 3))
    (boolean-valid #t) (symbol-valid #t) (char-valid #t) (string-valid #t)
    (lambda-missing (arity 1 0)) (lambda-extra (arity 1 2)) (lambda-two (arity 2 1))
    (bound-lambda (arity 1 0)) (lambda-valid 42) (lambda-zero 42) (lambda-rest (2 3))))

(copy-file fixture bootstrap)
(display-to-file (string-append "#lang racket\n" (file->string fixture)) native)
(display-to-file
 (string-append "#lang webracket/base\n(require (only-in webracket/primitives boolean=? symbol=? rest))\n"
                (file->string fixture))
 module-source)

;; invoke! : string? path? list? [#:failure (or/c string? #f)] -> string?
;;   Retain complete output and timing; a failure fragment defaults to #f.
(define (invoke! label executable args #:failure [failure #f])
  (define out (open-output-string))
  (define err (open-output-string))
  (define started (current-inexact-milliseconds))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err]
                   [current-environment-variables (environment-variables-copy (current-environment-variables))])
      (putenv "WEBRACKET_COMPILE_SERVER" "0")
      (apply system*/exit-code executable (map ~a args))))
  (define stdout (get-output-string out))
  (define stderr (get-output-string err))
  (display-to-file stdout (build-path work (string-append label ".stdout.log")))
  (display-to-file stderr (build-path work (string-append label ".stderr.log")))
  (set! operations (append operations (list (hasheq 'case label 'status status 'stdout stdout 'stderr stderr
                                                    'milliseconds (- (current-inexact-milliseconds) started)))))
  (cond
    [failure
     (check-not-equal? status 0)
     (check-true (string-contains? (string-append stdout stderr) failure))]
    [else
     (unless (zero? status) (error 'compiler-safety "~a: ~a~a" label stdout stderr))
     (check-equal? stderr "")])
  stdout)

;; check-output! : string? boolean? -> void?
;;   Check every actual value and arity diagnostic against independent expectations.
(define (check-output! actual native?)
  (define in (open-input-string actual))
  (define rows (read in))
  (define tail (port->string in))
  (check-equal? tail (if native? "\n" "\n#<void>\n"))
  (check-equal? (map first rows) (map first expected))
  (for ([row (in-list rows)] [wanted (in-list expected)])
    (define label (first row))
    (define value (second row))
    (define normalized
      (match value
        [(list 'arity (? list? codes))
         (define message (list->string (map integer->char codes)))
         (printf "~a exception: ~s\n" label message)
         (define expected-match (regexp-match #rx"expected: ([0-9]+)" message))
         (define given-match (regexp-match #rx"given: ([0-9]+)" message))
         (check-not-false expected-match (~a label))
         (check-not-false given-match (~a label))
         (list 'arity (string->number (second expected-match)) (string->number (second given-match)))]
        [_ value]))
    ;; Racket's host fixnums need not use the target's signed 30-bit range.
    (define wanted-value
      (if (and native? (memq label '(fixnum-upper fixnum-lower fixnum-computed fixnum-computed-negative)))
          (fixnum? (if (memq label '(fixnum-lower fixnum-computed-negative)) -536870913 536870912))
          (second wanted)))
    (check-equal? normalized wanted-value (~a label))))

(test-case "native semantics, including actual arity messages"
  (check-output! (invoke! "native" (find-system-path 'exec-file) (list "-y" native)) #t))

(for* ([runtime '("--split-runtime" "--no-split-runtime")]
       [simplify? '(#f #t)]
       [source (in-list (list bootstrap module-source))])
  (define label (format "~a-simplify-~a-~a" (substring runtime 2) simplify? (file-name-from-path source)))
  (test-case label
    (define dest (build-path work label))
    (invoke! (string-append label "-compile") (find-system-path 'exec-file)
             (append (list "-y" compiler "--node" "--no-stdlib" "--no-io-format-provider" runtime
                           "--dest" dest)
                     (if simplify? '("--enable-simplify") '())
                     (list source)))
    (define actual (invoke! label (find-executable-path "node")
                            (list (build-path dest (path-replace-extension (file-name-from-path source) ".js")))))
    (printf "~a actual output: ~s\n" label actual)
    (check-output! actual #f)))

;; Fixed-arity primitive lowering rejects these direct calls. Simplification
;; must preserve that diagnostic instead of silently turning the call into #t.
(for ([arguments '((a) (a a a))])
  (define expression `(symbol=? ,@(map (lambda (x) `(quote ,x)) arguments)))
  (define source (build-path work (format "symbol-arity-~a.rkt" (length arguments))))
  (display-to-file (format "~s\n" expression) source)
  (test-case (format "native symbol=? arity ~a" (length arguments))
    (check-exn exn:fail:contract:arity? (lambda () (apply symbol=? arguments))))
  (for* ([runtime '("--split-runtime" "--no-split-runtime")]
         [simplify? '(#f #t)])
    (define label (format "symbol-arity-~a-~a-simplify-~a" (length arguments) (substring runtime 2) simplify?))
    (test-case label
      (invoke! label (find-system-path 'exec-file)
               (append (list "-y" compiler "--node" "--no-stdlib" "--no-io-format-provider" runtime
                             "--dest" (build-path work label))
                       (if simplify? '("--enable-simplify") '())
                       (list source))
               #:failure (if (= (length arguments) 1) "too few arguments: symbol=?" "too many arguments")))))

(call-with-output-file (build-path work "results.json")
  (lambda (out) (write-json (hasheq 'operations operations 'cases (length expected) 'browsers '()) out) (newline out)))
(printf "RESULTS ~a\n" (build-path work "results.json"))
