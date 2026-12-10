#lang racket

;; Run through tools/verify-separate.py tests with an explicit --racket.
(require rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define work (make-temporary-file "procedure-body-discard-~a" 'directory (build-path repo "local")))
(define racket (find-system-path 'exec-file))
(define node (find-executable-path "node"))

(define program
  #<<PROGRAM
(define (body-prefix x)
  (mpair? x)
  'done)

(define (body-begin x)
  (begin (mpair? x) 'done))

(define (branch-prefix x)
  (if x (begin (mpair? x) 'done) 'other))

(define single-clause
  (case-lambda [(x) (mpair? x) 'done]))

(define multiple-clauses
  (case-lambda
    [(x) (mpair? x) 'one]
    [(x y) (mpair? y) 'two]))

(define (returned-predicate x) (mpair? x))

(define events '())
(define (record! event)
  (set! events (cons event events))
  event)

(define (body-effects)
  (pair? (record! 'operand))
  (values (record! 'discarded) 'ignored)
  (values (record! 'left) (record! 'right)))

(define (zero-result x)
  (pair? x)
  (values))

(define (zero-operand)
  (pair? (values))
  'unreachable)

(define (many-operands)
  (pair? (values 1 2))
  'unreachable)

(define (wrong-arity)
  (pair? 1 2)
  'unreachable)

(define (invoke thunk) (thunk))
(define (uninitialized-prefix)
  (letrec ([x (invoke (lambda () (pair? x) 'unreachable))])
    x))

(define (shadowed pair? x)
  (pair? x)
  'done)

(define (observe thunk)
  (with-handlers ([exn:fail:contract:arity? (lambda (_) 'arity)])
    (call-with-values thunk (lambda results (cons 'returned results)))))

;; Use runtime dispatch for the overlapping clauses in the native control.
(define (apply-clause procedure arguments) (apply procedure arguments))

(define rest-first
  (case-lambda
    [(x . rest)
     (pair? (record! 'rest-first))
     (values 'rest x rest)]
    [(x) (record! 'unselected-fixed) 'wrong]))

(define fixed-first
  (case-lambda
    [(x) (record! 'fixed-first) (values x 'fixed)]
    [(x . rest) (record! 'rest-fallback) (values)]))

(define clause-errors
  (case-lambda
    [(x) (pair? (values)) 'unreachable]
    [(x y) (pair? (values x y)) 'unreachable]))

(define (make-captured)
  (let ([value 'before])
    (define dispatch
      (case-lambda
        [() value]
        [(value) (list 'local value)]
        [(ignored next) (set! value next) value]))
    (set! value 'after)
    dispatch))

(define x (mcons 'a 'b))
(displayln
 (list (body-prefix x) (body-begin x) (branch-prefix x) (single-clause x)
       (returned-predicate x) (returned-predicate 'other)
       (observe body-effects) (reverse events)
       (observe (lambda () (zero-result x)))
       (observe zero-operand) (observe many-operands) (observe wrong-arity)
       (shadowed record! 'shadowed) (car events)))

(set! events '())
(define captured (make-captured))
(displayln
 (list (list 'unused-prefixes (multiple-clauses x) (multiple-clauses x x))
       (list 'rest-first (observe (lambda () (apply-clause rest-first '(a)))))
       (list 'fixed-first (observe (lambda () (apply-clause fixed-first '(a)))))
       (list 'rest-fallback (observe (lambda () (apply-clause fixed-first '(a b)))))
       (list 'unmatched (observe (lambda () (apply-clause rest-first '()))))
       (list 'empty (observe (lambda () (apply-clause (case-lambda) '()))))
       (list 'zero-operand (observe (lambda () (clause-errors 'a))))
       (list 'many-operands (observe (lambda () (clause-errors 'a 'b))))
       (list 'captured (captured) (captured 'argument) (captured 'ignored 'later) (captured))
       (list 'events (reverse events))))

(with-handlers ([exn:fail:contract?
                 (lambda (e)
                   (displayln (if (exn:fail:contract:variable? e) 'variable 'contract))
                   (displayln (exn-message e)))])
  (uninitialized-prefix)
  (displayln 'missed-initialization-error))
PROGRAM
  )

(define expected
  '(done done done done #t #f (returned left right) (operand discarded left right)
         (returned) arity arity arity done shadowed))

(define expected-clauses
  '((unused-prefixes one two)
    (rest-first (returned rest a ()))
    (fixed-first (returned a fixed))
    (rest-fallback (returned))
    (unmatched arity)
    (empty arity)
    (zero-operand arity)
    (many-operands arity)
    (captured after (local argument) later later)
    (events (rest-first fixed-first rest-fallback))))

;; check-output : string? (listof symbol?) boolean? -> void?
;;   Check the returned values and the diagnostic from the eager recursive read.
(define (check-output stdout error-kinds wasm?)
  (define in (open-input-string stdout))
  (check-equal? (read in) expected)
  (check-equal? (read in) expected-clauses)
  (check-not-false (memq (read in) error-kinds))
  (define diagnostic (port->string in))
  (check-regexp-match #rx"before initialization" diagnostic)
  (check-equal? (string-suffix? diagnostic "#<void>\n") wasm?))

;; invoke! : path? list? -> string?
;;   Capture the actual command output and include diagnostics on failure.
(define (invoke! executable args)
  (define out (open-output-string))
  (define err (open-output-string))
  (define status
    (parameterize ([current-directory repo] [current-output-port out] [current-error-port err])
      (apply system*/exit-code executable args)))
  (unless (zero? status)
    (error 'procedure-body-discard "~a exited ~a\n~a~a"
           executable status (get-output-string out) (get-output-string err)))
  (check-equal? (get-output-string err) "")
  (get-output-string out))

(dynamic-wind
  void
  (lambda ()
    (define native (build-path work "native.rkt"))
    (display-to-file (string-append "#lang racket/base\n" program) native)
    (test-case "native procedure body results"
      (define stdout (invoke! racket (list native)))
      (printf "native actual output ~s\n" stdout)
      (check-output stdout '(variable) #f))
    (for ([module? '(#f #t)])
      (define source (build-path work (if module? "module.rkt" "bootstrap.rkt")))
      (display-to-file (if module? (string-append "#lang webracket/base\n" program) program) source)
      (for* ([runtime '("--no-split-runtime" "--split-runtime")] [simplify? '(#f #t)])
        (define inspect-wasm? (and (not module?) (equal? runtime "--split-runtime")))
        (define label (format "~a-~a-simplify-~a" (if module? "module" "bootstrap")
                              (substring runtime 2) simplify?))
        (test-case label
          (define dest (build-path work label))
          (define wat (build-path dest "probe.wat"))
          (invoke! racket
                   (append (list "-y" (build-path repo "webracket.rkt") "--node" "--no-stdlib"
                                 "--no-io-format-provider" runtime "--dest" dest)
                           (if simplify? '("--enable-simplify") '())
                           (if inspect-wasm? (list "--wat-file" wat) '())
                           (list source)))
          (define stdout (invoke! node (list (build-path dest (if module? "module.js" "bootstrap.js")))))
          (printf "~a actual output ~s\n" label stdout)
          ;; Accept the base contract exception from ordinary module builds.
          (check-output stdout (if module? '(variable contract) '(variable)) #t)
          (when inspect-wasm?
            ;; The module-free split program isolates the fixture's calls into $mpair?.
            (define calls
              (length (regexp-match* #rx"\\((call|return_call) \\$mpair\\?([ )])" (file->string wat))))
            (printf "~a Wasm mpair? calls ~a\n" label calls)
            (check-equal? calls (if simplify? 1 7)))))))
  (lambda () (delete-directory/files work)))
