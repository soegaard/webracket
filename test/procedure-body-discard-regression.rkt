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

(define (let-prefix x)
  (let ([temporary (mpair? x)])
    (mpair? temporary)
    'let-done))

(define (letrec-prefix x)
  (letrec ([result (lambda () 'letrec-done)])
    (mpair? x)
    (result)))

(define (empty-bindings x)
  (let-values ()
    (pair? x)
    (values 'empty 'let)))

(define (binding-effects)
  (let ([first (record! 'first-init)] [second (record! 'second-init)])
    (pair? first)
    (pair? second)
    (values (record! 'left) (record! 'right))))

(define (recursive-effects x)
  (letrec ([first (record! 'recursive-first)] [second (record! 'recursive-second)])
    (pair? x)
    (values)))

(define (zero-initializer)
  (let-values ([(one) (values)])
    (pair? one)
    'unreachable))

(define (many-initializer)
  (let-values ([(one) (values #t #f)])
    (pair? one)
    'unreachable))

(define (wrong-binding-count x)
  (let-values ([(first second) (pair? x)])
    (pair? first)
    'unreachable))

(define (wrong-recursive-count x)
  (letrec-values ([(first second) (pair? x)])
    (pair? x)
    'unreachable))

(define (uninitialized-let-body)
  (letrec ([pending (let ([ready (not #f)])
                      (pair? pending)
                      'unreachable)])
    pending))

(define (uninitialized-letrec-body)
  (letrec ([pending (letrec ([finish (lambda () 'unreachable)])
                      (pair? pending)
                      (finish))])
    pending))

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

(set! events '())
(displayln
 (list (list 'local-prefixes (let-prefix x) (letrec-prefix x))
       (list 'empty-bindings (observe (lambda () (empty-bindings x))))
       (list 'binding-effects (observe binding-effects))
       (list 'recursive-effects (observe (lambda () (recursive-effects x))))
       (list 'zero-initializer (observe zero-initializer))
       (list 'many-initializer (observe many-initializer))
       (list 'wrong-binding-count (observe (lambda () (wrong-binding-count x))))
       (list 'wrong-recursive-count (observe (lambda () (wrong-recursive-count x))))
       (list 'events (reverse events))))

(define (report-initialization label thunk)
  (with-handlers ([exn:fail:contract?
                   (lambda (e)
                     (displayln (list label (if (exn:fail:contract:variable? e) 'variable 'contract)))
                     (displayln (exn-message e)))])
    (thunk)
    (displayln 'missed-initialization-error))
  (displayln 'end-diagnostic))

(report-initialization 'procedure-body uninitialized-prefix)
(report-initialization 'let-body uninitialized-let-body)
(report-initialization 'letrec-body uninitialized-letrec-body)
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

(define expected-bindings
  '((local-prefixes let-done letrec-done)
    (empty-bindings (returned empty let))
    (binding-effects (returned left right))
    (recursive-effects (returned))
    (zero-initializer arity)
    (many-initializer arity)
    (wrong-binding-count arity)
    (wrong-recursive-count arity)
    (events (first-init second-init left right recursive-first recursive-second))))

;; check-output : string? (listof symbol?) boolean? -> void?
;;   Check the returned values and each diagnostic from an eager recursive read.
(define (check-output stdout error-kinds wasm?)
  (define in (open-input-string stdout))
  (check-equal? (read in) expected)
  (check-equal? (read in) expected-clauses)
  (check-equal? (read in) expected-bindings)
  (match-define (list procedure-error let-error letrec-error trailing)
    (string-split (port->string in) "\nend-diagnostic\n" #:trim? #f))
  (for ([diagnostic (in-list (list procedure-error let-error letrec-error))]
        [expected-label '(procedure-body let-body letrec-body)])
    (define error-in (open-input-string diagnostic))
    (match-define (list label kind) (read error-in))
    (check-eq? label expected-label)
    (check-not-false (memq kind error-kinds))
    (check-regexp-match #rx"before initialization" (port->string error-in)))
  (check-equal? trailing (if wasm? "#<void>\n" "")))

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
            (check-equal? calls (if simplify? 1 10)))))))
  (lambda () (delete-directory/files work)))
