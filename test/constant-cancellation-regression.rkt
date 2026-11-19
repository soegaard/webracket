#lang racket/base

;; Host-side checks for exact constant folding, including runtime type errors.
;; Run with: racket -S pkgs -l raco -- test test/constant-cancellation-regression.rkt

(require racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/string
         racket/system
         rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  current-simplify-profile-stats parse unexpand simplify-LFE
                  unparse-all unparse-LFE)
         (only-in "../pkgs/webracket-lib/compiler/expander.rkt" topexpand))

(define-runtime-path repo-root "..")
(define-runtime-path repro-path "repro-constant-cancellation.rkt")
(define repro (call-with-input-file repro-path read))

;; Each entry contains an expression and its expected value.
(define constants
  (list
   (list (second repro) 0)
   '((+ 0 0) 0)
   '((+ 3 -2 -1) 0)
   '((* -1 -1) 1)
   '((* 1 1) 1)
   '((bitwise-xor 7 7) 0)
   '((bitwise-ior 0 0) 0)
   '((bitwise-and -1 -1) -1)
   '((+) 0)
   '((*) 1)
   '((+ 2 3) 5)
   '((* 2 3) 6)
   '((bitwise-xor 2 4) 6)
   '((bitwise-ior 2 4) 6)
   '((bitwise-and 6 3) 2)))

(define partials
  (list
   '((let ([hits 0])
       (define result (+ 1 (begin (set! hits (add1 hits)) 7) -1))
       (list result hits))
     (7 1))
   '((let ([hits 0])
       (define result (* -1 (begin (set! hits (add1 hits)) 7) -1))
       (list result hits))
     (7 1))
   '((let ([hits 0])
       (define result (bitwise-xor 7 (begin (set! hits (add1 hits)) 3) 7))
       (list result hits))
     (3 1))
   '((let ([hits 0])
       (define result (bitwise-ior 0 (begin (set! hits (add1 hits)) 3) 0))
       (list result hits))
     (3 1))
   '((let ([hits 0])
       (define result (bitwise-and -1 (begin (set! hits (add1 hits)) 3) -1))
       (list result hits))
     (3 1))
   '((let ([events '()])
       (define (mark tag value)
         (set! events (cons tag events))
         value)
       (define result (+ 1 (mark 'left 4) -1 (mark 'right 5)))
       (list result (reverse events)))
     (9 (left right)))
   '((let ([events '()])
       (define (mark tag value)
         (set! events (cons tag events))
         value)
       (define result (* -1 (mark 'left 4) -1 (mark 'right 5)))
       (list result (reverse events)))
     (20 (left right)))))

;; Each failure contains its primitive, expression, and output before the error.
;; js-log exposes evaluation order even when the normal output port is buffered.
(define failures
  '((+ (+ 1 'bad -1) "")
    (* (* -1 'bad -1) "")
    (bitwise-xor (bitwise-xor 7 'bad 7) "")
    (bitwise-ior (bitwise-ior 0 'bad 0) "")
    (bitwise-and (bitwise-and -1 'bad -1) "")
    (bitwise-xor (bitwise-xor 7 3.5 7) "")
    (+ (+ 1 (begin (js-log "operand") 'bad) -1) "operand\n")))

;; native-eval : any/c -> any/c
;;   Evaluate an independent native control, with js-log mapped to displayln.
(define (native-eval expression)
  (parameterize ([current-namespace (make-base-namespace)])
    (namespace-set-variable-value! 'js-log displayln #t)
    (eval expression)))

;; write-program : path? any/c -> void?
;;   Write a plain WebRacket fixture under the local test directory.
(define (write-program path expression)
  (call-with-output-file path
    (lambda (out) (write expression out) (newline out))
    #:exists 'truncate/replace))

;; compile-and-run : path? boolean? path? -> (values exact-integer? string? string?)
;;   Compile with the requested simplify mode and capture the Node execution.
(define (compile-and-run source simplify? destination)
  (define transcript (open-output-string))
  (define compile-status
    (parameterize ([current-directory repo-root]
                   [current-output-port transcript]
                   [current-error-port transcript])
      (run-webracket-cli-command
       (parse-webracket-cli
        (list->vector
         (append (list "--no-stdlib" "--no-io-format-provider" "--no-split-runtime"
                       "--letrec-waddell" "--dest" (path->string destination))
                 (if simplify? '("--enable-simplify") '())
                 (list (path->string source))))))))
  (check-equal? compile-status 0 (get-output-string transcript))
  (define host (build-path destination
                           (path-replace-extension (file-name-from-path source) ".js")))
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-directory repo-root]
                   [current-output-port stdout]
                   [current-error-port stderr])
      (system*/exit-code (find-executable-path "node") host)))
  (values status (get-output-string stdout) (get-output-string stderr)))

(module+ test
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "constant-cancellation-~a" 'directory local-root))
  (printf "Constant cancellation artifacts: ~a\n" work)
  (define successes (append constants partials))
  (define success-source (build-path work "successes.rkt"))
  (write-program success-source
                 `(list ,@(for/list ([entry (in-list successes)])
                            `(equal? ,(first entry) ',(second entry)))))

  (for ([entry (in-list successes)])
    (test-case (format "native ~s" (first entry))
      (check-equal? (native-eval (first entry)) (second entry))))

  (for ([failure (in-list failures)] [index (in-naturals)])
    (test-case (format "native type error ~a" index)
      (define stdout (open-output-string))
      (parameterize ([current-output-port stdout])
        (check-exn exn:fail:contract? (lambda () (native-eval (second failure)))))
      (check-equal? (get-output-string stdout) (third failure)))
    (write-program (build-path work (format "type-error-~a.rkt" index)) (second failure)))

  (for ([simplify? (in-list '(#f #t))])
    (define mode (if simplify? "simplified" "unsimplified"))
    (define destination (build-path work mode))
    (printf "Checking constant cancellation: ~a\n" mode)
    (flush-output)
    (test-case (format "~a original repro" mode)
      (define-values (status stdout stderr) (compile-and-run repro-path simplify? destination))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) 0))
    (test-case (format "~a constants and partial folds" mode)
      (define-values (status stdout stderr)
        (compile-and-run success-source simplify? destination))
      (check-equal? status 0 stderr)
      (check-equal? (read (open-input-string stdout)) (make-list (length successes) #t)))
    (for ([failure (in-list failures)] [index (in-naturals)])
      (test-case (format "~a type error ~a" mode index)
        (define source (build-path work (format "type-error-~a.rkt" index)))
        (define-values (status stdout stderr) (compile-and-run source simplify? destination))
        (define diagnostic (string-append stdout stderr))
        (check-not-equal? status 0 diagnostic)
        (define marker (regexp-match-positions #rx"#\\(struct exn:fail:contract " stdout))
        (check-not-false marker diagnostic)
        (check-equal? (substring stdout 0 (caar marker)) (third failure))
        (check-true (string-contains? diagnostic (format "~a:" (first failure))) diagnostic))))

  (for ([entry (in-list constants)])
    (test-case (format "one fold and correct constant for ~s" (first entry))
      ;; Bitwise primitives use partial folding; + and * use full folding.
      ;; The former exercise empty-operand handling, the latter the short circuit.
      (define rule
        (case (car (first entry))
          [(+ *) 'primitive-constant-fold]
          [else  'bitwise-partial-fold]))
      (define stats (make-hasheq (list (cons 'rule-fires (make-hasheq))
                                     (cons 'rule-deltas (make-hasheq)))))
      (define simplified
        (parameterize ([current-simplify-profile-stats stats])
          (simplify-LFE (parse (unexpand (topexpand (datum->syntax #f (first entry))))))))
      (check-equal? (unparse-all (unparse-LFE simplified)) `(quote ,(second entry)))
      (check-equal? (hash->list (hash-ref stats 'rule-fires))
                    (list (cons rule 1))))))
