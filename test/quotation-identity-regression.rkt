#lang racket/base

;; Run with: racket -S pkgs -l raco -- test test/quotation-identity-regression.rkt

(require racket/file
         racket/list
         racket/path
         racket/port
         racket/runtime-path
         racket/system
         nanopass
         rackunit
         "../pkgs/webracket-lib/compiler/cli-lib.rkt"
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt"
                  LFE convert-quotations datum var:list unparse-all unparse-LFE))

(define-runtime-path repo-root "..")
(define-runtime-path repro-path "repro-quotation-identity.rkt")
(define-runtime-path literals-path "test-literals.rkt")

(define literals
  (list (list 'list '(x y))
        (list 'dotted-pair '(x . y))
        (list 'vector '#(x y))
        (list 'box '#&x)
        (list 'hash '#hash((x . 1)))
        (list 'hasheq '#hasheq((x . 1)))
        (list 'hasheqv '#hasheqv((x . 1)))
        (list 'hashalw '#hashalw((x . 1)))
        (list 'nested '#((x . y) #&(1 2) #hasheq((x . #(3 4)))))
        (list 'prefab '#s(point 1 2))
        (list 'prefab-empty '#s(prefab-empty))
        (list 'prefab-nested '#s(prefab-nested #s(point 1 2) #(#s(point 3 4))))
        (list 'prefab-inherited '#s((prefab-child prefab-parent 2) 10 20 30))
        (list 'regexp #rx"x")
        (list 'pregexp #px"x+")
        (list 'byte-regexp #rx#"x")
        (list 'byte-pregexp #px#"x+")
        (list 'keyword '#:x)))

;; Each case is a label and an expression that must return true.
(define cases
  (append
   (append*
    (for/list ([entry (in-list literals)])
      (define label (first entry))
      (define value (second entry))
      (list
       (list (format "~a repeated calls" label)
             `(let ()
                (define (get) ',value)
                (eq? (get) (get))))
       (list (format "~a contents" label)
             `(let ()
                (define (get) ',value)
                ,(if (or (regexp? value) (byte-regexp? value))
                     `(equal? (object-name (get)) ',(object-name value))
                     `(equal? (get) ',value))))
       (list (format "~a separately created closures" label)
             `(let ()
                (define (make-getter n)
                  (lambda () (if (> n 0) ',value #f)))
                (define first-getter (make-getter 1))
                (define second-getter (make-getter 2))
                (eq? (first-getter) (second-getter)))))))
   (list
    (list "nested list identity"
          '(let ()
             (define (get) '#((x y) #&(1 2)))
             (eq? (vector-ref (get) 0) (vector-ref (get) 0))))
    (list "nested box contents identity"
          '(let ()
             (define (get) '#((x y) #&(1 2)))
             (eq? (unbox (vector-ref (get) 1)) (unbox (vector-ref (get) 1)))))
    (list "immutable nested containers"
          '(let ()
             (define (get) '#(#&x #hasheq((x . #(1 2)))))
             (and (immutable? (get))
                  (immutable? (vector-ref (get) 0))
                  (immutable? (vector-ref (get) 1))
                  (immutable? (hash-ref (vector-ref (get) 1) 'x)))))
    (list "hash comparison modes"
          '(and (hash-equal? '#hash((x . 1)))
                (hash-eq? '#hasheq((x . 1)))
                (hash-eqv? '#hasheqv((x . 1)))
                (hash-equal-always? '#hashalw((x . 1)))))
    (list "hash contents"
          '(and (= (hash-ref '#hash((x . 1)) 'x) 1)
                (= (hash-ref '#hasheq((x . 2)) 'x) 2)
                (= (hash-ref '#hasheqv((x . 3)) 'x) 3)
                (= (hash-ref '#hashalw((x . 4)) 'x) 4)))
    (list "fresh runtime lists"
          '(let () (define (get) (list 'x 'y)) (not (eq? (get) (get)))))
    (list "fresh runtime pairs"
          '(let () (define (get) (cons 'x 'y)) (not (eq? (get) (get)))))
    (list "fresh runtime vectors"
          '(let () (define (get) (vector 'x 'y)) (not (eq? (get) (get)))))
    (list "fresh runtime immutable vectors"
          '(let () (define (get) (vector-immutable 'x 'y)) (not (eq? (get) (get)))))
    (list "fresh runtime boxes"
          '(let () (define (get) (box 'x)) (not (eq? (get) (get)))))
    (list "fresh runtime immutable boxes"
          '(let () (define (get) (box-immutable 'x)) (not (eq? (get) (get)))))
    (list "fresh runtime hashes"
          '(let () (define (get) (make-hasheq)) (not (eq? (get) (get)))))
    (list "fresh runtime immutable hashes"
          '(let () (define (get) (hash 'x 1)) (not (eq? (get) (get)))))
    (list "fresh runtime immutable identity hashes"
          '(let () (define (get) (hasheq 'x 1)) (not (eq? (get) (get)))))
    (list "ordinary mutation remains local"
          '(let ()
             (define (get) (vector 1 2))
             (define a (get))
             (define b (get))
             (vector-set! a 0 9)
             (= (vector-ref b 0) 1)))
    (list "unused provider-dependent literals do not run constructors"
          '(let ()
             (define (get) '#(#rx"x" #&(#px"y")))
             (procedure? get)))
    (list "regexp literals retain the provider's matching representation"
          '(let ()
             (define (get) '#(#rx"x" #&#px"y+" #hasheq((rx . #rx#"z"))))
             (and (eq? (get) (get))
                  (regexp-match? (vector-ref (get) 0) "ax")
                  (regexp-match? (unbox (vector-ref (get) 1)) "ayy")
                  (regexp-match? (hash-ref (vector-ref (get) 2) 'rx) #"az")))))))

;; Keep this separate so its list is the first lifted literal in the program.
(define collision-program
  '(begin
     (define _quote0 90)
     (define _quote0.1 91)
     (define (get) '(x))
     (list (= _quote0 90)
           (= _quote0.1 91)
           (eq? (get) (get))
           (let ([_quote0 92]) (and (= _quote0 92) (equal? (get) '(x)))))))

;; native-eval : any/c -> any/c
;;   Evaluate an expression in an independent native Racket namespace.
(define (native-eval expression)
  (parameterize ([current-namespace (make-base-namespace)])
    (eval expression)))

;; write-program : path? any/c -> void?
;;   Write one plain WebRacket fixture under local/.
(define (write-program path expression)
  (call-with-output-file path
    (lambda (out) (write expression out) (newline out))
    #:exists 'truncate/replace))

;; compile-and-run : path? boolean? path? -> string?
;;   Compile a fixture and return its successful Node output.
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
  (check-equal? status 0 (string-append (get-output-string stdout) (get-output-string stderr)))
  (get-output-string stdout))

;; lower-literals : (listof any/c) -> list?
;;   Lower literal objects directly, preserving sharing already present in the IR.
(define (lower-literals values)
  (define s #'literal-test)
  (define expressions
    (for/list ([v (in-list values)])
      (with-output-language (LFE Expr) `(quote ,s ,(datum s v)))))
  (define input
    (with-output-language (LFE Expr) `(app ,s ,(var:list) ,expressions ...)))
  (unparse-all (unparse-LFE (convert-quotations input))))

;; evaluate-lowered : list? -> list?
;;   Execute generated literal initializers and return the constructed objects.
(define (evaluate-lowered converted)
  (native-eval `(begin ,@(cdr converted))))

(module+ test
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define work (make-temporary-file "quotation-identity-~a" 'directory local-root))
  (printf "Quotation identity artifacts: ~a\n" work)
  (define cases-source (build-path work "cases.rkt"))
  (define collision-source (build-path work "collisions.rkt"))
  (write-program cases-source `(list ,@(map second cases)))
  (write-program collision-source collision-program)

  (test-case "native original repro"
    (define stdout (open-output-string))
    (parameterize ([current-namespace (make-base-namespace)] [current-output-port stdout])
      (load repro-path))
    (check-equal? (get-output-string stdout) "found\n"))
  (for ([entry (in-list cases)])
    (test-case (format "native ~a" (first entry))
      (check-true (native-eval (second entry)))))
  (test-case "native generated-name collision control"
    (check-equal? (native-eval collision-program) '(#t #t #t #t)))

  (test-case "repeated IR literal references share one initializer"
    (define literal (vector-immutable 'x))
    (define result (evaluate-lowered (lower-literals (list literal literal))))
    (check-eq? (first result) (second result)))
  (test-case "equal but distinct IR literals keep their identities"
    (define a (vector-immutable 'x))
    (define b (vector-immutable 'x))
    (check-not-eq? a b)
    (define result (evaluate-lowered (lower-literals (list a b))))
    (check-equal? (first result) (second result))
    (check-not-eq? (first result) (second result)))
  (test-case "nested shared objects initialize before their users"
    (define shared (box-immutable '(x y)))
    (define outer (vector-immutable shared shared))
    (define result (evaluate-lowered (lower-literals (list outer shared))))
    (check-eq? (vector-ref (first result) 0) (vector-ref (first result) 1))
    (check-eq? (vector-ref (first result) 0) (second result))
    (check-equal? (unbox (second result)) '(x y)))
  (test-case "prefab references preserve sharing without merging distinct values"
    (define shared (box-immutable '(x y)))
    (define a (make-prefab-struct 'prefab-shared shared shared))
    (define b (make-prefab-struct 'prefab-shared shared shared))
    (check-not-eq? a b)
    (define result (evaluate-lowered (lower-literals (list a a b shared))))
    (check-eq? (first result) (second result))
    (check-equal? (first result) (third result))
    (check-not-eq? (first result) (third result))
    (for ([p (in-list (take result 3))])
      (check-eq? (vector-ref (struct->vector p) 1) (fourth result))
      (check-eq? (vector-ref (struct->vector p) 2) (fourth result))))
  ;; Racket's source reader rejects mutable prefab syntax, including automatic
  ;; fields. Exercise these objects directly at the quotation-pass boundary.
  (test-case "prefab lowering retains mutable, automatic and inherited fields"
    (define-values (parent make-parent parent? parent-ref parent-set!)
      (make-struct-type 'prefab-lowering-parent #f 1 1 'parent-default '() 'prefab #f '(0)))
    (define-values (child make-child child? child-ref child-set!)
      (make-struct-type 'prefab-lowering-child parent 1 1 'child-default '() 'prefab #f '(0)))
    (define inherited (make-child 10 20))
    (parent-set! inherited 1 'parent-value)
    (child-set! inherited 1 'child-value)
    (define originals
      (list (make-prefab-struct '(prefab-lowering-cell #(1)) 10 20)
            (make-prefab-struct '(prefab-lowering-auto (1 default)) 42 'supplied)
            (make-prefab-struct '(prefab-lowering-compound (1 #(a b))) 42 '#(c d))
            inherited))
    (define result (evaluate-lowered (lower-literals originals)))
    (for ([original (in-list originals)] [lowered (in-list result)])
      (check-equal? (prefab-struct-key lowered) (prefab-struct-key original))
      (check-equal? (struct->vector lowered) (struct->vector original))
      (define-values (st skipped?) (struct-info original))
      (check-true ((struct-type-make-predicate st) lowered)))
    (define-values (cell make-cell cell? cell-ref cell-set!)
      (make-struct-type 'prefab-lowering-cell #f 2 0 #f '() 'prefab #f '(0)))
    (cell-set! (first result) 1 99)
    (check-equal? (cell-ref (first result) 1) 99)
    (parent-set! (fourth result) 1 'parent-changed)
    (child-set! (fourth result) 1 'child-changed)
    (check-equal? (parent-ref (fourth result) 1) 'parent-changed)
    (check-equal? (child-ref (fourth result) 1) 'child-changed))
  (for ([literal (in-list (list #rx"x" #px"x+" #rx#"x" #px#"x+"))])
    (test-case (format "regexp identity and representation: ~s" literal)
      (define result (evaluate-lowered (lower-literals (list literal literal))))
      (check-eq? (first result) (second result))
      (check-equal? (first result) literal)))
  (test-case "provider-dependent objects initialize once after their constructor"
    (define rx #rx"x")
    (define prefab (make-prefab-struct (list 'prefab-regexp-key (list 1 rx)) rx))
    (define literal (vector-immutable (cons rx (box-immutable rx)) (hasheq 'rx rx) prefab))
    (define converted (lower-literals (list literal rx)))
    (define calls 0)
    (parameterize ([current-namespace (make-base-namespace)])
      (namespace-set-variable-value! 'regexp #f #t)
      (eval `(begin ,@(drop-right (cdr converted) 1)))
      (namespace-set-variable-value! 'regexp
                                     (lambda (pattern)
                                       (set! calls (add1 calls))
                                       (regexp pattern))
                                     #t)
      (define first-result (eval (last converted)))
      (define second-result (eval (last converted)))
      (define outer (first first-result))
      (check-eq? outer (first second-result))
      (check-eq? (car (vector-ref outer 0)) (second first-result))
      (check-eq? (unbox (cdr (vector-ref outer 0))) (second first-result))
      (check-eq? (hash-ref (vector-ref outer 1) 'rx) (second first-result))
      (check-eq? (vector-ref (struct->vector (vector-ref outer 2)) 1) (second first-result))
      (check-equal? (prefab-struct-key (vector-ref outer 2)) (prefab-struct-key prefab))
      (check-equal? calls 1)))
  (test-case "hoisting happens before a function body"
    (define converted
      (convert-quotations
       (with-output-language (LFE Expr)
         `(λ ,#'literal-test (formals ()) (quote ,#'literal-test ,(datum #'literal-test '(x)))))))
    (define output (unparse-all (unparse-LFE converted)))
    (define function (last output))
    (define binding (car (second (second output))))
    (check-equal? function `(λ () ,binding))
    (check-false (symbol-interned? binding)))

  (for ([simplify? (in-list '(#f #t))])
    (define mode (if simplify? "simplified" "unsimplified"))
    (define destination (build-path work mode))
    (printf "Checking quotation identity: ~a\n" mode)
    (flush-output)
    (test-case (format "~a original repro" mode)
      (define stdout (compile-and-run repro-path simplify? destination))
      (check-equal? (read (open-input-string stdout)) 'found))
    (define results
      (call-with-input-string (compile-and-run cases-source simplify? destination) read))
    (check-equal? (length results) (length cases))
    (for ([entry (in-list cases)] [result (in-list results)])
      (test-case (format "~a ~a" mode (first entry))
        (check-true result)))
    (test-case (format "~a generated-name collision control" mode)
      (define stdout (compile-and-run collision-source simplify? destination))
      (check-equal? (read (open-input-string stdout)) '(#t #t #t #t))))

  (test-case "existing literal smoke program"
    (define stdout (compile-and-run literals-path #f (build-path work "existing-literals")))
    (check-regexp-match #rx"Literals.*unsafe-undefined" stdout)))
