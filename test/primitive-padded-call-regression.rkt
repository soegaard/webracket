#lang racket

(require rackunit racket/runtime-path
         "support/primitive-padded-call-catalog.rkt"
         (only-in "primitive-dispatch-regression.rkt" check-program!))

(define-runtime-path local-root "../local")

;; sample-operands : symbol? natural? symbol? -> list?
;;   Use fresh in-memory operands, preserve parameter settings, and avoid external I/O.
(define (sample-operands name width proc)
  (define operands
    (case name
      [(read-byte read-char read read-line read-bytes-line peek-byte peek-char
        read-byte-or-special read-char-or-special peek-byte-or-special peek-char-or-special
        byte-ready? char-ready? port-progress-evt) '((current-input-port))]
      [(read-syntax) '('probe (current-input-port))]
      [(unsafe-flrandom flrandom) '((current-pseudo-random-generator))]
      [(unsafe-vector-copy vector-copy vector->values) '((vector 10 20) 0 1)]
      [(make-vector make-bytes make-flvector make-string) '(2)]
      [(substring string-grapheme-span string-utf-8-length) '("λx" 0 1)]
      [(get-output-bytes) '((open-output-bytes) #f 0 #f)]
      [(read-bytes! read-bytes-avail! read-bytes-avail!*) '((make-bytes 2) (current-input-port) 0 2)]
      [(read-string!) '((make-string 2) (current-input-port) 0 2)]
      [(write-string) '("λx" (current-output-port) 0 1)]
      [(write-bytes write-bytes-avail-evt write-bytes-avail/enable-break)
       '(#"ab" (current-output-port) 0 1)]
      [(hash-ref hash-ref-key) '((hasheq 'key 7) 'key #f)]
      [(hash-iterate-key hash-iterate-value hash-iterate-pair hash-iterate-key+value)
       '((hasheq 'key 7) 0 #f)]
      [(make-struct-type) '('pad-test #f 1 0 #f '() #f #f '() #f 'new-pad-test)]
      [(make-struct-type-property unsafe-make-struct-type-property/guard-calls-no-arguments)
       '('pad-property #f '() #f #f #f 'webracket)]
      [(call-with-immediate-continuation-mark) '('key (lambda (v) v) #f)]
      [(bytes-copy!) '((make-bytes 2) 0 #"xy" 0 1)]
      [(string-copy!) '((make-string 2) 0 "xy" 0 1)]
      [(vector-copy!) '((make-vector 2) 0 (vector 1 2) 0 1)]
      [(raise-read-error raise-read-eof-error) '("probe" #f #f #f #f #f '())]
      [else (if (and (= width 1)
                     (regexp-match? #rx"^(current-|print-|error-|read-|load-on-demand|use-user-specific)" (symbol->string name)))
                (list (list proc))
                '())]))
  (take (append operands (make-list width #f)) width))

(define guest-support
  '((define positions '())
    (define checked 0)
    (define (slot args i)
      (set! positions (cons i positions))
      (list-ref args i))
    (define (number-slots args i)
      (if (= i (length args)) '() (cons (slot args i) (number-slots args (+ i 1)))))
    (define (invoke name proc direct supplied first-class?)
      (parameterize ([current-input-port (open-input-bytes #"")])
        (parameterize ([current-output-port (open-output-bytes)])
          (let ([args (supplied)])
            (set! positions '())
            (define observed
              (catch exn:fail?
                     (lambda (e)
                       (cond [(exn:fail:contract:arity? e) 'arity]
                             [(exn:fail:contract? e) 'contract]
                             [(exn:fail:unsupported? e) 'unsupported]
                             [else 'failure]))
                     (lambda ()
                       (call-with-values
                        (lambda () (if first-class? (apply proc (number-slots args 0)) (direct args)))
                        (lambda results
                          (when (and (pair? results) (path? (car results)))
                            (case name
                              [(make-temporary-file make-temporary-file*) (delete-file (car results))]
                              [(make-temporary-directory make-temporary-directory*) (delete-directory (car results))]))
                          (length results))))))
            (list observed (reverse positions))))))
    (define (exercise name core-proc imported-proc direct samples minimum maximum runtime-error?)
      (define (indices n) (if (= n 0) '() (append (indices (- n 1)) (list (- n 1)))))
      (define legal-counts (map car (filter (lambda (s) (<= minimum (car s) maximum)) samples)))
      (unless (equal? (procedure-arity core-proc) legal-counts)
        (displayln (list 'unexpected-arity name (procedure-arity core-proc) legal-counts)))
      (for-each
       (lambda (sample)
         (define n (car sample))
         (define legal? (<= minimum n maximum))
         (define core-result (invoke name core-proc direct (cdr sample) #t))
         ;; A module can expose a reader, keyword procedure, or library provider
         ;; under the same name. Compare the direct call to that actual import.
         (define imported-result
           (if (eq? core-proc imported-proc) core-result (invoke name imported-proc direct (cdr sample) #t)))
         (define normal (if (or legal? runtime-error?) (invoke name imported-proc direct (cdr sample) #f) imported-result))
         (unless (and (equal? normal imported-result)
                      (equal? (cadr normal) (indices n)) (equal? (cadr core-result) (indices n))
                      (if legal? (not (eq? (car core-result) 'arity)) (eq? (car core-result) 'arity)))
           (displayln (list 'unexpected name n normal imported-result core-result)))
         (set! checked (+ 1 checked)))
       samples))))

;; behavior-probe : boolean? -> datum?
;;   Observe real values, mutation, and exceptions across the independently recorded Wasm types.
(define (behavior-probe module?)
  (define (binding name) (if module? (string->symbol (format "core:~a" name)) name))
  `(let ([in (open-input-bytes #"ABC")] [out (open-output-bytes)]
         [buffer (make-bytes 3 95)] [target (vector 0 0 0)])
     (define input
       (parameterize ([current-input-port in])
         (list (byte-ready?) (peek-byte in 1) (char->integer (peek-char-or-special))
               (peek-byte-or-special) (read-byte-or-special))))
     (define event (write-bytes-avail-evt #"XY" out 1 2))
     (define before (bytes-length (get-output-bytes out)))
     (define selected (sync event))
     (define written (write-string "λ" out))
     (define copied (peek-bytes! buffer 0 in 1 3))
     (vector-copy! target 1 (vector 7 8) 0 2)
     (define prop (,(binding 'correlated-property) (,(binding 'datum->correlated) 'x) 'tag 17))
     (displayln
      (list 'behavior input before selected written (bytes->list (get-output-bytes out #t 1 #f))
            (bytes-length (get-output-bytes out)) copied (bytes->list buffer)
            (vector->list (,(binding 'vector-copy) target 1)) (vector->list target)
            (string->number "ff" 16) (bytes-length (make-bytes 4))
            (substring "abcd" 1 3) (,(binding 'correlated-property) prop 'tag)
            (,(binding 'correlated-property) (,(binding 'correlated-property) prop 'tag #f) 'tag)
            (vector-ref (make-vector 1) 0) (vector-ref (make-vector 1 #f) 0)
            (,(binding 'find-executable-path) "absent-pad-test-program")
            (hash-ref (hash-update (hash 'a 1) 'a add1) 'a)
            (continuation-mark-set-first #f 'absent-pad-test-mark 'fallback)
            (catch exn:fail:contract? (lambda (_) 'contract)
                   (lambda () (hash-iterate-value (hash) 999)))
            (hash-iterate-value (hash) 999 #f)
            (call-with-values (lambda () (make-struct-type 'sample #f 0 0))
              (lambda (desc new pred? get set) (pred? (new))))
            (call-with-values (lambda () (make-struct-type-property 'pad))
              (lambda (property pred? ref) (struct-type-property? property)))
            (catch exn:fail:read? (lambda (_) 'read-error)
                   (lambda () (,(binding 'raise-read-error) "bad" #f #f #f #f #f)))))))

(define expected-behavior
  '(behavior (#t 66 65 65 65) 0 1 1 (206 187) 0 2 (95 66 67)
             (7 8) (0 7 8) 255 4 "bc" 17 #f 0 #f #f 2 fallback contract #f #t #t read-error))

;; probe : symbol? list? symbol? boolean? -> datum?
;;   Emit the direct call sites, an opaque first-class call, and observable arguments.
(define (probe name counts error-mode module?)
  (define proc (if module? (string->symbol (format "core:~a" name)) name))
  (define width (last counts))
  (define boundaries (filter exact-nonnegative-integer? (list (sub1 (first counts)) (add1 width))))
  (define samples (append counts boundaries))
  (define legal-args (sample-operands name width proc))
  `(exercise ',name ,(if module? `(hash-ref core-table ',name) proc) ,proc
             (lambda (args)
               (case (length args)
                 ,@(for/list ([n (if (eq? error-mode 'runtime) samples counts)])
                     `[(,n) (,proc ,@(for/list ([i (in-range n)]) `(slot args ,i)))])))
             (list ,@(for/list ([n samples])
                       (define args (if (member n counts) (take legal-args n) (make-list n #f)))
                       `(cons ,n (lambda () (list ,@args)))))
             ,(first counts) ,width ,(eq? error-mode 'runtime)))

;; program : list? boolean? -> string?
;;   Import the public core bindings explicitly in module mode.
(define (program groups module?)
  (define names (append-map (lambda (g) (drop g 4)) groups))
  (with-output-to-string
    (lambda ()
      (when module?
        (displayln "#lang webracket/base")
        (writeln '(require (only-in webracket/primitives catch)))
        ;; bytes->string/latin-1 is exported by racket/base.
        (define facade-names (remq 'bytes->string/latin-1 names))
        (unless (null? facade-names)
          (writeln `(require (prefix-in core: (only-in webracket/primitives ,@facade-names)))))
        (when (memq 'bytes->string/latin-1 names)
          (writeln '(require (prefix-in core: (only-in racket/base bytes->string/latin-1)))))
        (writeln '(define core-table (core:primitive-table '#%kernel))))
      (for-each writeln guest-support)
      (for* ([g groups] [name (drop g 4)]) (writeln (probe name (car g) (fourth g) module?)))
      (writeln (behavior-probe module?))
      (writeln '(displayln (list 'checked checked))))))

(module+ test
  (define cache (make-temporary-file "padded-call-cache-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (define checks
        (for/sum ([g padded-call-groups])
          (* (length (drop g 4)) (+ (length (first g)) (if (zero? (caar g)) 1 2)))))
      (for* ([module? '(#f #t)] [runtime '("--no-split-runtime" "--split-runtime")] [simplify? '(#f #t)])
        (define label (format "padded calls module=~a ~a simplify=~a" module? runtime simplify?))
        (test-case label
          (check-program! label (program padded-call-groups module?) (list expected-behavior (list 'checked checks))
                          (append (list runtime "--runtime-provider-cache-dir" cache)
                                  (if simplify? '("--enable-simplify") '()))))))
    (lambda () (delete-directory/files cache))))
