#lang racket

(require rackunit racket/runtime-path)

(define-runtime-path repo "..")
(define-runtime-path local-root "../local")

(define racket-exe (find-system-path 'exec-file))
(define node (find-executable-path "node"))

(define source
  #<<RKT
(define (probe name thunk)
  (catch exn:fail?
         (lambda (e) (displayln (list name 'raised (exn-message e))))
         (lambda () (displayln (list name (thunk))))))

(define (arity-rejected? thunk)
  (catch exn:fail:contract:arity? (lambda (_) #t) (lambda () (thunk) #f)))
(define (variable-rejected? thunk)
  (catch exn:fail:contract:variable? (lambda (_) #t) (lambda () (thunk) #f)))

(probe 'module-path-index-split
       (lambda ()
         (call-with-values
           (lambda () (apply module-path-index-split (list (module-path-index-join 'sample #f))))
           list)))
(probe 'unsafe-struct-set!
       (lambda ()
         (define p (make-prefab-struct '(dispatch-cell 1 (0 #f) #(0)) 7))
         (apply unsafe-struct-set! (list p 0 42))
         (unsafe-struct-ref p 0)))
(probe 'check-range-generic
       (lambda () (void? (apply check-range-generic '(probe 1 9 2)))))
(probe 'make-inspector
       (lambda ()
         (list (apply make-inspector '()) (apply make-inspector '(#f))
               (catch exn:fail:contract? (lambda (_) #t)
                      (lambda () (apply make-inspector '(invalid)) #f)))))
(probe 'struct->list
       (lambda ()
         (define p (make-prefab-struct 'dispatch-point 7 9))
         (list (apply struct->list (list p)) (apply struct->list (list p 'error)))))
(probe 'struct->vector
       (lambda ()
         (define p (make-prefab-struct 'dispatch-point 7 9))
         (list (vector->list (apply struct->vector (list p)))
               (vector->list (apply struct->vector (list p 'opaque))))))
(probe 'floating-point-bytes->real
       (lambda ()
         (define bs (real->floating-point-bytes 0.5 8 #f))
         (list (apply floating-point-bytes->real (list bs))
               (apply floating-point-bytes->real (list bs #f))
               (apply floating-point-bytes->real (list bs #f 0))
               (apply floating-point-bytes->real (list bs #f 0 8)))))
(probe 'recompile-linklet
       (lambda ()
         (list (apply recompile-linklet '(original))
               (call-with-values (lambda () (apply recompile-linklet '(original #f (key)))) list))))

(probe 'fx-/wraparound
       (lambda ()
         (list (apply fx-/wraparound '(7)) (apply fx-/wraparound '(7 3))
               (arity-rejected? (lambda () (apply fx-/wraparound '(7 3 1)))))))
(probe 'unsafe-fx-/wraparound
       (lambda ()
         (define seen '())
         (define (operand n) (set! seen (cons n seen)) n)
         (list (apply unsafe-fx-/wraparound '(7)) (apply unsafe-fx-/wraparound '(7 3))
               (arity-rejected? (lambda () (unsafe-fx-/wraparound (operand 7) (operand 3) (operand 1))))
               (reverse seen))))
(probe 'instance-variable-value
       (lambda ()
         (define inst (make-instance 'probe))
         (instance-set-variable-value! inst 'x 7)
         (list (apply instance-variable-value (list inst 'x))
               (apply instance-variable-value (list inst 'absent (lambda () 9)))
               (arity-rejected? (lambda () (apply instance-variable-value (list inst 'x #f #f)))))))
(probe 'instance-set-variable-value!
       (lambda ()
         (define inst (make-instance 'probe))
         (apply instance-set-variable-value! (list inst 'x 7))
         (apply instance-set-variable-value! (list inst 'x 9 #f))
         (list (instance-variable-value inst 'x)
               (arity-rejected? (lambda () (apply instance-set-variable-value! (list inst 'x 11 #f #f)))))))

(probe 'namespace-set-variable-value!
       (lambda ()
         (define ns (make-empty-namespace))
         (define explicit? (void? (apply namespace-set-variable-value! (list 'x 42 #f ns))))
         (parameterize ([current-namespace ns])
           (list explicit?
                 (void? (apply namespace-set-variable-value! '(default 17)))
                 (void? (namespace-set-variable-value! 'mapped 21 #t))
                 (void? (apply namespace-set-variable-value! (list 'x 24 #f ns #t)))
                 (variable-rejected? (lambda () (apply namespace-set-variable-value! '(x 0))))))))
(probe 'namespace-undefine-variable!
       (lambda ()
         (define ns (make-empty-namespace))
         (parameterize ([current-namespace ns])
           (apply namespace-set-variable-value! (list 'explicit 4 #f ns #t))
           (apply namespace-set-variable-value! (list 'default 5 #f ns #t))
           (list (void? (apply namespace-undefine-variable! (list 'explicit ns)))
                 (void? (apply namespace-undefine-variable! '(default)))
                 (void? (namespace-set-variable-value! 'explicit 7))
                 (void? (namespace-set-variable-value! 'default 9))))))

(define (bitwise-calls proc)
  (list (apply proc '()) (apply proc '(7)) (apply proc '(6 3 5))))
(probe 'unsafe-fxand (lambda () (bitwise-calls unsafe-fxand)))
(probe 'unsafe-fxior (lambda () (bitwise-calls unsafe-fxior)))
(probe 'unsafe-fxxor (lambda () (bitwise-calls unsafe-fxxor)))
(probe 'unsafe-flmin (lambda () (list (apply unsafe-flmin '(2.0)) (apply unsafe-flmin '(3.0 1.0 2.0)))))
(probe 'unsafe-flmax (lambda () (list (apply unsafe-flmax '(2.0)) (apply unsafe-flmax '(3.0 1.0 2.0)))))
(probe 'unsafe-fl/
       (lambda ()
         (list (apply unsafe-fl/ '(4.0)) (apply unsafe-fl/ '(12.0 3.0)) (apply unsafe-fl/ '(24.0 3.0 2.0))
               (= (unsafe-fl/ -0.0) -inf.0) (unsafe-fl/ 12.0 3.0)
               (arity-rejected? (lambda () (apply unsafe-fl/ '()))))))
(probe 'unsafe-fx< (lambda () (list (apply unsafe-fx< '(1)) (apply unsafe-fx< '(1 2 3)) (apply unsafe-fx< '(1 3 2)))))
(probe 'unsafe-fx<= (lambda () (list (apply unsafe-fx<= '(1)) (apply unsafe-fx<= '(1 1 3)) (apply unsafe-fx<= '(1 3 2)))))
(probe 'unsafe-fx= (lambda () (list (apply unsafe-fx= '(1)) (apply unsafe-fx= '(1 1 1)) (apply unsafe-fx= '(1 1 2)))))
(probe 'unsafe-fx> (lambda () (list (apply unsafe-fx> '(1)) (apply unsafe-fx> '(3 2 1)) (apply unsafe-fx> '(3 1 2)))))
(probe 'unsafe-fx>= (lambda () (list (apply unsafe-fx>= '(1)) (apply unsafe-fx>= '(3 3 1)) (apply unsafe-fx>= '(3 1 2)))))
(probe 'unsafe-direct (lambda () (list (unsafe-fx< 1) (unsafe-fxand) (unsafe-fxior) (unsafe-fxxor))))

(probe 'chaperone-hash
       (lambda ()
         (define h (hash 'a 1))
         (define (ref-key h k) (values k values))
         (define (set-entry h k v) (values k v))
         (define (key-only h k) k)
         (list (eq? h (apply chaperone-hash (list h ref-key set-entry key-only key-only)))
               (eq? h (apply chaperone-hash (list h ref-key set-entry key-only key-only #f)))
               (arity-rejected? (lambda () (apply chaperone-hash (list h ref-key set-entry key-only)))))))

(probe 'make-input-port
       (lambda ()
         (define bs (open-input-bytes #"AB"))
         (define args (list 'in bs bs void))
         (define short (apply make-input-port args))
         (define full (apply make-input-port (append args (list #f #f #f void 1 #f))))
         (list (read-byte short) (read-byte full)
               (arity-rejected? (lambda () (apply make-input-port (append args '(#f #f #f #f #f #f #f))))))))
(probe 'make-output-port
       (lambda ()
         (define seen #"")
         (define (sink bytes start end non-block? breakable?)
           (set! seen (bytes-append seen (subbytes bytes start end)))
           (- end start))
         (define args (list 'out always-evt sink void))
         (define short (apply make-output-port args))
         (define full (apply make-output-port (append args (list #f #f #f #f void 1 #f))))
         (list (write-bytes #"A" short) (write-bytes #"B" full) (equal? seen #"AB")
               (arity-rejected? (lambda () (apply make-output-port (append args '(#f #f #f #f #f #f #f #f))))))))
RKT
  )

(define expected
  '((module-path-index-split (sample #f))
    (unsafe-struct-set! 42)
    (check-range-generic #t)
    (make-inspector (#f #f #t))
    (struct->list ((7 9) (7 9)))
    (struct->vector ((struct:dispatch-point 7 9) (struct:dispatch-point 7 9)))
    (floating-point-bytes->real (0.5 0.5 0.5 0.5))
    (recompile-linklet (original (original (key))))
    (fx-/wraparound (-7 4 #t))
    (unsafe-fx-/wraparound (-7 4 #t (7 3 1)))
    (instance-variable-value (7 9 #t))
    (instance-set-variable-value! (9 #t))
    (namespace-set-variable-value! (#t #t #t #t #t))
    (namespace-undefine-variable! (#t #t #t #t))
    (unsafe-fxand (-1 7 0))
    (unsafe-fxior (0 7 7))
    (unsafe-fxxor (0 7 0))
    (unsafe-flmin (2.0 1.0))
    (unsafe-flmax (2.0 3.0))
    (unsafe-fl/ (0.25 4.0 4.0 #t 4.0 #t))
    (unsafe-fx< (#t #t #f))
    (unsafe-fx<= (#t #t #f))
    (unsafe-fx= (#t #t #f))
    (unsafe-fx> (#t #t #f))
    (unsafe-fx>= (#t #t #f))
    (unsafe-direct (#t -1 0 0))
    (chaperone-hash (#t #t #t))
    (make-input-port (65 66 #t))
    (make-output-port (1 1 #t #t))))

(define module-header
  #<<RKT
#lang webracket/base
(require (only-in webracket/primitives
                  catch unsafe-struct-set! unsafe-struct-ref check-range-generic
                  struct->list struct->vector recompile-linklet
                  make-instance instance-variable-value instance-set-variable-value!
                  fx-/wraparound unsafe-fx-/wraparound unsafe-flmin unsafe-flmax unsafe-fl/
                  unsafe-fxand unsafe-fxior unsafe-fxxor unsafe-fx< unsafe-fx<= unsafe-fx= unsafe-fx> unsafe-fx>=))
RKT
  )

(define namespace-value-source
  #<<RKT
(probe 'namespace-values
       (lambda ()
         (define ns (make-empty-namespace))
         (parameterize ([current-namespace ns])
           (apply namespace-set-variable-value! '(mutable 17))
           (apply namespace-set-variable-value! (list 'constant 23 #t ns #t))
           (list (namespace-variable-value-simple ns 'mutable)
                 (namespace-variable-value-simple ns 'constant)))))
RKT
  )

;; observe : path? list? -> (list/c integer? string? string?)
;;   Capture the compiler and guest transcripts independently.
(define (observe exe args)
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-directory repo]
                   [current-output-port stdout] [current-error-port stderr])
      (apply system*/exit-code exe (map ~a args))))
  (list status (get-output-string stdout) (get-output-string stderr)))

;; check-program! : string? string? list? list? -> void?
;;   Compile a fresh program and require exact output and empty stderr.
(define (check-program! label text rows extra)
  (define work (make-temporary-file "primitive-dispatch-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (define path (build-path work "main.rkt"))
      (display-to-file text path)
      (match-define (list status stdout stderr)
        (observe racket-exe (append (list "-y" (build-path repo "webracket.rkt")
                                          "--node" "--no-stdlib" "--no-io-format-provider" "--dest" work)
                                    extra (list path))))
      (unless (zero? status)
        (error 'primitive-dispatch "~a compilation failed\n~a~a" label stdout stderr))
      (define result (observe node (list (build-path work "main.js"))))
      (printf "~a actual output ~s\n" label result)
      (define expected-output
        (apply string-append (append (map (lambda (row) (format "~a\n" row)) rows) '("#<void>\n"))))
      (check-equal? result (list 0 expected-output "") label))
    (lambda () (delete-directory/files work))))

(module+ test
  (for* ([module? '(#f #t)]
         [runtime '("--no-split-runtime" "--split-runtime")]
         [simplify? '(#f #t)])
    (define label (format "dispatch module=~a ~a simplify=~a" module? runtime simplify?))
    (define text (if module?
                     (string-append module-header "\n" source)
                     (string-append source "\n" namespace-value-source)))
    (define rows (if module? expected (append expected '((namespace-values (17 23))))))
    (test-case label
      (check-program! label text rows
                      (cons runtime (if simplify? '("--enable-simplify") '()))))))
