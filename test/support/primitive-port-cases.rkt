#lang racket/base

(require racket/match)

(provide port-arities port-arity-checks port-primitives port-boolean-primitives port-single-refinements
         port-arguments port-imports port-cases-for port-wasm-observation)

(define port-arities
  '((port? . 1) (input-port? . 1) (output-port? . 1) (string-port? . 1)
    (port-closed? . 1) (port-counts-lines? . 1) (byte-ready? . (0 1)) (char-ready? . (0 1))
    (open-input-string . (1 2)) (open-input-bytes . (1 2))
    (open-output-string . (0 1)) (open-output-bytes . (0 1))
    (get-output-string . 1) (get-output-bytes . (1 2 3 4))
    (close-input-port . 1) (close-output-port . 1)
    (current-input-port . (0 1)) (current-error-port . (0 1))
    (port-count-lines! . 1) (port-next-location . 1)
    (read-byte . (0 1)) (read-char . (0 1)) (peek-byte . (0 1 2)) (peek-char . (0 1 2))
    (write-byte . (1 2)) (write-char . (1 2))))

(define port-primitives (map car port-arities))
(define port-boolean-primitives
  '(port? input-port? output-port? string-port? port-closed? port-counts-lines? byte-ready? char-ready?))
(define port-single-refinements
  '(port? input-port? output-port? byte-ready? char-ready?
    open-input-string open-output-string open-output-bytes get-output-string
    close-input-port close-output-port port-count-lines! read-byte read-char peek-byte peek-char))

(define port-arity-checks
  (for/list ([entry (in-list port-arities)])
    (define arity (cdr entry))
    (for/list ([count '(0 1 2 3 6)])
      (if (list? arity) (and (memv count arity) #t) (= count arity)))))

;; port-arguments : symbol? -> (listof list?)
;;   Sample each positional shape plus argument errors for direct and first-class probes.
(define (port-arguments name)
  (case name
    [(port? input-port? output-port? string-port?)
     '(((open-input-string "x")) ((open-output-bytes)) (#f))]
    [(port-closed? port-counts-lines? port-next-location)
     '(((let ([p (open-input-string "x")]) (port-count-lines! p) p))
       ((let ([p (open-output-bytes)]) (port-count-lines! p) p))
       (#f))]
    [(port-count-lines!) '(((open-input-bytes #"A")) ((open-output-string)) (#f))]
    [(byte-ready? char-ready?)
     '(() ((open-input-bytes #"")) ((open-input-string "λ")) ((open-output-bytes)) (#f))]
    [(open-input-string) '(("") ("λ" 'named) (#f))]
    [(open-input-bytes) '((#"") (#"A" 'named) (#f))]
    [(open-output-string open-output-bytes) '(() ('named))]
    [(get-output-string)
     '(((open-output-string)) ((let ([p (open-output-string)]) (write-char #\λ p) p)) (#f))]
    [(get-output-bytes)
     '(((open-output-bytes))
       ((let ([p (open-output-bytes)]) (write-byte 65 p) p) #t)
       ((let ([p (open-output-bytes)]) (write-byte 65 p) p) #f 1)
       ((let ([p (open-output-bytes)]) (write-byte 65 p) p) #f 0 #f)
       ((open-output-bytes) #f 1) ((open-output-bytes) #f 0 'end) (#f))]
    [(close-input-port) '(((open-input-bytes #"")) ((open-output-bytes)) (#f))]
    [(close-output-port) '(((open-output-bytes)) ((open-input-bytes #"")) (#f))]
    [(current-input-port) '(() ((open-input-bytes #"")) (#f) ((open-output-bytes)))]
    [(current-error-port) '(() ((open-output-bytes)) (#f) ((open-input-bytes #"")))]
    [(read-byte read-char) '(() ((open-input-string "λx")) ((open-input-bytes #"")) (#f))]
    [(peek-byte peek-char)
     '(() ((open-input-string "λx")) ((open-input-bytes #"Ab") 1)
       ((open-input-bytes #"A") 1) ((open-input-bytes #"A") -1) (#f))]
    [(write-byte) '((65) (90 (open-output-bytes)) (256 (open-output-bytes)) (65 #f))]
    [(write-char) '((#\λ) (#\a (open-output-string)) (#f (open-output-string)) (#\λ #f))]
    [else (error 'port-arguments "missing sample inputs for ~s" name)]))

;; port-cases : boolean? -> list?
;;   Observe port behavior, including the target's byte-based absolute location.
(define (port-cases native?)
  `((byte-ready-eof
     (let ([p (open-input-bytes #"A")])
       (list (byte-ready? p) (read-byte p)
             (byte-ready? p) (runtime-apply byte-ready? (list p))
             (eof-object? (read-byte p))))
     (returned (#t 65 #t #t #t)))
    (char-ready-eof
     (let ([p (open-input-string "λ")])
       (list (char-ready? p) (char->integer (read-char p))
             (char-ready? p) (runtime-apply char-ready? (list p))
             (eof-object? (read-char p))))
     (returned (#t 955 #t #t #t)))
    (partial-utf8-readiness
     (let ([p (open-input-bytes (bytes 226 130))])
       (list (byte-ready? p) (char-ready? p) (peek-byte p)))
     (returned (#t #f 226)))
    (byte-ready-contract (boolean=? (byte-ready? #f) #t) contract)
    (char-ready-contract (runtime-apply char-ready? (list (open-output-string))) contract)
    (ready-closed
     (let ([p (open-input-string "x")])
       (close-input-port p)
       (list (observe-single-result (lambda () (byte-ready? p)))
             (observe-single-result (lambda () (runtime-apply char-ready? (list p))))
             (observe-single-result
              (lambda () (parameterize ([current-input-port p]) (char-ready?))))))
     (returned (failure failure failure)))
    (ready-evaluates-argument-once
     (let ([p (open-input-string "")] [calls 0])
       (define result (boolean=? (byte-ready? (begin (set! calls (+ calls 1)) p)) #t))
       (list result calls))
     (returned (#t 1)))
    (get-output-bytes-snapshot
     (let ([p (open-output-bytes)])
       (write-byte 65 p)
       (define saved (runtime-apply get-output-bytes (list p)))
       (bytes-set! saved 0 90)
       (list (bytes->list saved) (bytes->list (get-output-bytes p))))
     (returned ((90) (65))))
    (get-output-bytes-slice-and-reset
     (let ([p (open-output-bytes)])
       (write-bytes #"ABCD" p)
       (define slice (get-output-bytes p #f 1 #f))
       (define saved (runtime-apply get-output-bytes (list p #t 1 3)))
       (define empty (get-output-bytes p))
       (bytes-set! saved 0 90)
       (write-byte 69 p)
       (list (bytes->list slice) (bytes->list saved) (bytes->list empty)
             (immutable? empty) (bytes->list (get-output-bytes p))))
     (returned ((66 67 68) (90 67) () #f (69))))
    (get-output-bytes-contract (get-output-bytes (open-input-string "")) contract)
    (port-observations
     (let ([in (open-input-bytes #"")] [out (open-output-string)])
       (list (port? in) (input-port? in) (output-port? in) (string-port? in)
             (port? out) (input-port? out) (output-port? out) (string-port? out)
             (port? #f)))
     (returned (#t #t #f #t #t #f #t #t #f)))
    (close-keeps-its-effect
     (let ([in (open-input-string "")] [out (open-output-bytes)])
       (define before (list (port-closed? in) (port-closed? out)))
       (define end-in (let ([result (close-input-port in)]) result))
       (define end-out (let ([result (close-output-port out)]) result))
       (list before (void? end-in) (void? end-out) (port-closed? in) (port-closed? out)))
     (returned ((#f #f) #t #t #t #t)))
    (peeking-and-reading
     (let ([in (open-input-string "λa")])
       (list (char->integer (peek-char in)) (char->integer (read-char in))
             (runtime-apply peek-byte (list in 0)) (read-byte in)
             (eof-object? (peek-char in)) (eof-object? (peek-byte in))))
     (returned (955 955 97 97 #t #t)))
    (default-input-and-parameter-scope
     (let ([original (current-input-port)] [p (open-input-bytes #"AB")] [q (open-input-string "λ")])
       (define inside
         (parameterize ([current-input-port p])
           (let* ([before (list (eq? p (current-input-port)) (byte-ready?) (peek-byte) (read-byte))]
                  [result (let ([r (current-input-port q)]) r)])
             (list before (void? result) (eq? q (current-input-port))
                   (char->integer (peek-char)) (char->integer (read-char)) (char-ready?)))))
       (list inside (eq? (current-input-port) original)))
     (returned (((#t #t 65 65) #t #t 955 955 #t) #t)))
    (current-error-port-parameter-scope
     (let ([original (current-error-port)] [p (open-output-string)] [q (open-output-bytes)])
       (define inside
         (parameterize ([current-error-port p])
           (let* ([before (eq? (current-error-port) p)]
                  [result (runtime-apply current-error-port (list q))])
             (write-char #\λ (current-error-port))
             (list before (void? result) (eq? (current-error-port) q)))))
       (list inside (eq? (current-error-port) original) (bytes->list (get-output-bytes q))))
     (returned ((#t #t #t) #t (206 187))))
    (default-output
     (let ([p (open-output-string)])
       (define writes
         (parameterize ([current-output-port p])
           (list (void? (runtime-apply write-byte (list 65))) (void? (write-char #\λ)))))
       (list writes (string=? (get-output-string p) "Aλ")))
     (returned ((#t #t) #t)))
    (next-location-three-values
     (let ([p (open-input-string "λ\n\tZ")])
       (port-count-lines! p)
       (define start (call-with-values (lambda () (port-next-location p)) list))
       (read-char p)
       (define after-character (call-with-values (lambda () (port-next-location p)) list))
       (read-char p)
       (read-char p)
       (let-values ([(line column position) (port-next-location p)])
         (list (port-counts-lines? p) start after-character (list line column position))))
     ,(if native?
          '(returned (#t (1 0 1) (1 1 2) (2 8 4)))
          '(returned (#t (1 0 1) (1 1 3) (2 8 5)))))
    (next-location-single-binder
     (let ([loc (port-next-location (open-input-string ""))]) loc) arity)
    (shadowed-port-predicate
     (let ([byte-ready? (lambda () 'truthy)]) (boolean=? (byte-ready?) #t)) contract)
    (shadowed-port-constructor
     (let ([open-input-string (lambda (s) (values s s))])
       (let ([p (open-input-string "x")]) p))
     arity)))

(define port-imports
  '((require (only-in racket/base [byte-ready? renamed-byte-ready?]
                      [port-next-location renamed-port-next-location]
                      [get-output-bytes renamed-get-output-bytes]))))

;; port-cases-for : boolean? boolean? -> list?
;;   Reuse named runtime regressions and cover renamed bindings in modules.
(define (port-cases-for native? module?)
  (append
   (port-cases native?)
   (if module?
       '((renamed-readiness (boolean=? (renamed-byte-ready? (open-input-bytes #"")) #t)
           (returned #t))
         (renamed-location
          (let ([p (open-input-string "")])
            (port-count-lines! p)
            (call-with-values (lambda () (renamed-port-next-location p)) list))
          (returned (1 0 1)))
         (renamed-extraction (immutable? (renamed-get-output-bytes (open-output-bytes))) (returned #f)))
       '())))

;; port-wasm-observation : datum? -> datum?
;;   Check the target's string-port? behavior when passed a non-port.
(define (port-wasm-observation observation)
  (match observation
    [(list 'observation id 'string-port? style '(((any boolean false) #f))
           after same-port? events '(raised contract))
     (list 'observation id 'string-port? style '(((any boolean false) #f))
           after same-port? events '(returned (((any boolean false) #f)) ((#t))))]
    [_ observation]))
