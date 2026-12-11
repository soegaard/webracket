#lang racket/base

(require racket/match)

(provide bulk-port-arities bulk-port-arity-checks bulk-port-primitives
         bulk-port-boolean-primitives bulk-port-single-refinements
         bulk-port-arguments bulk-port-imports bulk-port-cases-for bulk-port-wasm-observation)

(define bulk-port-arities
  '((read-bytes . (1 2)) (read-string . (1 2))
    (read-bytes! . (1 2 3 4)) (read-string! . (1 2 3 4))
    (read-bytes-avail! . (1 2 3 4)) (read-bytes-avail!* . (1 2 3 4))
    (peek-bytes . (2 3)) (peek-string . (2 3))
    (peek-bytes! . (2 3 4 5)) (peek-string! . (2 3 4 5))
    (peek-bytes-avail! . (2 3 4 5 6)) (peek-bytes-avail!* . (2 3 4 5 6))
    (read-line . (0 1 2)) (read-bytes-line . (0 1 2))
    (write-bytes . (1 2 3 4)) (write-string . (1 2 3 4))
    (newline . (0 1)) (flush-output . (0 1))
    (progress-evt? . (1 2)) (port-progress-evt . (0 1)) (port-commit-peeked . (3 4))
    (write-bytes-avail-evt . (1 2 3 4)) (write-bytes-avail/enable-break . (1 2 3 4))
    (port-provides-progress-evts? . 1)
    (port-writes-atomic? . 1) (port-writes-special? . 1)
    (file-stream-port? . 1) (terminal-port? . 1)))

(define bulk-port-primitives (map car bulk-port-arities))
(define bulk-port-boolean-primitives
  '(progress-evt? port-commit-peeked port-provides-progress-evts? port-writes-atomic? port-writes-special?
    file-stream-port? terminal-port?))
(define bulk-port-single-refinements
  '(read-bytes read-string read-bytes! read-string! read-bytes-avail! read-bytes-avail!*
    peek-bytes peek-string peek-bytes! peek-string! peek-bytes-avail! peek-bytes-avail!*
    read-line read-bytes-line write-bytes write-string flush-output terminal-port?
    port-commit-peeked write-bytes-avail-evt write-bytes-avail/enable-break))

(define bulk-port-arity-checks
  (for/list ([entry (in-list bulk-port-arities)])
    (define arity (cdr entry))
    (for/list ([count '(0 1 2 3 6)])
      (if (list? arity) (and (memv count arity) #t) (= count arity)))))

;; bulk-port-arguments : symbol? -> (listof list?)
;;   Sample each positional shape plus argument errors for direct and first-class probes.
(define (bulk-port-arguments name)
  (case name
    [(read-bytes)
     '((0) (1) (4 (open-input-bytes #"AB")) (1 (open-input-bytes #"")) (-1) (1 #f))]
    [(read-string)
     '((0) (1) (4 (open-input-string "λx")) (1 (open-input-string "")) (-1) (1 #f))]
    [(read-bytes! read-bytes-avail! read-bytes-avail!*)
     '(((make-bytes 1)) ((make-bytes 2 95) (open-input-bytes #""))
       ((make-bytes 2 95) (open-input-bytes #"AB") 1)
       ((make-bytes 4 95) (open-input-bytes #"AB") 1 4)
       ((make-bytes 1) (open-input-bytes #"A") 1 1)
       ((make-bytes 1) (open-input-bytes #"A") 0 2) (#f))]
    [(read-string!)
     '(((make-string 1)) ((make-string 2 #\_) (open-input-string ""))
       ((make-string 2 #\_) (open-input-string "λx") 1)
       ((make-string 4 #\_) (open-input-string "λx") 1 4)
       ((make-string 1) (open-input-string "A") 1 1)
       ((make-string 1) (open-input-string "A") 0 2) (#f))]
    [(peek-bytes)
     '((0 0) (1 0) (4 1 (open-input-bytes #"ab")) (1 10 (open-input-bytes #"AB"))
       (1 -1) (1 0 #f))]
    [(peek-string)
     '((0 0) (1 0) (3 2 (open-input-string "λx")) (1 10 (open-input-string "λx"))
       (1 1 (open-input-string "λx")) (1 -1) (1 0 #f))]
    [(peek-bytes!)
     '(((make-bytes 1) 0) ((make-bytes 2 95) 1 (open-input-bytes #"ab"))
       ((make-bytes 2 95) 0 (open-input-bytes #"AB") 1)
       ((make-bytes 4 95) 0 (open-input-bytes #"AB") 1 4)
       ((make-bytes 1) 0 (open-input-bytes #"A") 0 2) (#f 0))]
    [(peek-string!)
     '(((make-string 1) 0) ((make-string 2 #\_) 2 (open-input-string "λx"))
       ((make-string 2 #\_) 0 (open-input-string "λx") 1)
       ((make-string 4 #\_) 1 (open-input-string "λx") 1 4)
       ((make-string 1) 0 (open-input-string "A") 0 2) (#f 0))]
    [(peek-bytes-avail! peek-bytes-avail!*)
     '(((make-bytes 1) 0) ((make-bytes 1) 0 #f)
       ((make-bytes 2 95) 1 #f (open-input-bytes #"ab"))
       ((make-bytes 2 95) 0 #f (open-input-bytes #"AB") 1)
       ((make-bytes 4 95) 0 #f (open-input-bytes #"AB") 1 4)
       ((make-bytes 1) 0 #f (open-input-bytes #""))
       ((make-bytes 1) 0 #t) (#f 0))]
    [(read-line read-bytes-line)
     '(() ((open-input-string "")) ((open-input-string "x\r\ny") 'any)
       ((open-input-string "x") 'no-such-mode) (#f))]
    [(write-bytes write-bytes-avail-evt write-bytes-avail/enable-break)
     '((#"A") (#"xy" (open-output-bytes)) (#"xy" (open-output-bytes) 1)
       (#"xy" (open-output-bytes) 0 1) (#"xy" (open-output-bytes) 0 3) (#f))]
    [(write-string)
     '(("λ") ("λx" (open-output-string)) ("λx" (open-output-string) 1)
       ("λx" (open-output-string) 0 1) ("λx" (open-output-string) 0 3) (#f))]
    [(newline flush-output) '(() ((open-output-string)) (#f))]
    [(progress-evt?) '((#f) (#f (open-input-string "")) (#t 42))]
    [(port-progress-evt) '(() ((open-input-bytes #"A")) (#f))]
    [(port-commit-peeked)
     '((1 (begin (peek-byte) (port-progress-evt)) always-evt)
       (1 (begin (peek-byte) (port-progress-evt)) always-evt (current-input-port))
       (1 #f always-evt) (1 #f always-evt #f))]
    [(port-provides-progress-evts?) '(((open-input-string "")) (#f))]
    [(port-writes-atomic? port-writes-special?) '(((open-output-bytes)) (#f))]
    [(file-stream-port? terminal-port?) '(((open-input-bytes #"")) ((open-output-string)) (#f))]
    [else (error 'bulk-port-arguments "missing sample inputs for ~s" name)]))

(define bulk-port-cases
  '((read-bytes-line-raw
     (let ([p (open-input-bytes (bytes 65 255 128 10 90))])
       (list (bytes->list (read-bytes-line p)) (read-byte p)))
     (returned ((65 255 128) 90)))
    (read-bytes-line-modes
     (let ()
       (define (chunks mode)
         (define p (open-input-bytes (bytes 255 13 65 13 10 0 10 66 13)))
         (let loop ([lines '()])
           (define next (runtime-apply read-bytes-line (list p mode)))
           (if (eof-object? next) (reverse lines) (loop (cons (bytes->list next) lines)))))
       (map chunks '(linefeed return return-linefeed any any-one)))
     (returned (((255 13 65 13) (0) (66 13))
                ((255) (65) (10 0 10 66))
                ((255 13 65) (0 10 66 13))
                ((255) (65) (0) (66))
                ((255) (65) () (0) (66)))))
    (read-bytes-line-custom-port
     (let* ([source (open-input-bytes (bytes 255 13 65 13 10 66))]
            [p (make-input-port 'proxy source source void)])
       (list (bytes->list (read-bytes-line p 'return-linefeed))
             (bytes->list (read-bytes-line p 'any))))
     (returned ((255 13 65) (66))))
    (read-bytes-line-growth-and-mutability
     (let* ([p (open-input-bytes (bytes-append (make-bytes 65 255) (bytes 10 10 66)))]
            [line (read-bytes-line p)] [empty (read-bytes-line p)] [partial (read-bytes-line p)])
       (bytes-set! line 0 90)
       (bytes-set! partial 0 65)
       (list (bytes-length line) (bytes-ref line 0) (bytes-ref line 64)
             (bytes-length empty) (immutable? empty) (bytes-ref partial 0)
             (eof-object? (read-bytes-line p))))
     (returned (65 90 255 0 #f 65 #t)))
    (read-bytes-line-closed
     (let ([p (open-input-bytes #"A")]) (close-input-port p) (read-bytes-line p))
     failure)
    (peek-string-byte-offsets
     (let ([p (open-input-string "λx")] [buffer (make-string 1 #\_)])
       (list (char->integer (string-ref (peek-string 1 1 p) 0))
             (string=? (peek-string 1 2 p) "x")
             (runtime-apply peek-string! (list buffer 2 p 0 1))
             (string=? buffer "x") (char->integer (read-char p))))
     (returned (65533 #t 1 #t 955)))
    (peek-string-malformed-utf8
     (map (lambda (payload)
            (map char->integer (string->list (peek-string 10 0 (open-input-bytes payload)))))
          (list (bytes 226 130) (bytes 226 130 65) (bytes 237 160 128 65)
                (bytes 224 128 128 65) (bytes 244 144 128 128 65) (bytes 206 206 187)
                (bytes 194 162 226 130 172 240 159 152 128)))
     (returned ((65533 65533) (65533 65533 65) (65533 65533 65533 65)
                (65533 65533 65533 65) (65533 65533 65533 65533 65)
                (65533 955) (162 8364 128512))))
    (peek-string-offset-past-eof
     (let* ([p (open-input-string "λ")] [out (make-string 1 #\_)]
            [a (peek-string 1 2 p)] [b (peek-string! out 1099511627776 p)])
       (list (eof-object? a) (eof-object? b) (string=? out "_") (char->integer (read-char p))))
     (returned (#t #t #t 955)))
    (bulk-peek-closed-port
     (let ([p (open-input-bytes #"A")] [b (make-bytes 1 95)] [s (make-string 1 #\_)])
       (close-input-port p)
       (list (observe-single-result (lambda () (peek-bytes 1 0 p)))
             (observe-single-result (lambda () (peek-string 1 0 p)))
             (observe-single-result (lambda () (peek-bytes! b 0 p)))
             (observe-single-result (lambda () (peek-string! s 0 p)))
             (observe-single-result (lambda () (peek-bytes-avail! b 0 #f p)))
             (observe-single-result (lambda () (runtime-apply peek-bytes-avail!* (list b 0 #f p 0 1))))
             (bytes-ref b 0) (char->integer (string-ref s 0))))
     (returned (failure failure failure failure failure failure 95 95)))
    (bulk-peek-closed-empty
     (let ([p (open-input-bytes #"A")] [b (make-bytes 1)] [s (make-string 1)])
       (close-input-port p)
       (list (bytes-length (peek-bytes 0 0 p)) (string-length (peek-string 0 0 p))
             (peek-bytes! b 0 p 1 1) (peek-string! s 0 p 1 1)
             (peek-bytes-avail! b 0 #f p 1 1) (peek-bytes-avail!* b 0 #f p 1 1)))
     (returned (0 0 0 0 0 0)))
    (bulk-peek-closed-who
     (let ([p (open-input-bytes #"A")])
       (define (closed-message? thunk prefix)
         (with-handlers ([exn:fail?
                          (lambda (e)
                            (define msg (exn-message e))
                            (define n (string-length prefix))
                            (and (>= (string-length msg) n) (string=? (substring msg 0 n) prefix)))])
           (thunk)
           #f))
       (close-input-port p)
       (list (closed-message? (lambda () (peek-bytes 1 0 p)) "peek-bytes: input port is closed")
             (closed-message? (lambda () (peek-string 1 0 p)) "peek-string: input port is closed")
             (closed-message? (lambda () (peek-string! (make-string 1) 0 p))
                              "peek-string!: input port is closed")))
     (returned (#t #t #t)))
    (bulk-peek-and-read-window
     (let ([p (open-input-bytes #"ABC")] [peeked (make-bytes 4 95)] [read (make-bytes 4 95)])
       (list (peek-bytes! peeked 1 p 1 4)
             (bytes->list peeked)
             (read-bytes! read p 1 4)
             (bytes->list read)
             (eof-object? (read-byte p))))
     (returned (2 (95 66 67 95) 3 (95 65 66 67) #t)))
    (avail-peek-range
     (let ()
       (define (exercise proc)
         (define p (open-input-bytes #"AB"))
         (define b (make-bytes 1))
         (list (procedure-arity proc)
               (observe-single-result (lambda () (runtime-apply proc (list b))))
               (parameterize ([current-input-port p]) (runtime-apply proc (list b 0)))
               (runtime-apply proc (list b 1 #f p 0 1))
               (bytes->list b)
               (observe-single-result (lambda () (runtime-apply proc (list b 1 #f p 0 1 0))))
               (read-byte p)))
       (list (exercise peek-bytes-avail!) (exercise peek-bytes-avail!*)))
     (returned (((2 3 4 5 6) arity 1 1 (66) arity 65) ((2 3 4 5 6) arity 1 1 (66) arity 65))))
    (bulk-write-unicode
     (let ([p (open-output-bytes)])
       (define counts
         (parameterize ([current-output-port p])
           (list (let ([n (write-string "aλZ" p 1 2)]) n)
                 (runtime-apply write-bytes (list #"ABCD" p 1 3))
                 (void? (newline)) (void? (flush-output)))))
       (list counts (bytes->list (get-output-bytes p))))
     (returned ((1 2 #t #t) (206 187 66 67 10))))
    (write-bytes-custom-one-value
     (let ([p (make-output-port 'custom always-evt (lambda (b start end no-block? breakable?) (- end start)) void)])
       (let ([n (write-bytes #"ABC" p 1 3)]) n))
     (returned 2))
    (write-bytes-custom-multiple-values
     (let ([p (make-output-port 'custom always-evt (lambda args (values 1 2)) void)])
       (let ([n (write-bytes #"A" p)]) n))
     arity)
    (bulk-port-predicate-contract
     (boolean=? (port-writes-atomic? (open-input-bytes #"")) #f) contract)
    (bulk-port-predicate-shadow
     (let ([terminal-port? (lambda (_) 'truthy)]) (boolean=? (terminal-port? #f) #f)) contract)
    (bulk-port-reader-shadow
     (let ([read-string (lambda (n) (values n n))])
       (let ([result (read-string 1)]) result))
     arity)))

(define bulk-port-imports
  '((require (only-in racket/base [read-bytes-line renamed-read-bytes-line]
                      [peek-string! renamed-peek-string!]
                      [port-writes-atomic? renamed-port-writes-atomic?]))))

;; bulk-port-cases-for : boolean? -> list?
;;   Reuse named runtime regressions and cover renamed bindings in modules.
(define (bulk-port-cases-for module?)
  (append
   bulk-port-cases
   (if module?
       '((renamed-raw-line (bytes->list (renamed-read-bytes-line (open-input-bytes (bytes 255 10))))
           (returned (255)))
         (renamed-peek-string!
          (let ([out (make-string 1)])
            (renamed-peek-string! out 2 (open-input-string "λx"))
            (string=? out "x"))
          (returned #t))
         (renamed-write-capability
          (let ([p (open-output-bytes)])
            (boolean=? (renamed-port-writes-atomic? p) (renamed-port-writes-atomic? p)))
          (returned #t))
         (raw-byte-line-sequence
          (for/list ([line (in-bytes-lines (open-input-bytes (bytes 65 255 13 10 128)))])
            (bytes->list line))
          (returned ((65 255) (128)))))
       '())))

;; bulk-port-wasm-observation : datum? -> datum?
;;   Model shared empty results and the target's immutable line strings.
(define (bulk-port-wasm-observation observation)
  (match observation
    [(list 'observation id name style before after same-port? events
           (list 'returned (list (list tags payload)) aliases))
     (define target-tags
       (cond
         [(and (memq name '(read-bytes peek-bytes)) (equal? payload '(bytes)))
          '(any bytes immutable-bytes)]
         [(or (and (memq name '(read-string peek-string)) (equal? payload '(string)))
              (and (eq? name 'read-line) (memq 'string tags)))
          '(any string immutable-string)]
         [else tags]))
     (list 'observation id name style before after same-port? events
           (list 'returned (list (list target-tags payload)) aliases))]
    [_ observation]))
