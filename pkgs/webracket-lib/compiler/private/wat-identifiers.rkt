#lang racket/base

(provide rewrite-wat-identifiers
         write-compact-wat
         rewrite-wat-identifiers-from-port
         rewrite-wat-identifiers-to-port)

(require (only-in racket/format ~a))

;; wat-unquoted-idchar? : char? -> boolean?
;;   Check whether c is accepted in an unquoted WAT identifier.
(define (wat-unquoted-idchar? c)
  (define i (char->integer c))
  (and (<= #x21 i #x7e) ; printable ASCII without space
       (not (memq c '(#\" #\, #\; #\( #\) #\[ #\] #\{ #\})))))

;; format-wat-token : string? -> string?
;;   Quote invalid dollar identifiers and leave other WAT tokens unchanged.
(define (format-wat-token token)
  (cond
    [(or (zero? (string-length token))
         (not (char=? (string-ref token 0) #\$))
         (and (> (string-length token) 1)
              (for/and ([c (in-string token 1)])
                (wat-unquoted-idchar? c))))
     token]
    [else
     (define b (open-output-string))
     (display "$\"" b)
     (for ([c (in-string token 1)])
       (cond
         [(char=? c #\\) (display "\\\\" b)]
         [(char=? c #\") (display "\\\"" b)]
         [else
          (define i (char->integer c))
          (if (or (< i 32) (= i 127))
              (display (~a "\\u{" (number->string i 16) "}") b)
              (write-char c b))]))
     (write-char #\" b)
     (get-output-string b)]))

;; make-wat-symbol-formatter : -> (symbol? -> bytes?)
;;   Quote and encode each symbol once, without retaining names across modules.
(define (make-wat-symbol-formatter)
  (define tokens (make-hasheq))
  (lambda (sym)
    (cond
      [(hash-ref tokens sym #f)]
      [else
       (define token (string->bytes/utf-8 (format-wat-token (symbol->string sym))))
       (hash-set! tokens sym token)
       token])))

;; A custom port write handler may override how integers are printed.
(define default-writer (port-write-handler (open-output-bytes)))

;; write-wat-string : string? output-port? -> void?
;;   Write one WAT string literal using WAT byte/control escapes.
(define (write-wat-string s out)
  (define (write-byte-escape i)
    (display "\\" out)
    (when (< i 16)
      (display "0" out))
    (display (number->string i 16) out))
  (display "\"" out)
  (for ([c (in-string s)])
    (cond
      [(char=? c #\") (display "\\\"" out)]
      [(char=? c #\\) (display "\\\\" out)]
      [else
       (define i (char->integer c))
       (if (or (< i 32) (= i 127))
           (write-byte-escape i)
           (write-char c out))]))
  (display "\"" out))

(define compact-buffer-size (* 32 1024))

;; write-compact-wat : any/c output-port? -> void?
;;   Batch delimiters and encoded tokens in a fixed-size buffer. Drain it
;;   before delegating to the existing literal and custom port writers.
(define (write-compact-wat wat out)
  (define symbol-token (make-wat-symbol-formatter))
  (define decimal?     (eq? (port-write-handler out) default-writer))
  (define buffer       (make-bytes compact-buffer-size))
  (define used         0)

  ;; drain! : -> void?
  ;;   Write the pending prefix without flushing or closing the caller's port.
  (define (drain!)
    (when (positive? used)
      (write-bytes buffer out 0 used)
      (set! used 0)))

  ;; emit-byte : byte? -> void?
  ;;   Append an ASCII delimiter or digit.
  (define (emit-byte b)
    (when (= used compact-buffer-size) (drain!))
    (bytes-set! buffer used b)
    (set! used (add1 used)))

  ;; emit-token : bytes? -> void?
  ;;   Send oversized tokens straight to the port after any preceding bytes.
  (define (emit-token bs)
    (define len (bytes-length bs))
    (when (> (+ used len) compact-buffer-size) (drain!))
    (cond
      [(> len compact-buffer-size) (void (write-bytes bs out))]
      [else
       (bytes-copy! buffer used bs)
       (set! used (+ used len))]))

  ;; write-list : pair? -> void?
  ;;   Emit a folded form, preserving dotted tails.
  (define (write-list xs)
    (emit-byte (char->integer #\())
    (write-one (car xs))
    (let loop ([xs (cdr xs)])
      (cond
        [(null? xs) (emit-byte (char->integer #\)))]
        [(pair? xs)
         (emit-byte (char->integer #\space))
         (write-one (car xs))
         (loop (cdr xs))]
        [else
         (drain!)
         (display " . " out)
         (write-one xs)
         (emit-byte (char->integer #\)))])))

  ;; write-one : any/c -> void?
  ;;   Emit one datum, preserving the distinct escaping rules for string literals.
  (define (write-one v)
    (cond
      [(pair? v)   (write-list v)]
      [(symbol? v) (emit-token (symbol-token v))]
      [(and decimal? (fixnum? v))
       (cond
         [(<= 0 v 9) (emit-byte (+ (char->integer #\0) v))]
         [else (emit-token (string->bytes/utf-8 (number->string v)))])]
      [(syntax? v) (write-one (syntax->datum v))]
      [(string? v) (drain!) (write-wat-string v out)]
      [(null? v)   (drain!) (display "()" out)]
      [else        (drain!) (write v out)]))
  (write-one wat)
  (drain!))

;; rewrite-wat-identifiers-to-port : string? output-port? -> void?
;;   Write WAT text with invalid unquoted identifiers rewritten into quoted form.
(define (rewrite-wat-identifiers-to-port s out)
  (define n (string-length s))

  (define (emit str) (display str out))
  (define (emit-char ch) (write-char ch out))
  (define (ch i) (string-ref s i))
  (define (in-range? i) (< i n))

  (define (delimiter? c)
    (or (char-whitespace? c)
        (char=? c #\()
        (char=? c #\))
        (char=? c #\")
        (char=? c #\;)))

  (let loop ([i 0] [state 'code] [comment-depth 0] [escaped? #f])
    (cond
      [(not (in-range? i))
       (void)]

      [(eq? state 'string)
       (define c (ch i))
       (emit-char c)
       (cond
         [escaped? (loop (add1 i) 'string comment-depth #f)]
         [(char=? c #\\) (loop (add1 i) 'string comment-depth #t)]
         [(char=? c #\") (loop (add1 i) 'code comment-depth #f)]
         [else (loop (add1 i) 'string comment-depth #f)])]

      [(eq? state 'line-comment)
       (define c (ch i))
       (emit-char c)
       (if (char=? c #\newline)
           (loop (add1 i) 'code comment-depth #f)
           (loop (add1 i) 'line-comment comment-depth #f))]

      [(eq? state 'block-comment)
       (cond
         [(and (< (add1 i) n)
               (char=? (ch i) #\()
               (char=? (ch (add1 i)) #\;))
          (emit "(;")
          (loop (+ i 2) 'block-comment (add1 comment-depth) #f)]
         [(and (< (add1 i) n)
               (char=? (ch i) #\;)
               (char=? (ch (add1 i)) #\)))
          (emit ";)")
          (define next-depth (sub1 comment-depth))
          (loop (+ i 2)
                (if (zero? next-depth) 'code 'block-comment)
                next-depth
                #f)]
         [else
          (emit-char (ch i))
          (loop (add1 i) 'block-comment comment-depth #f)])]

      [else ; code
       (cond
         [(and (< (add1 i) n)
               (char=? (ch i) #\;)
               (char=? (ch (add1 i)) #\;))
          (emit ";;")
          (loop (+ i 2) 'line-comment comment-depth #f)]

         [(and (< (add1 i) n)
               (char=? (ch i) #\()
               (char=? (ch (add1 i)) #\;))
          (emit "(;")
          (loop (+ i 2) 'block-comment 1 #f)]

         [(char=? (ch i) #\")
          (emit-char #\")
          (loop (add1 i) 'string comment-depth #f)]

         [(char=? (ch i) #\$)
          (cond
            [(and (< (add1 i) n) (char=? (ch (add1 i)) #\"))
             (emit "$\"")
             (loop (+ i 2) 'string comment-depth #f)]
            [else
             (define j
               (let find-end ([k i])
                 (if (or (not (in-range? k))
                         (delimiter? (ch k)))
                     k
                     (find-end (add1 k)))))
             (emit (format-wat-token (substring s i j)))
             (loop j 'code comment-depth #f)])]

         [else
          (emit-char (ch i))
         (loop (add1 i) 'code comment-depth #f)])])))

;; rewrite-wat-identifiers-from-port : input-port? output-port? -> void?
;;   Stream WAT text while rewriting invalid unquoted identifiers.
(define (rewrite-wat-identifiers-from-port in out)
  (define (emit str) (display str out))
  (define (emit-char ch) (write-char ch out))

  (define (delimiter? c)
    (or (char-whitespace? c)
        (char=? c #\()
        (char=? c #\))
        (char=? c #\")
        (char=? c #\;)))

  (define (peek-next)
    (peek-char in))

  (define (read-next)
    (read-char in))

  (define (emit-dollar-token)
    (define token-out (open-output-string))
    (write-char #\$ token-out)
    (let loop ()
      (define next (peek-next))
      (unless (or (eof-object? next)
                  (delimiter? next))
        (write-char (read-next) token-out)
        (loop)))
    (emit (format-wat-token (get-output-string token-out))))

  (let loop ([state 'code] [comment-depth 0] [escaped? #f])
    (define c (read-next))
    (unless (eof-object? c)
      (case state
        [(string)
         (emit-char c)
         (cond
           [escaped? (loop 'string comment-depth #f)]
           [(char=? c #\\) (loop 'string comment-depth #t)]
           [(char=? c #\") (loop 'code comment-depth #f)]
           [else (loop 'string comment-depth #f)])]
        [(line-comment)
         (emit-char c)
         (if (char=? c #\newline)
             (loop 'code comment-depth #f)
             (loop 'line-comment comment-depth #f))]
        [(block-comment)
         (cond
           [(and (char=? c #\()
                 (let ([next (peek-next)])
                   (and (char? next) (char=? next #\;))))
            (read-next)
            (emit "(;")
            (loop 'block-comment (add1 comment-depth) #f)]
           [(and (char=? c #\;)
                 (let ([next (peek-next)])
                   (and (char? next) (char=? next #\)))))
            (read-next)
            (emit ";)")
            (define next-depth (sub1 comment-depth))
            (loop (if (zero? next-depth) 'code 'block-comment)
                  next-depth
                  #f)]
           [else
            (emit-char c)
            (loop 'block-comment comment-depth #f)])]
        [else
         (cond
           [(and (char=? c #\;)
                 (let ([next (peek-next)])
                   (and (char? next) (char=? next #\;))))
            (read-next)
            (emit ";;")
            (loop 'line-comment comment-depth #f)]
           [(and (char=? c #\()
                 (let ([next (peek-next)])
                   (and (char? next) (char=? next #\;))))
            (read-next)
            (emit "(;")
            (loop 'block-comment 1 #f)]
           [(char=? c #\")
            (emit-char #\")
            (loop 'string comment-depth #f)]
           [(char=? c #\$)
            (define next (peek-next))
            (cond
              [(and (char? next) (char=? next #\"))
               (read-next)
               (emit "$\"")
               (loop 'string comment-depth #f)]
              [else
               (emit-dollar-token)
               (loop 'code comment-depth #f)])]
           [else
            (emit-char c)
            (loop 'code comment-depth #f)])]))))

;; rewrite-wat-identifiers : string? -> string?
;;   Rewrite invalid unquoted WAT identifiers ($...) into quoted form ($"..."),
;;   while preserving strings and comments.
(define (rewrite-wat-identifiers s)
  (define out (open-output-string))
  (rewrite-wat-identifiers-to-port s out)
  (get-output-string out))

(module+ test
  (require rackunit racket/fixnum)

  ;; compact : any/c -> string?
  ;;   Check the writer contract for both standalone values and folded forms.
  (define (compact v)
    (define out (open-output-bytes))
    (check-true (void? (write-compact-wat v out)))
    (bytes->string/utf-8 (get-output-bytes out)))

  (test-case "formatted names are reused only within a single writer"
    (define token (make-wat-symbol-formatter))
    (define id (string->symbol "$non ascii λ"))
    (define encoded (token id))
    (check-true (bytes? encoded))
    (define first (bytes->string/utf-8 encoded))
    (check-equal? first "$\"non ascii λ\"")
    (check-eq? (token id) encoded)
    (check-not-eq? ((make-wat-symbol-formatter) id) encoded)
    (check-equal? (compact id) first)
    (check-equal? (compact (list id (list 'call (datum->syntax #f id)) id))
                  "($\"non ascii λ\" (call $\"non ascii λ\") $\"non ascii λ\")"))

  (test-case "compact integers match write across digit and fixnum boundaries"
    (define values
      (list (most-negative-fixnum) -100 -10 -1 0 1 9 10 99 100
            (most-positive-fixnum) (expt 2 80) -0.0 +inf.0 +nan.0))
    (check-equal? (compact values) (format "~s" values))
    (check-equal? (compact (datum->syntax #f -17)) "-17"))

  (test-case "a custom write handler still receives integer literals"
    (define out (open-output-bytes))
    (port-write-handler out (lambda (x p) (fprintf p "<~a>" x)))
    (write-compact-wat '(i32.const 0 -12) out)
    (check-equal? (get-output-bytes out) #"(i32.const <0> <-12>)"))

  (test-case "delimiters, oversized tokens and direct writes stay in order"
    (for ([delta '(-3 -2 -1 0 1 2 3 32769)])
      (define token (make-string (+ compact-buffer-size delta) #\x))
      (define id (string->symbol token))
      (check-equal? (compact (list id id "a\n" -17 +inf.0 '() (cons id 'tail)))
                    (string-append "(" token " " token " \"a\\0a\" -17 +inf.0 () ("
                                   token " . tail))"))))

  (test-case "buffer boundaries count encoded bytes, including quoted names"
    (for ([delta '(-1 0 1)])
      (define name (make-string (+ (quotient compact-buffer-size 2) delta) #\λ))
      (define id (string->symbol (string-append "$" name)))
      (define out (open-output-string))
      (display "prefix" out)
      (write-compact-wat (list id 9) out)
      (write-compact-wat 'end out)
      (check-equal? (get-output-string out)
                    (string-append "prefix($\"" name "\" 9)end"))))

  (test-case "short writes on a custom port preserve all buffered bytes"
    (define sink (open-output-bytes))
    (define out
      (make-output-port 'short always-evt
                        (lambda (bs start end _non-block? _breakable?)
                          (write-bytes bs sink start (min end (+ start 113))))
                        void))
    (define name (make-string (add1 compact-buffer-size) #\x))
    (write-compact-wat (list 'a (string->symbol name) 'b) out)
    (check-equal? (get-output-bytes sink) (string->bytes/utf-8 (string-append "(a " name " b)"))))

  (test-case "cached symbols retain identifier escapes and literal strings retain byte escapes"
    (define name "$x\"\\\t\u007f")
    (define id (string->uninterned-symbol name))
    (define quoted "$\"x\\\"\\\\\\u{9}\\u{7f}\"")
    (check-equal? (compact (list id name id))
                  (string-append "(" quoted " \"$x\\\"\\\\\\09\\7f\" " quoted ")"))
    (check-equal? (compact '$) "$\"\"")
    (check-equal? (compact '($ok () ($ok . $ok))) "($ok () ($ok . $ok))"))

  (test-case "text and stream rewriting agree on identifier boundaries"
    (define source "(func $a[1] $a[1] $λ $ok $ (data \"$a[1]\") (; $a[1] ;) $\"passed through\")")
    (define expected "(func $\"a[1]\" $\"a[1]\" $\"λ\" $ok $\"\" (data \"$a[1]\") (; $a[1] ;) $\"passed through\")")
    (define out (open-output-string))
    (rewrite-wat-identifiers-from-port (open-input-string source) out)
    (check-equal? (get-output-string out) expected)
    (check-equal? (rewrite-wat-identifiers source) expected))

  (check-equal? (rewrite-wat-identifiers "(func $ok)")
                "(func $ok)")
  (check-equal? (rewrite-wat-identifiers "(func $bad/name[0])")
                "(func $\"bad/name[0]\")")
  (check-equal? (rewrite-wat-identifiers "(func $\"already quoted\")")
                "(func $\"already quoted\")")
  (check-equal? (rewrite-wat-identifiers "(data \"keep $bad[name]\")")
                "(data \"keep $bad[name]\")")
  (check-equal? (rewrite-wat-identifiers ";; keep $bad[name]\n(func $x)")
                ";; keep $bad[name]\n(func $x)")
  (define out (open-output-string))
  (rewrite-wat-identifiers-to-port "(global $bad{name} i32)" out)
  (check-equal? (get-output-string out)
                "(global $\"bad{name}\" i32)")
  (define out/stream (open-output-string))
  (rewrite-wat-identifiers-from-port
   (open-input-string "(global $bad{name} i32)")
   out/stream)
  (check-equal? (get-output-string out/stream)
                "(global $\"bad{name}\" i32)")
  (define out/compact (open-output-string))
  (write-compact-wat
   `(module (func ,(string->symbol "$bad{name}") (result i32) (i32.const 1)))
   out/compact)
  (check-equal? (get-output-string out/compact)
                "(module (func $\"bad{name}\" (result i32) (i32.const 1)))")
  (define out/compact-string (open-output-string))
  (write-compact-wat
   '(data $ok "keep $bad[name]")
   out/compact-string)
  (check-equal? (get-output-string out/compact-string)
                "(data $ok \"keep $bad[name]\")")
  (define out/compact-control-string (open-output-string))
  (write-compact-wat
   (list 'data '$ok (string #\nul #\tab #\" #\\))
   out/compact-control-string)
  (check-equal? (get-output-string out/compact-control-string)
                "(data $ok \"\\00\\09\\\"\\\\\")"))
