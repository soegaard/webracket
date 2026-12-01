#lang racket/base

(require (only-in webracket/private/string-trim-public [string-trim public-string-trim])
         (only-in racket/unsafe/undefined [unsafe-undefined omitted-separator]))

(provide non-empty-string?
         string-append*
         string-contains?
         string-find
         string-join
         string-join/raw
         string-normalize-spaces
         string-prefix?
         string-replace
         string-split
         string-split/raw
         string-suffix?
         string-trim)

;; A small contract-free `racket/string` substitute for Goal 1 module
;; programs. Most operations are compiler/runtime primitives. Keep the
;; high-volume string assembly operations routed to their iterative Wasm
;; implementations rather than expanding `(apply string-append ...)` into a
;; recursive application chain.

;; string-append* : (or/c (listof string?) string? ... string?) -> string?
;;   Append a list of strings or a variadic sequence of strings.
;;
;; The compiler recognizes this public alias as runtime-preferred, so compiled
;; calls go directly to the iterative Wasm primitive. This host definition
;; preserves the provider's ordinary Racket behavior and export shape.
(define string-append*
  (case-lambda
    [(strings) (apply string-append strings)]
    [strings (apply string-append strings)]))

;; non-empty-string? : any/c -> boolean?
;;   Recognize strings with positive length.
(define (non-empty-string? v)
  (and (string? v)
       (positive? (string-length v))))

;; string-prefix? : string? string? -> boolean?
;;   Check whether str starts with prefix.
(define (string-prefix? str prefix)
  (and (<= (string-length prefix) (string-length str))
       (string=? (substring str 0 (string-length prefix)) prefix)))

;; string-suffix? : string? string? -> boolean?
;;   Check whether str ends with suffix.
(define (string-suffix? str suffix)
  (define len (string-length str))
  (define suffix-len (string-length suffix))
  (and (<= suffix-len len)
       (string=? (substring str (- len suffix-len) len) suffix)))

;; string-find : string? string? [exact-nonnegative-integer?] -> (or/c exact-nonnegative-integer? #f)
;;   Return the first index where needle occurs in str.
(define string-find
  (case-lambda
    [(str needle) (string-find str needle 0)]
    [(str needle start)
     (define str-len (string-length str))
     (define needle-len (string-length needle))
     (let loop ([i start])
       (cond
         [(> (+ i needle-len) str-len) #f]
         [(string=? (substring str i (+ i needle-len)) needle) i]
         [else (loop (add1 i))]))]))

;; string-contains? : string? string? -> boolean?
;;   Report containment; string-find supplies the index-returning operation.
(define (string-contains? str needle)
  (and (string-find str needle) #t))

;; string-replace : string? string? string? -> string?
;;   Replace all non-overlapping occurrences of from with to.
(define string-replace
  (case-lambda
    [(str from to) (string-replace str from to #t)]
    [(str from to _all?)
     (if (string=? from "")
         str
         (let ([from-len (string-length from)])
           (let loop ([start 0] [acc ""])
             (define i (string-find str from start))
             (if i
                 (loop (+ i from-len)
                       (string-append acc (substring str start i) to))
                 (string-append acc
                                (substring str start (string-length str)))))))]))

;; string-trim : string? [separator] #:left? any/c #:right? any/c #:repeat? any/c -> string?
;;   Use the public adapter, keeping the host's internal helper a separate binding.
(define string-trim public-string-trim)

;; split-whitespace : string? -> (listof string?)
;;   Split a string on runs of whitespace.
(define (split-whitespace str)
  (let loop ([i 0] [current ""] [parts '()])
    (cond
      [(= i (string-length str))
       (reverse (if (string=? current "") parts (cons current parts)))]
      [(char-whitespace? (string-ref str i))
       (loop (add1 i) "" (if (string=? current "") parts (cons current parts)))]
      [else
       (loop (add1 i)
             (string-append current (string (string-ref str i)))
             parts)])))

;; split-string : string? string? -> (listof string?)
;;   Split str on a literal separator.
(define (split-string str sep)
  (cond
    [(string=? sep "") (for/list ([ch (in-string str)]) (string ch))]
    [else
     (define sep-len (string-length sep))
     (let loop ([start 0] [parts '()])
       (define i (string-find str sep start))
       (if i
           (loop (+ i sep-len) (cons (substring str start i) parts))
           (reverse (cons (substring str start (string-length str)) parts))))]))

;; string-split : string? [string?] -> (listof string?)
;;   Split on whitespace by default, or on a literal string separator.
(define string-split
  (case-lambda
    [(str) (split-whitespace str)]
    [(str sep) (split-string str sep)]
    [(str sep _repeat?) (string-split str sep)]
    [(str sep _repeat? _trim?) (string-split str sep)]))

;; string-split/raw : any/c any/c string? (or/c string? unsafe-undefined?) -> (listof string?)
;;   Adapt the host's private keyword worker without confusing it with the public procedure.
;;   repeat? and trim? are truth values; str is the input and sep is a literal
;;   separator or the host's omitted-argument sentinel. Regexp separators remain
;;   outside this provider's supported subset, as for the bootstrap primitive.
(define (string-split/raw repeat? trim? str sep)
  (unless (string? str)
    (raise-argument-error 'string-split "string?" str))
  (cond
    [(eq? sep omitted-separator) (split-default-whitespace str trim?)]
    [else (split-literal-options str sep trim? repeat?)]))

;; split-literal-options : string? string? any/c any/c -> (listof string?)
;;   Split literal separators with the host worker's trimming and repetition rules.
(define (split-literal-options str sep trim? repeat?)
  (unless (string? sep)
    (raise-argument-error 'string-split "string?" sep))
  (define len (string-length str))
  (define width (string-length sep))
  ;; match-at? : exact-integer? -> boolean?
  ;;   Check a separator without reading outside the original string.
  (define (match-at? i)
    (and (<= 0 i) (<= (+ i width) len)
         (string=? (substring str i (+ i width)) sep)))
  (cond
    [(zero? width)
     (when repeat?
       (raise-arguments-error 'string-split "repeated separator must not be empty"))
     (cons "" (append (for/list ([ch (in-string str)]) (string ch)) '("")))]
    [else
     (define start
       (if (and trim? (match-at? 0))
           (let loop ([i width])
             (if (and repeat? (match-at? i)) (loop (+ i width)) i))
           0))
     (define end
       (max start
            (if (and trim? (match-at? (- len width)))
                (let loop ([i (- len width)])
                  (if (and repeat? (match-at? (- i width))) (loop (- i width)) i))
                len)))
     (if (= start end)
         '()
         (let loop ([pos start] [parts '()])
           (define next (string-find str sep pos))
           (cond
             [(and next (<= (+ next width) end))
              (define after
                (let skip ([i (+ next width)])
                  (if (and repeat? (<= (+ i width) end) (match-at? i))
                      (skip (+ i width))
                      i)))
              (loop after (cons (substring str pos next) parts))]
             [else (reverse (cons (substring str pos end) parts))])))]))

;; split-default-whitespace : string? any/c -> (listof string?)
;;   Split runs of Racket's default ASCII whitespace, retaining ends when requested.
(define (split-default-whitespace str trim?)
  (define len (string-length str))
  ;; space-at? : exact-nonnegative-integer? -> any/c
  ;;   Recognize the five characters matched by the host's default separator.
  (define (space-at? i)
    (memv (string-ref str i) '(#\space #\tab #\newline #\return #\page)))
  (let loop ([start 0] [i 0] [parts '()])
    (cond
      [(= i len)
       (define last-part (substring str start len))
       (reverse (if (or (zero? len) (and trim? (= start len)))
                    parts
                    (cons last-part parts)))]
      [(space-at? i)
       (define next
         (let skip ([j (add1 i)])
           (if (and (< j len) (space-at? j)) (skip (add1 j)) j)))
       (loop next next
             (if (and trim? (zero? i))
                 parts
                 (cons (substring str start i) parts)))]
      [else (loop start (add1 i) parts)])))

;; string-normalize-spaces : string? -> string?
;;   Collapse whitespace runs to single spaces after trimming.
(define string-normalize-spaces
  (case-lambda
    [(str) (string-join (string-split str) " ")]
    [(str _sep) (string-normalize-spaces str)]
    [(str _sep _replacement) (string-normalize-spaces str)]))

;; string-join/raw : any/c any/c any/c (listof string?) string? -> string?
;;   Adapt the host worker's keyword-first order independently of the public join.
;;   after-last and before-first may be the host's omitted-argument sentinel;
;;   before-last defaults to sep when omitted and separates the final element.
(define (string-join/raw after-last before-first before-last strings sep)
  (unless (and (list? strings) (andmap string? strings))
    (raise-argument-error 'string-join "(listof string?)" strings))
  (unless (or (string? before-first) (eq? before-first omitted-separator))
    (raise-argument-error 'string-join "string?" before-first))
  (unless (string? sep)
    (raise-argument-error 'string-join "string?" sep))
  (unless (or (string? after-last) (eq? after-last omitted-separator))
    (raise-argument-error 'string-join "string?" after-last))
  (define final-separator
    (if (eq? before-last omitted-separator) sep before-last))
  (define pieces
    (if (null? strings)
        '()
        (let loop ([rest (cdr strings)] [acc (list (car strings))])
          (cond
            [(null? rest) (reverse acc)]
            [else (loop (cdr rest)
                        (cons (car rest)
                              (cons (if (null? (cdr rest)) final-separator sep)
                                    acc)))]))))
  (string-append (if (eq? before-first omitted-separator) "" before-first)
                 (apply string-append pieces)
                 (if (eq? after-last omitted-separator) "" after-last)))

;; string-join : (listof string?) [string?] [symbol?] -> string?
;;   Join strings with a separator; before/after modes follow racket/string.
(define string-join
  (case-lambda
    [(strings) (string-join strings " " 'infix)]
    [(strings sep) (string-join strings sep 'infix)]
    [(strings sep mode)
     (cond
       [(null? strings)
        (case mode
          [(infix strict-infix) ""]
          [(prefix suffix) sep]
          [else (raise-argument-error 'string-join
                                      "(or/c 'infix 'strict-infix 'prefix 'suffix)"
                                      mode)])]
       [else
        (define joined
          (let loop ([rest (cdr strings)] [acc (car strings)])
            (if (null? rest)
                acc
                (loop (cdr rest)
                      (string-append acc sep (car rest))))))
        (case mode
          [(infix strict-infix) joined]
          [(prefix) (string-append sep joined)]
          [(suffix) (string-append joined sep)]
          [else (raise-argument-error 'string-join
                                      "(or/c 'infix 'strict-infix 'prefix 'suffix)"
                                      mode)])])]))
