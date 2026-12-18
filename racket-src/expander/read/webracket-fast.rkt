#lang racket/base
;; Local reader helpers. See ../../READER.md before refreshing the upstream files.
(require racket/fixnum
         (for-syntax racket/base))

(provide short-decimal ascii-letter-start? fixed-delimiter?)

;; short-decimal : string? -> (or/c flonum? #f)
;;   Convert [+-]?[0-9]+[.][0-9]+ in decimal-as-inexact double mode.
;;   Return #f to retry the entire token with the general parser.
(define (short-decimal s)
  (define len (string-length s))
  (and (fx<= 3 len) (fx<= len 9)
       (let* ([first (string-ref s 0)]
              [negative? (char=? first #\-)]
              [start (if (or negative? (char=? first #\+)) 1 0)])
         ;; At most seven digits on success, eight while rejecting integers.
         ;; Both accumulators fit even WebRacket's signed 30-bit fixnum range.
         (and (fx<= (fx- len start) 8)
              (let loop ([i start] [n 0] [scale 0])
                ;; Zero scale means no point yet. One means no fraction yet.
                (cond
                  [(fx= i len)
                   (and (fx< 1 scale)
                        (if (and negative? (fx= n 0))
                            -0.0
                            (/ (fx->fl (if negative? (fx- 0 n) n))
                               (fx->fl scale))))]
                  [else
                   (define c (string-ref s i))
                   (define digit (fx- (char->integer c) (char->integer #\0)))
                   (cond
                     [(and (fx<= 0 digit) (fx<= digit 9))
                      (loop (fx+ i 1) (fx+ (fx* n 10) digit) (fx* scale 10))]
                     [(and (char=? c #\.) (fx= scale 0) (fx< start i))
                      (loop (fx+ i 1) n 1)]
                     [else #f])]))))))

;; ascii-letter-start? : string? -> boolean?
;;   Recognize a token that cannot start a base-ten Racket number.
(define (ascii-letter-start? s)
  (and (positive? (string-length s))
       (let ([v (char->integer (string-ref s 0))])
         (or (and (fx<= 97 v) (fx<= v 122))   ; a-z
             (and (fx<= 65 v) (fx<= v 90)))))) ; A-Z

;; ascii-delimiter-table : syntax? -> syntax?
;;   Generate an immutable byte literal from the fixed upstream rules.
(define-syntax (ascii-delimiter-table stx)
  (define entries
    (for/list ([i (in-range 128)])
      (define c (integer->char i))
      (if (or (char-whitespace? c)
              (memv c '(#\( #\) #\[ #\] #\{ #\} #\' #\u0060 #\, #\; #\")))
          1
          0)))
  (datum->syntax stx (bytes->immutable-bytes (list->bytes entries))))

;; fixed-delimiter? : char? -> boolean?
;;   Classify a readtable-resolved character after handling read-cdot.
(define (fixed-delimiter? c)
  (define v (char->integer c))
  (if (fx< v 128)
      (fx= (bytes-ref (ascii-delimiter-table) v) 1)
      (or (char-whitespace? c) (char=? c #\uFEFF))))
