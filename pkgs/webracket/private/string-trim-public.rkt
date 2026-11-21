#lang racket/base

(require (only-in racket/unsafe/undefined [unsafe-undefined omitted-separator]))

(provide string-trim string-trim/raw)

;; The default separator is Racket's regexp whitespace, not char-whitespace?.
(define default-left-pattern  #px"^\\s+")
(define default-right-pattern #px"\\s+$")

;; trim-patterns : (or/c string? regexp? unsafe-undefined?) any/c -> (values regexp? regexp?)
;;   Construct anchored separators using racket/string's grouping and repetition rules.
(define (trim-patterns sep repeat?)
  (cond
    [(eq? sep omitted-separator)
     (values default-left-pattern default-right-pattern)]
    [else
     (define pattern
       (cond
         [(string? sep) (regexp-quote sep)]
         [(regexp? sep) (string-append "(?:" (object-name sep) ")")]
         [else (raise-argument-error 'string-trim "(or/c string? regexp?)" sep)]))
     (define repeated-pattern
       (if repeat? (string-append "(?:" pattern ")+") pattern))
     (define compile-pattern (if (pregexp? sep) pregexp regexp))
     ;; Validate the unanchored pattern first, as Racket does. In particular,
     ;; repeating an empty match must report the same regexp construction error.
     (compile-pattern repeated-pattern)
     (values (compile-pattern (string-append "^" repeated-pattern))
             (compile-pattern (string-append repeated-pattern "$")))]))

;; string-trim/raw : any/c any/c any/c string? (or/c string? regexp? unsafe-undefined?) -> string?
;;   Adapt the host keyword helper's order and match both ends of the original string.
(define (string-trim/raw left? repeat? right? str sep)
  ;; left?, repeat?, right? are truth values; str is a string; sep is a separator
  ;; or the host's omitted-argument sentinel. The adapter itself has fixed arity.
  (define-values (left-pattern right-pattern) (trim-patterns sep repeat?))
  (unless (string? str)
    (raise-argument-error 'string-trim "string?" str))
  (define left-match  (and left?  (regexp-match-positions left-pattern str)))
  (define right-match (and right? (regexp-match-positions right-pattern str)))
  (define left-end
    (and left-match (positive? (cdar left-match)) (cdar left-match)))
  (define right-start
    (and right-match (< (caar right-match) (string-length str)) (caar right-match)))
  (cond
    [(and left-end right-start) (substring str left-end (max left-end right-start))]
    [left-end                  (substring str left-end)]
    [right-start               (substring str 0 right-start)]
    [else                      str]))

;; string-trim : string? [separator] #:left? any/c #:right? any/c #:repeat? any/c -> string?
;;   Expose one or two positional arguments and the three optional public keywords.
;;   Separator defaults to whitespace; left?/right? default to #t, repeat? to #f.
;; An ordinary keyword definition lets export slicing discard the unused
;; procedure and its regexp helpers without treating wrapper calls as startup
;; effects. The stable raw export remains separate from generated helpers.
(define (string-trim str [sep omitted-separator]
                     #:left? [left? #t] #:right? [right? #t] #:repeat? [repeat? #f])
  ;; str: string?; sep: optional string? or regexp?; flags: arbitrary truth values.
  (string-trim/raw left? repeat? right? str sep))
