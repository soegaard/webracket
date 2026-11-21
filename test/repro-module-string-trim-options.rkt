#lang webracket/base

(require (only-in racket/string string-trim))

;; check-trim : any/c any/c symbol? -> void?
;;   Preserve the ignored-separator repro alongside explicit keyword cases.
(define (check-trim actual expected who)
  (unless (equal? actual expected)
    (error who "expected ~s, got ~s" expected actual)))

(check-trim (string-trim "xxxxSavexxxx" "xx") "xxSavexx" 'literal-separator)
(check-trim (string-trim "xxxxSavexxxx" "xx" #:repeat? #t) "Save" 'repeat)
(check-trim (string-trim "xxSavexx" "xx" #:left? #f) "xxSave" 'right-only)
(check-trim (string-trim "xxSavexx" "xx" #:right? #f) "Savexx" 'left-only)
(check-trim (string-trim "xxSavexx" "xx" #:left? #f #:right? #f)
            "xxSavexx" 'neither-side)
(js-log "string-trim-options-ok")
