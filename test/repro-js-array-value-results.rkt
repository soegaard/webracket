#lang webracket/base

(require js/array
         (only-in webracket/unsafe/array
                  js-array-find js-array-find-last
                  js-array-reduce js-array-reduce-right)
         (only-in webracket/unsafe/standard js-eval))

;; check-equal : any/c any/c symbol? -> void?
;;   Verify that a JavaScript value survives the Array FFI result conversion.
(define (check-equal actual expected who)
  (unless (equal? actual expected)
    (error who "expected ~s, got ~s" expected actual)))

;; Minimal repro: the array itself was correct, but both accessors returned 0.
(define numbers (array-of 1 2 3))
(check-equal (array->vector numbers) #(1 2 3) 'array-contents)
(check-equal (array-ref numbers 1) 2 'array-ref)
(check-equal (array-at numbers 1) 2 'array-at)
(check-equal (array-at numbers -1) 3 'array-at-negative)
(check-equal (array-at numbers 20) (void) 'array-at-missing)

(define mixed (array-of "text" #f #t #(1 2)))
(check-equal (array-ref mixed 0) "text" 'array-string)
(check-equal (array-ref mixed 1) #f 'array-false)
(check-equal (array-ref mixed 2) #t 'array-true)
(check-equal (array-ref mixed 3) #(1 2) 'array-vector)
(check-equal (array-pop mixed) #(1 2) 'array-pop)
(check-equal (array-shift mixed) "text" 'array-shift)
(check-equal (array-pop (array-of)) (void) 'array-pop-empty)
(check-equal (array-shift (array-of)) (void) 'array-shift-empty)

(define greater-than-one (js-eval "(x => x > 1)"))
(define never (js-eval "(() => false)"))
(define add (js-eval "((a, b) => a + b)"))
(check-equal (js-array-find (array-raw numbers) greater-than-one (void)) 2 'array-find)
(check-equal (js-array-find-last (array-raw numbers) greater-than-one (void)) 3 'array-find-last)
(check-equal (js-array-find (array-raw numbers) never (void)) (void) 'array-find-missing)
(check-equal (js-array-reduce (array-raw numbers) add (void)) 6 'array-reduce)
(check-equal (js-array-reduce (array-raw numbers) add 10) 16 'array-reduce-initial)
(check-equal (js-array-reduce-right (array-raw numbers) add (void)) 6 'array-reduce-right)
(check-equal (js-array-reduce-right (array-raw numbers) add "") "321" 'array-reduce-right-string)
(js-log "array-value-results-ok")
