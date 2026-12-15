;; Henry Baker's sharing cons from the public-domain Sboyer variant.
;; The driver supplies the remaining definitions from nboyer.sch.

;; scons : any/c any/c pair? -> pair?
;;   Keep the original pair when neither field changed during rewriting.
(define (scons x y original)
  (if (and (eq? x (car original)) (eq? y (cdr original)))
      original
      (cons x y)))

;; rewrite : any/c -> any/c
;;   Rewrite the arguments before applying the lemmas for this head.
(define (rewrite term)
  (set! rewrite-count (+ rewrite-count 1))
  (if (pair? term)
      (rewrite-with-lemmas (scons (car term) (rewrite-args (cdr term)) term)
                           (get-lemmas (car term)))
      term))

;; rewrite-args : list? -> list?
;;   Share every unchanged argument suffix with the input.
(define (rewrite-args xs)
  (if (null? xs)
      '()
      (scons (rewrite (car xs)) (rewrite-args (cdr xs)) xs)))
