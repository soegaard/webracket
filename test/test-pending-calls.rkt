(let ()
  ;; One pending application of walk(k-1, _) per step. At k=1 each
  ;; application adds two. At k=2, each maps the result r to 2r+1.
  (define (walk k n)
    (cond
      [(zero? k) (+ n 2)]
      [(zero? n) 1]
      [else (walk (- k 1) (walk k (- n 1)))]))

  ;; Test both orders of numeric equality and the generic fallback.
  (define (step k n)
    (cond
      [(= k 0) (+ n 2)]
      [(= 0 n) 1]
      [else (step (- k 1) (step k (- n 1)))]))

  (list
   (list "exact zero on either side" (= (step 2 5) 63))
   (list "negative flonum zero" (= (step -0.0 0) 2))
   (list "flonum countdown" (= (step 1 4.0) 9))
   (list "non-numeric immediate raises a contract error"
         (with-handlers ([exn:fail:contract? (lambda (e) #t)])
           (step #f 0)
           #f))
   (list "empty run" (= (walk 0 7) 9))
   (list "deep uniform run" (= (walk 1 100000) 200001))
   (list "different saved arguments resume in order" (= (walk 2 5) 63))))
