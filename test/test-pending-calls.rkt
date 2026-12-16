(let ()
  ;; One pending application of walk(k-1, _) per step. At k=1 each
  ;; application adds two. At k=2, each maps the result r to 2r+1.
  (define (walk k n)
    (cond
      [(zero? k) (+ n 2)]
      [(zero? n) 1]
      [else (walk (- k 1) (walk k (- n 1)))]))

  (list
   (list "empty run" (= (walk 0 7) 9))
   (list "deep uniform run" (= (walk 1 100000) 200001))
   (list "different saved arguments resume in order" (= (walk 2 5) 63))))
