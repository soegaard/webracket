;; kernel : integer? integer? integer? integer? integer? -> procedure?
;;   Capture the five weights of a local filter for the center and its neighbors.
(define (kernel c n e s w)
  (lambda (center north east south west)
    (modulo (+ (* c center) (* n north) (* e east) (* s south) (* w west)) 251)))

;; filters : -> vector?
;;   Assign all 1,024 tuples of five base-four digits to the interior cells.
(define (filters)
  (let ([fs (make-vector 1024)])
    (do ([i 0 (+ i 1)]) ((= i 1024) fs)
      (vector-set! fs i
                   (kernel (quotient i 256) (modulo (quotient i 64) 4)
                           (modulo (quotient i 16) 4) (modulo (quotient i 4) 4)
                           (modulo i 4))))))

;; stencil : natural? -> integer?
;;   Alternate two 34×34 buffers with zero borders and hash the final grid.
(define (stencil passes)
  (define fs (filters))
  ;; position : natural? -> natural?
  ;;   Translate a row-major interior index to the padded grid.
  (define (position i) (+ 35 i (* 2 (quotient i 32))))
  (let ([initial (make-vector 1156 0)])
    (do ([i 0 (+ i 1)]) ((= i 1024))
      (vector-set! initial (position i) (modulo (+ (* i i) 17) 251)))
    (let sweep ([left passes] [src initial] [dst (make-vector 1156 0)])
      (if (= left 0)
          (let digest ([i 0] [h 0])
            (if (= i 1024)
                h
                (digest (+ i 1) (modulo (+ (* 31 h) (vector-ref src (position i))) 65521))))
          (begin
            (do ([i 0 (+ i 1)]) ((= i 1024))
              (let ([p (position i)])
                (vector-set! dst p
                             ((vector-ref fs i)
                              (vector-ref src p) (vector-ref src (- p 34))
                              (vector-ref src (+ p 1)) (vector-ref src (+ p 34))
                              (vector-ref src (- p 1))))))
            (sweep (- left 1) dst src))))))
