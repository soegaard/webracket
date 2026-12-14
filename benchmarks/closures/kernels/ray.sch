;; Racket common/ray, using vectors for points, bounding spheres and hits.

;; point : real? real? real? -> vector?
;;   Construct a point or direction in three dimensions.
(define (point x y z) (vector x y z))

;; point-x : vector? -> real?
;;   Read the horizontal coordinate.
(define (point-x p) (vector-ref p 0))

;; point-y : vector? -> real?
;;   Read the vertical coordinate.
(define (point-y p) (vector-ref p 1))

;; point-z : vector? -> real?
;;   Read the depth coordinate.
(define (point-z p) (vector-ref p 2))

;; scene : vector? real? list? -> vector?
;;   Group children under a bounding sphere, with leaves representing surfaces.
(define (scene c r children) (vector c r children))

;; scene-c : vector? -> vector?
;;   Read the sphere center.
(define (scene-c s) (vector-ref s 0))

;; scene-r : vector? -> real?
;;   Read the sphere radius.
(define (scene-r s) (vector-ref s 1))

;; scene-scenes : vector? -> list?
;;   Return the child spheres in traversal order.
(define (scene-scenes s) (vector-ref s 2))

;; make-hit : real? vector? -> vector?
;;   Pair the nearest distance with the surface normal.
(define (make-hit distance normal) (vector distance normal))

;; hit-l : vector? -> real?
;;   Read the distance along the ray.
(define (hit-l hit) (vector-ref hit 0))

;; hit-n : vector? -> vector?
;;   Read the surface normal.
(define (hit-n hit) (vector-ref hit 1))

;; foldr : procedure? any list? -> any
;;   Visit children in the original right-to-left order.
(define (foldr f base xs)
  (if (null? xs) base (f (car xs) (foldr f base (cdr xs)))))

(define delta (sqrt 1e-15))

(define ss 4.0)
(define orig (point 0.0 0.0 -4.0))

(define (s*v s b)
  (point (* s (point-x b)) (* s (point-y b)) (* s (point-z b))))

(define (v+v a b)
  (point (+ (point-x a) (point-x b))
         (+ (point-y a) (point-y b))
         (+ (point-z a) (point-z b))))

(define (v-v a b)
  (point (- (point-x a) (point-x b))
         (- (point-y a) (point-y b))
         (- (point-z a) (point-z b))))

(define (dot a b)
 (+ (* (point-x a) (point-x b))
    (* (point-y a) (point-y b))
    (* (point-z a) (point-z b))))

(define (magnitude r) (sqrt (dot r r)))

(define (unitise r) (s*v (/ 1.0 (magnitude r)) r))

(define (ray-sphere orig dir center radius)
 (let* ((v (v-v center orig))
        (b (dot v dir))
        (disc (+ (- (* b b) (dot v v)) (* radius radius))))
  (if (negative? disc)
      +inf.0
      (let* ((disc (sqrt disc)) (t2 (+ b disc)))
       (if (negative? t2)
           +inf.0
           (let ((t1 (- b disc))) (if (positive? t1) t1 t2)))))))

(define zero (point 0.0 0.0 0.0))

(define (intersect orig dir scene)
 (let aux ((scene scene) (hit (make-hit +inf.0 zero)))
  (let ((l (hit-l hit)))
   (if (null? (scene-scenes scene))
       (let ((l-prime (ray-sphere orig dir (scene-c scene) (scene-r scene))))
        (if (>= l-prime l)
            hit
            (make-hit
             l-prime
             (unitise (v+v orig (v-v (s*v l-prime dir) (scene-c scene)))))))
       (if (>= (ray-sphere orig dir (scene-c scene) (scene-r scene)) l)
           hit
           (foldr aux hit (scene-scenes scene)))))))

(define neg-light (unitise (point 1.0 3.0 -2.0)))

(define (ray-trace orig dir scene)
 (let* ([hit (intersect orig dir scene)] [lam (hit-l hit)] [n (hit-n hit)])
  (if (= lam +inf.0)
      0.0
      (let ([g (dot n neg-light)])
       (if (and (positive? g)
                (= (hit-l (intersect
                           (v+v orig (v+v (s*v lam dir) (s*v delta n)))
                           neg-light
                           scene))
                   +inf.0))
           g
           0.0)))))

(define (create level r c)
 (let ((obj (scene c r '())))
  (if (= level 1)
      obj
      (let* ((r-prime (* 3.0 (/ r (sqrt 12.0))))
             (aux (lambda (x-prime z-prime)
                   (create (- level 1)
                           (* 0.5 r)
                           (v+v c (point x-prime r-prime z-prime)))))
             (objs (list obj
                         (aux (- r-prime) (- r-prime))
                         (aux r-prime (- r-prime))
                         (aux (- r-prime) r-prime)
                         (aux r-prime r-prime))))
       (scene c (* 3.0 r) objs)))))

(define n 16.0)
(define the-scene (create 4 1.0 (point 0.0 -1.0 0.0)))

;; aux : real? real? -> real?
;;   Offset a sample inside one pixel and center the image.
(define (aux x d) (+ (- x (/ n 2.0)) (/ d ss)))

;; pixel : real? real? -> real?
;;   Average a four-by-four grid of shadow-tested rays.
(define (pixel x y)
  (let loop ((dx 0.0) (dy 0.0) (sum 0.0))
    (cond ((= dx ss) (round (* 255.0 (/ sum (* ss ss)))))
          ((= dy ss) (loop (+ dx 1.0) 0.0 sum))
          (else
           (let ((dir (point (aux x dx) (aux (- (- n 1.0) y) dy) n)))
             (loop dx (+ dy 1.0) (+ sum (ray-trace orig (unitise dir) the-scene))))))))

;; render : -> real?
;;   Weight the quantized pixels by position to detect orientation errors.
(define (render)
  (let loop ((x 0.0) (y 0.0) (sum 0.0))
    (cond ((= y n) sum)
          ((= x n) (loop 0.0 (+ y 1.0) sum))
          (else (loop (+ x 1.0) y (+ sum (* (+ 1.0 x (* n y)) (pixel x y))))))))
