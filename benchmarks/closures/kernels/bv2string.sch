;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Copyright 2007 William D Clinger.
;;
;; Permission to copy this software, in whole or in part, to use this
;; software for any lawful purpose, and to redistribute this software
;; is granted subject to the restriction that all copies made of this
;; software must include this copyright notice in full.
;;
;; I also request that you send me a copy of any improvements that you
;; make to this software so that they may be incorporated within it to
;; the benefit of the Scheme community.
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; byte-roundtrips : natural? -> natural?
;;   Check the R7RS ASCII conversion stress test with a fresh seed per call.
(define (byte-roundtrips count)
  (define seed 1)
  ;; draw : positive-integer? -> natural?
  ;;   Generate a bounded sample using the upstream small-input generator.
  (define (draw bound)
    (set! seed (remainder (+ (* 701 seed) 743483) 524288))
    (remainder (quotient seed 8) bound))
  ;; roundtrip? : positive-integer? -> boolean?
  ;;   Decode, encode, and decode a random bytevector of less than bound bytes.
  (define (roundtrip? bound)
    (define n (draw bound))
    (define data (make-bytes n))
    (let fill ([i 0])
      (cond
        [(= i n)
         (define text (bytes->string/utf-8 data))
         (define encoded (string->bytes/utf-8 text))
         (and (string=? text (bytes->string/utf-8 encoded)) (equal? data encoded))]
        [else
         (bytes-set! data i (draw 128))
         (fill (+ i 1))])))
  (let loop ([left count] [failures (if (roundtrip? 10) 0 1)])
    (if (zero? left)
        failures
        (loop (- left 1) (if (roundtrip? 1000) failures (+ failures 1))))))
