;; scheduler : positive-integer? positive-integer? -> natural?
;;   Run a round-robin queue. Each task publishes its next continuation
;;   before returning its output. Hash the outputs in dispatch order.
(define (scheduler width rounds)
  (define queue (make-vector width))
  ;; task : natural? natural? -> procedure?
  ;;   Capture a slot and its private state for the next turn.
  (define (task id state)
    (lambda ()
      (let ([next (modulo (+ (* 17 state) id 1) 251)])
        (vector-set! queue id (task id next))
        next)))
  (do ([i 0 (+ i 1)]) ((= i width))
    (vector-set! queue i (task i i)))
  (let run ([left rounds] [i 0] [hash 0])
    (cond
      [(zero? left) hash]
      [(= i width) (run (- left 1) 0 hash)]
      [else
       (let ([value ((vector-ref queue i))])
         (run left (+ i 1) (modulo (+ (* 31 hash) value) 65521)))])))
