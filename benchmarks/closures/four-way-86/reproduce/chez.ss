(import (chezscheme))
(define names (cdr (command-line)))
;; clock : -> integer
;;   Read the monotonic wall clock in nanoseconds.
(define (clock)
  (let ([t (current-time 'time-monotonic)])
    (+ (* (time-second t) 1000000000) (time-nanosecond t))))
;; build : string -> integer
;;   Include source reading, compilation and serialization.
(define (build name)
  (let ([start (clock)])
    (compile-program (string-append name ".chez.ss") (string-append name ".so"))
    (- (clock) start)))
(build (car names))
(do ([i 0 (+ i 1)]) ((= i (if (getenv "ONCE") 1 3)))
  (let ([k (modulo i (length names))])
    (for-each (lambda (name)
      (guard (e [else (printf "FAIL ~a " name) (display-condition e) (newline)])
        (printf "BUILD ~a ~a~%" name (build name))))
      (append (list-tail names k) (list-head names k)))))
