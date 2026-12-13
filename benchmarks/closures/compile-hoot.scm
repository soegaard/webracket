(use-modules ((hoot compile) #:prefix h:) (srfi srfi-1))

(define names (cdr (command-line)))

;; build : string -> real
;;   Include source reading and Wasm emission, with the compiler already loaded.
(define (build name)
  (let ((start (get-internal-real-time)))
    (h:compile-file (string-append name ".scm") #:output-file (string-append name ".hoot.wasm"))
    (* 1000.0 (/ (- (get-internal-real-time) start) internal-time-units-per-second))))

(call-with-output-file "guile-version.txt"
  (lambda (out) (display (version) out)))
(build (car names))
(call-with-output-file "hoot-builds.txt"
  (lambda (out)
    (do ((i 0 (+ i 1))) ((= i 3))
      (let ((index (modulo i (length names))))
        (for-each (lambda (name)
                    (format out "~a ~a~%" name (build name))
                    (force-output out))
                  (append (drop names index) (take names index))))
      (format #t "Hoot build round ~a complete~%" (+ i 1))
      (force-output))))
