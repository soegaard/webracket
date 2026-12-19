;; Character input through the public primitives on the generated Wasm runtime.

;; contract-error? : (-> any) -> boolean?
;;   Check that argument validation rejects the call.
(define (contract-error? thunk)
  (with-handlers ([exn:fail:contract? (lambda (_) #t)]) (thunk) #f))

;; closed-error? : (-> any) -> boolean?
;;   Check that a valid character operation still reports a closed port.
(define (closed-error? thunk)
  (with-handlers ([exn:fail? (lambda (e) (string-contains? (exn-message e) "closed"))])
    (thunk)
    #f))

(list
 (list "special arguments evaluated once in order, callback unused on ordinary input"
       (let ([p (open-input-string "ab")] [seen '()])
         ;; record : any/c any/c -> any/c
         ;;   Record the argument evaluation and return its value.
         (define (record n v)
           (set! seen (cons n seen))
           v)
         ;; wrap : any/c -> any/c
         ;;   Make an unexpected special-value call observable.
         (define (wrap x) (record 'called x))
         (and (eqv? (peek-char-or-special (record 1 p) (record 2 0)
                                          (record 3 'special) (record 4 'source))
                    #\a)
              (eqv? (read-char-or-special (record 5 p) (record 6 wrap) (record 7 'source))
                    #\a)
              (eqv? (read-char-or-special p (case-lambda [(x) x] [(x y) y])) #\b)
              (eof-object? (peek-char-or-special p 0 'special))
              (eof-object? (read-char-or-special p wrap))
              (equal? seen '(7 6 5 4 3 2 1)))))
 (list "invalid special arguments leave the input untouched"
       (let ([p (open-input-string "xy")])
         (and (contract-error? (lambda () (read-char-or-special p (lambda () 0))))
              (contract-error? (lambda () (read-char-or-special p (lambda (x y) x))))
              (contract-error? (lambda () (peek-char-or-special p 0 42)))
              (contract-error? (lambda () (peek-char-or-special p -1 'special)))
              (eqv? (peek-char-or-special p 1 'special) #\y)
              (eqv? (read-char p) #\x))))
 (list "special wrappers preserve closed-port checks and error order"
       (let ([p (open-input-string "x")])
         (close-input-port p)
         (and (contract-error? (lambda () (read-char-or-special p (lambda () 0))))
              (closed-error? (lambda () (peek-char-or-special p 0 'special)))
              (closed-error? (lambda () (read-char-or-special p (lambda (x) x)))))))
 (list "proxy input still uses the general character operations"
       (let* ([data (open-input-string "x")]
              [p (make-input-port 'proxy data data (lambda () (void)))])
         (and (eqv? (peek-char-or-special p 0 'special) #\x)
              (eqv? (read-char-or-special p (lambda (x) x)) #\x)
              (eof-object? (read-char data))))))
