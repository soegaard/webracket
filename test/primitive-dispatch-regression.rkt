#lang racket

(require rackunit racket/runtime-path)
(provide check-program!)

(define-runtime-path repo "..")
(define-runtime-path local-root "../local")

(define racket-exe (find-system-path 'exec-file))
(define node (find-executable-path "node"))

(define source
  #<<RKT
(define (probe name thunk)
  (catch exn:fail?
         (lambda (e) (displayln (list name 'raised (exn-message e))))
         (lambda () (displayln (list name (thunk))))))

(define (arity-rejected? thunk)
  (catch exn:fail:contract:arity? (lambda (_) #t) (lambda () (thunk) #f)))
(define (variable-rejected? thunk)
  (catch exn:fail:contract:variable? (lambda (_) #t) (lambda () (thunk) #f)))

(probe 'module-path-index-split
       (lambda ()
         (call-with-values
           (lambda () (apply module-path-index-split (list (module-path-index-join 'sample #f))))
           list)))
(probe 'unsafe-struct-set!
       (lambda ()
         (define p (make-prefab-struct '(dispatch-cell 1 (0 #f) #(0)) 7))
         (apply unsafe-struct-set! (list p 0 42))
         (unsafe-struct-ref p 0)))
(probe 'check-range-generic
       (lambda () (void? (apply check-range-generic '(probe 1 9 2)))))
(probe 'make-inspector
       (lambda ()
         (list (apply make-inspector '()) (apply make-inspector '(#f))
               (catch exn:fail:contract? (lambda (_) #t)
                      (lambda () (apply make-inspector '(invalid)) #f)))))
(probe 'struct->list
       (lambda ()
         (define p (make-prefab-struct 'dispatch-point 7 9))
         (list (apply struct->list (list p)) (apply struct->list (list p 'error)))))
(probe 'struct->vector
       (lambda ()
         (define p (make-prefab-struct 'dispatch-point 7 9))
         (list (vector->list (apply struct->vector (list p)))
               (vector->list (apply struct->vector (list p 'opaque))))))
(probe 'floating-point-bytes->real
       (lambda ()
         (define bs (real->floating-point-bytes 0.5 8 #f))
         (list (apply floating-point-bytes->real (list bs))
               (apply floating-point-bytes->real (list bs #f))
               (apply floating-point-bytes->real (list bs #f 0))
               (apply floating-point-bytes->real (list bs #f 0 8)))))
(probe 'recompile-linklet
       (lambda ()
         (list (apply recompile-linklet '(original))
               (call-with-values (lambda () (apply recompile-linklet '(original #f (key)))) list))))

(probe 'fx-/wraparound
       (lambda ()
         (list (apply fx-/wraparound '(7)) (apply fx-/wraparound '(7 3))
               (arity-rejected? (lambda () (apply fx-/wraparound '(7 3 1)))))))
(probe 'unsafe-fx-/wraparound
       (lambda ()
         (define seen '())
         (define (operand n) (set! seen (cons n seen)) n)
         (list (apply unsafe-fx-/wraparound '(7)) (apply unsafe-fx-/wraparound '(7 3))
               (arity-rejected? (lambda () (unsafe-fx-/wraparound (operand 7) (operand 3) (operand 1))))
               (reverse seen))))
(probe 'instance-variable-value
       (lambda ()
         (define inst (make-instance 'probe))
         (instance-set-variable-value! inst 'x 7)
         (list (apply instance-variable-value (list inst 'x))
               (apply instance-variable-value (list inst 'absent (lambda () 9)))
               (arity-rejected? (lambda () (apply instance-variable-value (list inst 'x #f #f)))))))
(probe 'instance-set-variable-value!
       (lambda ()
         (define inst (make-instance 'probe))
         (apply instance-set-variable-value! (list inst 'x 7))
         (apply instance-set-variable-value! (list inst 'x 9 #f))
         (list (instance-variable-value inst 'x)
               (arity-rejected? (lambda () (apply instance-set-variable-value! (list inst 'x 11 #f #f)))))))

(probe 'namespace-set-variable-value!
       (lambda ()
         (define ns (make-empty-namespace))
         (define explicit? (void? (apply namespace-set-variable-value! (list 'x 42 #f ns))))
         (parameterize ([current-namespace ns])
           (list explicit?
                 (void? (apply namespace-set-variable-value! '(default 17)))
                 (void? (namespace-set-variable-value! 'mapped 21 #t))
                 (void? (apply namespace-set-variable-value! (list 'x 24 #f ns #t)))
                 (variable-rejected? (lambda () (apply namespace-set-variable-value! '(x 0))))))))
(probe 'namespace-undefine-variable!
       (lambda ()
         (define ns (make-empty-namespace))
         (parameterize ([current-namespace ns])
           (apply namespace-set-variable-value! (list 'explicit 4 #f ns #t))
           (apply namespace-set-variable-value! (list 'default 5 #f ns #t))
           (list (void? (apply namespace-undefine-variable! (list 'explicit ns)))
                 (void? (apply namespace-undefine-variable! '(default)))
                 (void? (namespace-set-variable-value! 'explicit 7))
                 (void? (namespace-set-variable-value! 'default 9))))))

(define (bitwise-calls proc)
  (list (apply proc '()) (apply proc '(7)) (apply proc '(6 3 5))))
(probe 'unsafe-fxand (lambda () (bitwise-calls unsafe-fxand)))
(probe 'unsafe-fxior (lambda () (bitwise-calls unsafe-fxior)))
(probe 'unsafe-fxxor (lambda () (bitwise-calls unsafe-fxxor)))
(probe 'unsafe-flmin (lambda () (list (apply unsafe-flmin '(2.0)) (apply unsafe-flmin '(3.0 1.0 2.0)))))
(probe 'unsafe-flmax (lambda () (list (apply unsafe-flmax '(2.0)) (apply unsafe-flmax '(3.0 1.0 2.0)))))
(probe 'unsafe-fl/
       (lambda ()
         (list (apply unsafe-fl/ '(4.0)) (apply unsafe-fl/ '(12.0 3.0)) (apply unsafe-fl/ '(24.0 3.0 2.0))
               (= (unsafe-fl/ -0.0) -inf.0) (unsafe-fl/ 12.0 3.0)
               (arity-rejected? (lambda () (apply unsafe-fl/ '()))))))
(probe 'unsafe-fx< (lambda () (list (apply unsafe-fx< '(1)) (apply unsafe-fx< '(1 2 3)) (apply unsafe-fx< '(1 3 2)))))
(probe 'unsafe-fx<= (lambda () (list (apply unsafe-fx<= '(1)) (apply unsafe-fx<= '(1 1 3)) (apply unsafe-fx<= '(1 3 2)))))
(probe 'unsafe-fx= (lambda () (list (apply unsafe-fx= '(1)) (apply unsafe-fx= '(1 1 1)) (apply unsafe-fx= '(1 1 2)))))
(probe 'unsafe-fx> (lambda () (list (apply unsafe-fx> '(1)) (apply unsafe-fx> '(3 2 1)) (apply unsafe-fx> '(3 1 2)))))
(probe 'unsafe-fx>= (lambda () (list (apply unsafe-fx>= '(1)) (apply unsafe-fx>= '(3 3 1)) (apply unsafe-fx>= '(3 1 2)))))
(probe 'unsafe-direct (lambda () (list (unsafe-fx< 1) (unsafe-fxand) (unsafe-fxior) (unsafe-fxxor))))

(probe 'chaperone-hash
       (lambda ()
         (define h (hash 'a 1))
         (define (ref-key h k) (values k values))
         (define (set-entry h k v) (values k v))
         (define (key-only h k) k)
         (list (eq? h (apply chaperone-hash (list h ref-key set-entry key-only key-only)))
               (eq? h (apply chaperone-hash (list h ref-key set-entry key-only key-only #f)))
               (arity-rejected? (lambda () (apply chaperone-hash (list h ref-key set-entry key-only)))))))

(probe 'make-input-port
       (lambda ()
         (define bs (open-input-bytes #"AB"))
         (define args (list 'in bs bs void))
         (define short (apply make-input-port args))
         (define full (apply make-input-port (append args (list #f #f #f void 1 #f))))
         (list (read-byte short) (read-byte full)
               (arity-rejected? (lambda () (apply make-input-port (append args '(#f #f #f #f #f #f #f))))))))
(probe 'make-output-port
       (lambda ()
         (define seen #"")
         (define (sink bytes start end non-block? breakable?)
           (set! seen (bytes-append seen (subbytes bytes start end)))
           (- end start))
         (define args (list 'out always-evt sink void))
         (define short (apply make-output-port args))
         (define full (apply make-output-port (append args (list #f #f #f #f void 1 #f))))
         (list (write-bytes #"A" short) (write-bytes #"B" full) (equal? seen #"AB")
               (arity-rejected? (lambda () (apply make-output-port (append args '(#f #f #f #f #f #f #f #f))))))))
(probe 'write-byte-callback
       (lambda ()
         (define seen '())
         (define (receive bs start end nonblock? breakable?)
           (set! seen (cons (list (bytes->list bs) start end nonblock? breakable? (immutable? bs)) seen))
           (- end start))
         (define p (make-output-port 'callback always-evt receive void))
         (define result (write-byte 65 p))
         (list (void? result) seen (file-position* p))))
(probe 'write-byte-delegate
       (lambda ()
         (define sink (open-output-bytes))
         (define p (make-output-port 'delegate always-evt sink void))
         (define result (apply write-byte (list 255 p)))
         (list (void? result) (bytes->list (get-output-bytes sink))
               (file-position* p) (file-position* sink))))
(probe 'custom-current-output-port
       (lambda ()
         (define sink (open-output-bytes))
         (define (receive bs start end nonblock? breakable?)
           (write-bytes bs sink start end))
         (define p (make-output-port 'callback always-evt receive void))
         (define results
           (parameterize ([current-output-port p])
             (list (void? (write-byte 0)) (void? (write-char #\λ)) (void? (newline)))))
         (list results (bytes->list (get-output-bytes sink)) (file-position* p))))
(probe 'write-byte-closed-port
       (lambda ()
         (define calls 0)
         (define (receive bs start end nonblock? breakable?)
           (set! calls (+ calls 1))
           (- end start))
         (define p (make-output-port 'closed always-evt receive void))
         (close-output-port p)
         (define rejected?
           (catch exn:fail? (lambda (_) #t) (lambda () (write-byte 65 p) #f)))
         (list rejected? calls)))
(define (observe-custom-write-errors write-to bad-counts)
  (define (check-result result-thunk rejected?)
    (define p
      (make-output-port 'callback always-evt
                        (lambda (bs start end nonblock? breakable?) (result-thunk))
                        void))
    (define outer (make-output-port 'delegate always-evt p void))
    (define raised?
      (catch rejected? (lambda (_) #t) (lambda () (write-to outer) #f)))
    (list raised? (file-position* p) (file-position* outer)))
  (list (map (lambda (bad) (check-result (lambda () bad) exn:fail:contract?)) bad-counts)
        (check-result (lambda () (values 1 1)) exn:fail:contract:arity?)
        (check-result (lambda () (raise 'writer-failed)) (lambda (x) (eq? x 'writer-failed)))
        (check-result (lambda () #f) exn:fail:unsupported?)
        (check-result (lambda () always-evt) exn:fail:unsupported?)))

(probe 'write-byte-callback-errors
       (lambda () (observe-custom-write-errors (lambda (p) (write-byte 65 p)) '(0 -1 2 #t 1.0))))

(define (observe-short-write write-to)
  (define sink (open-output-bytes))
  (define offered '())
  (define (receive bs start end nonblock? breakable?)
    (set! offered (cons (bytes->list (subbytes bs start end)) offered))
    (cond
      [(= start end) 0]
      [else (write-byte (bytes-ref bs start) sink)
            1]))
  (define p (make-output-port 'short-write always-evt receive void))
  (define result (write-to p))
  (list result (bytes->list (get-output-bytes sink)) (file-position* p) (reverse offered)))

(probe 'write-bytes-short-write
       (lambda () (observe-short-write (lambda (p) (write-bytes #"xABCy" p 1 4)))))
(probe 'write-string-short-write
       (lambda () (observe-short-write (lambda (p) (write-string "λZ" p)))))
(probe 'write-bytes-delegated-progress
       (lambda ()
         (define (observe fail?)
           (define sink (open-output-bytes))
           (define (receive bs start end nonblock? breakable?)
             (when (and fail? (= (file-position* sink) 1))
               (raise 'after-prefix))
             (write-byte (bytes-ref bs start) sink)
             1)
           (define p (make-output-port 'callback always-evt receive void))
           (define outer (make-output-port 'delegate always-evt p void))
           (define result
             (catch (lambda (x) (eq? x 'after-prefix)) values
                    (lambda () (apply write-bytes (list #"ABC" outer)))))
           (list result (bytes->list (get-output-bytes sink))
                 (file-position* p) (file-position* outer)))
         (list (observe #f) (observe #t))))
(probe 'custom-empty-writes
       (lambda ()
         (define calls 0)
         (define (receive bs start end nonblock? breakable?)
           (set! calls (+ calls 1))
           0)
         (define p (make-output-port 'callback always-evt receive void))
         (define open-results (list (write-bytes #"AB" p 1 1) (write-string "λZ" p 1 1) (file-position* p)))
         (close-output-port p)
         (list open-results (write-bytes #"" p) (write-string "" p) calls)))
(probe 'write-bytes-callback-errors
       (lambda ()
         (observe-custom-write-errors (lambda (p) (write-bytes #"AB" p))
                                      '(0 -1 3 #t 1.0 1208925819614629174706176))))

;; make-buffered-output-port : -> (values output-port? output-port? (-> list?))
;;   Make a custom writer and expose its sink and flush observations.
(define (make-buffered-output-port)
  (define pending #"")
  (define sink (open-output-bytes))
  (define flush-calls '())
  (define (receive bs start end nonblock? breakable?)
    (cond
      [(= start end)
       (set! flush-calls
             (cons (list (bytes-length bs) start end nonblock? breakable? (immutable? bs)) flush-calls))
       (write-bytes pending sink)
       (set! pending #"")
       0]
      [else
       (set! pending (bytes-append pending (subbytes bs start end)))
       (- end start)]))
  (values (make-output-port 'buffered always-evt receive void)
          sink
          (lambda () (reverse flush-calls))))

(define (observe-custom-flush delegate? flush)
  (define-values (p sink flush-calls) (make-buffered-output-port))
  (define out (if delegate? (make-output-port 'delegate always-evt p void) p))
  (define wrote (write-bytes #"ABC" out))
  (define before (bytes->list (get-output-bytes sink)))
  (define result (flush out))
  (list wrote before (void? result) (bytes->list (get-output-bytes sink))
        (flush-calls) (file-position* p) (file-position* out)))

(probe 'flush-output-callback
       (lambda () (observe-custom-flush #f (lambda (p) (flush-output p)))))
(probe 'flush-output-delegate
       (lambda () (observe-custom-flush #t (lambda (p) (apply flush-output (list p))))))
(probe 'flush-output-current-port
       (lambda ()
         (observe-custom-flush #f
                               (lambda (p)
                                 (parameterize ([current-output-port p]) (flush-output))))))
(probe 'flush-output-closed-port
       (lambda ()
         (define events '())
         (define (receive bs start end nonblock? breakable?)
           (set! events (cons (if (= start end) 'flush 'write) events))
           (- end start))
         (define p (make-output-port 'callback always-evt receive
                                     (lambda () (set! events (cons 'close events)))))
         (define outer (make-output-port 'delegate always-evt p void))
         (define (rejected? target)
           (catch exn:fail? (lambda (_) #t) (lambda () (flush-output target) #f)))
         (write-bytes #"ABC" p)
         (close-output-port p)
         (list (rejected? p) (rejected? outer) (reverse events))))
(probe 'flush-output-callback-errors
       (lambda () (observe-custom-write-errors flush-output '(1 -1 #t 0.0))))

(define (observe-immutable-write write-to)
  (define saw-immutable? #f)
  (define rejected-mutation? #f)
  (define sink (open-output-bytes))
  (define (receive bs start end nonblock? breakable?)
    (set! saw-immutable? (immutable? bs))
    (set! rejected-mutation?
          (catch exn:fail:contract? (lambda (_) #t)
                 (lambda () (bytes-set! bs start 90) #f)))
    (write-bytes bs sink start end))
  (define p (make-output-port 'observed always-evt receive void))
  (define count (write-to p))
  (list count saw-immutable? rejected-mutation? (bytes->list (get-output-bytes sink))))

(probe 'write-bytes-immutable-callback
       (lambda ()
         (define input (bytes 65 66))
         (list (observe-immutable-write (lambda (p) (write-bytes input p)))
               (bytes->list input))))
(probe 'write-string-immutable-callback
       (lambda () (observe-immutable-write (lambda (p) (write-string "λZ" p)))))
(probe 'write-bytes-immutable-slices
       (lambda ()
         (define (observe input change-source?)
           (define first-payload #f)
           (define ranges '())
           (define sink (open-output-bytes))
           (define (receive bs start end nonblock? breakable?)
             (unless first-payload
               (set! first-payload bs)
               (when change-source? (bytes-set! input 2 90)))
             (set! ranges (cons (list (immutable? bs) (eq? bs input) (bytes-length bs) start end) ranges))
             (write-byte (bytes-ref bs start) sink)
             1)
           (define p (make-output-port 'short-write always-evt receive void))
           (define out (make-output-port 'delegate always-evt p void))
           (define count (apply write-bytes (list input out 1 4)))
           (list count (bytes->list (get-output-bytes sink)) (reverse ranges)
                 (bytes->list first-payload) (bytes->list input)
                 (file-position* p) (file-position* out)))
         (list (observe (bytes 120 65 66 67 121) #t) (observe #"xABCy" #f))))

(struct wrapped-output (port) #:property prop:output-port 0)

;; observe-wrapper-flush : procedure? procedure? -> list?
;;   Observe writes and flushing through a wrapper around a buffered port.
(define (observe-wrapper-flush wrap flush)
  (define-values (p sink flush-calls) (make-buffered-output-port))
  (define out (wrap p))
  (define wrote (write-bytes #"ABC" out))
  (define before (bytes->list (get-output-bytes sink)))
  (define result
    (catch exn:fail:contract? (lambda (e) (list 'contract (exn-message e)))
           (lambda () (void? (flush out)))))
  (list (output-port? out) wrote before result (bytes->list (get-output-bytes sink))
        (flush-calls) (file-position* p)))

(probe 'flush-output-property-field
       (lambda () (observe-wrapper-flush wrapped-output (lambda (p) (flush-output p)))))

;; direct-output-wrapper : output-port? -> output-port?
;;   Create a wrapper whose property value is the port itself.
(define (direct-output-wrapper p)
  (struct direct-output () #:property prop:output-port p)
  (direct-output))

(probe 'flush-output-property-direct
       (lambda () (observe-wrapper-flush direct-output-wrapper (lambda (p) (apply flush-output (list p))))))
(probe 'flush-output-property-nested
       (lambda ()
         (observe-wrapper-flush (lambda (p) (wrapped-output (direct-output-wrapper (wrapped-output p))))
                                (lambda (p) (flush-output p)))))
(probe 'flush-output-property-discard
       (lambda ()
         (define out (wrapped-output #f))
         (list (output-port? out) (write-bytes #"ABC" out) (void? (flush-output out)))))
(probe 'flush-output-property-errors
       (lambda ()
         (define-values (p sink flush-calls) (make-buffered-output-port))
         (close-output-port p)
         (define closed-error
           (catch exn:fail? exn-message (lambda () (flush-output (wrapped-output p)) #f)))
         (define invalid-rejected?
           (catch exn:fail:contract? (lambda (_) #t) (lambda () (flush-output #f) #f)))
         (list closed-error invalid-rejected? (flush-calls))))
(probe 'flush-output-property-cycle
       (lambda ()
         ;; A wrapper cycle made through unsafe mutation has no concrete destination.
         (define a (wrapped-output #f))
         (define b (wrapped-output a))
         (unsafe-struct-set! a 0 b)
         (list (output-port? a) (void? (flush-output a)))))
;; observe-wrapper-close : procedure? boolean? -> list?
;;   Close through a wrapper twice and observe the underlying port and close callback.
(define (observe-wrapper-close wrap use-alias?)
  (define closes 0)
  (define p (make-output-port 'counted always-evt
                              (lambda (bs start end nonblock? breakable?) (- end start))
                              (lambda () (set! closes (add1 closes)))))
  (define out (wrap p))
  (define alias (if use-alias? (wrapped-output p) out))
  (define (try-close target)
    (catch exn:fail:contract? (lambda (_) 'contract)
           (lambda () (void? (close-output-port target)))))
  (list (output-port? out) (try-close out) (try-close alias) (port-closed? p) closes))

(probe 'close-output-property-field
       (lambda () (observe-wrapper-close wrapped-output #f)))
(probe 'close-output-property-direct
       (lambda () (observe-wrapper-close direct-output-wrapper #t)))
(probe 'close-output-property-nested
       (lambda ()
         (observe-wrapper-close (lambda (p) (wrapped-output (direct-output-wrapper (wrapped-output p)))) #t)))
(probe 'close-output-property-invalid
       (lambda ()
         (catch exn:fail:contract? (lambda (_) #t)
                (lambda () (close-output-port #f) #f))))
(probe 'close-output-property-file
       (lambda ()
         (define path "/tmp/webracket-wrapped-close.txt")
         (define p (open-output-file path))
         (define out (wrapped-output p))
         (define wrote (write-bytes #"ABC" out))
         (define before (file-size path))
         (define closed? (void? (close-output-port out)))
         (define in (open-input-file path))
         (define persisted (read-bytes 4 in))
         (close-input-port in)
         (list wrote before closed? (port-closed? p) (bytes->list persisted))))

;; observe-port-status : any/c -> (or/c boolean? 'contract)
;;   Record a port's closed state or the rejection of a status query.
(define (observe-port-status p)
  (catch exn:fail:contract? (lambda (_) 'contract) (lambda () (port-closed? p))))

;; observe-wrapper-status : procedure? -> list?
;;   Observe a wrapper and its nested alias before and after closing their port.
(define (observe-wrapper-status wrap)
  (define out (wrap (open-output-bytes)))
  (define nested (wrapped-output out))
  (define before (list (observe-port-status out) (observe-port-status nested)))
  (close-output-port out)
  (list before (list (observe-port-status out) (observe-port-status nested))))

(probe 'port-closed-property-concrete
       (lambda () (observe-wrapper-status wrapped-output)))
(probe 'port-closed-property-direct
       (lambda () (observe-wrapper-status direct-output-wrapper)))
(probe 'port-closed-plain
       (lambda ()
         (define in (open-input-bytes #""))
         (define out (open-output-bytes))
         (define before (list (port-closed? in) (port-closed? out)))
         (close-input-port in)
         (close-output-port out)
         (list before (list (port-closed? in) (port-closed? out)) (observe-port-status #f))))

(struct wrapped-input (port) #:property prop:input-port 0)
(struct duplex (in out) #:property prop:input-port 0 #:property prop:output-port 1)

;; observe-input-wrapper-status : procedure? -> list?
;;   Query a wrapper and its nested alias around the same concrete input port.
(define (observe-input-wrapper-status wrap)
  (define in (open-input-bytes #"ABC"))
  (define alias (wrap in))
  (define nested (wrapped-input alias))
  (define before (list (observe-port-status alias) (observe-port-status nested)))
  (close-input-port in)
  (list before (list (observe-port-status alias) (observe-port-status nested))))

(probe 'port-closed-property-input
       (lambda () (observe-input-wrapper-status wrapped-input)))
(probe 'port-closed-property-input-direct
       (lambda ()
         (observe-input-wrapper-status
          (lambda (p)
            (struct direct-input () #:property prop:input-port p)
            (direct-input)))))
(probe 'port-closed-property-dual
       (lambda ()
         (define in (open-input-bytes #""))
         (define out (open-output-bytes))
         (define both (duplex in out))
         (define before (observe-port-status both))
         (close-output-port out)
         (define after-output (observe-port-status both))
         (close-input-port in)
         (list before after-output (observe-port-status both))))

(probe 'close-input-property-concrete
       (lambda ()
         (define closes 0)
         (define data (open-input-bytes #"ABC"))
         (define in
           (make-input-port 'counted data data
                            (lambda () (set! closes (add1 closes)))))
         (struct direct-input () #:property prop:input-port in)
         (define direct (direct-input))
         (define nested (wrapped-input direct))
         (define out (open-output-bytes))
         (define both (duplex nested out))
         (define before (list (input-port? both) (port-closed? both)))
         (list before (void? (close-input-port both))
               (void? (close-input-port direct))
               (port-closed? in) (port-closed? nested)
               (port-closed? out) closes)))
(probe 'close-input-property-contract
       (lambda ()
         (catch exn:fail:contract? (lambda (_) #t)
                (lambda () (close-input-port (open-output-bytes)) #f))))
(probe 'read-byte-through-input-property
       (lambda ()
         (define in (open-input-bytes #"ABC"))
         (define wrapped (wrapped-input (wrapped-input in)))
         (list (peek-byte wrapped) (read-byte wrapped) (read-byte in))))
(probe 'read-byte-through-current-input-property
       (lambda ()
         (define wrapped (wrapped-input (open-input-bytes #"AB")))
         (parameterize ([current-input-port wrapped])
           (list (eq? wrapped (current-input-port)) (read-byte) (peek-byte)))))
(probe 'read-and-peek-through-input-property
       (lambda ()
         (define in (wrapped-input (open-input-bytes #"ABC\nDE")))
         (list (byte-ready? in)
               (char-ready? in)
               (peek-char in)
               (bytes->list (peek-bytes 2 1 in))
               (read-char in)
               (bytes->list (read-bytes 2 in))
               (string->list (read-line in))
               (string->list (read-string 2 in))
               (eof-object? (read-byte in)))))
(probe 'position-through-port-property
       (lambda ()
         (define in (open-input-bytes #"ABC"))
         (define out (open-output-bytes))
         (define both (duplex (wrapped-input in) (wrapped-output out)))
         (read-byte in)
         (write-bytes #"XY" out)
         (list (file-position* both)
               (file-position* (wrapped-output out)))))
(probe 'location-through-input-property
       (lambda ()
         (define in (open-input-bytes #"A\nBC"))
         (define wrapped (wrapped-input in))
         (define both (duplex wrapped (open-output-bytes)))
         (port-count-lines! both)
         (read-bytes 2 in)
         (list (call-with-values (lambda () (port-next-location wrapped)) list)
               (call-with-values (lambda () (port-next-location both)) list))))
(probe 'peek-char-input-byte-offset
       (lambda ()
         (define in (wrapped-input (open-input-string "λx")))
         (list (char->integer (peek-char in 1))
               (peek-char in 2)
               (read-char in))))
(probe 'utf8-location-through-port-property
       (lambda ()
         (define payload (bytes 226 130 172 13 10 9 65))
         (define in (wrapped-input (open-input-bytes payload)))
         (define out (wrapped-output (open-output-bytes)))
         (define (location p)
           (call-with-values (lambda () (port-next-location p)) list))
         (port-count-lines! in)
         (port-count-lines! out)
         (map (lambda (byte)
                (read-byte in)
                (write-byte byte out)
                (list (location in) (location out)))
              (bytes->list payload))))
(probe 'custom-input-automatic-peek
       (lambda ()
         (define input #"\316\273A")
         (define offset 0)
         (define (receive buffer)
           (cond
             [(= offset (bytes-length input)) eof]
             [else
              (bytes-set! buffer 0 (bytes-ref input offset))
              (set! offset (add1 offset))
              1]))
         (define in (make-input-port 'automatic-peek receive #f void))
         (list (peek-byte in 1) (peek-char in)
               (bytes->list (peek-bytes 3 0 in))
               (read-char in) (read-byte in)
               (eof-object? (peek-byte in))
               (eof-object? (read-byte in)))))
(probe 'custom-input-lookahead-eof
       (lambda ()
         (define arrivals (list 65 eof 66))
         (define (receive buffer)
           (cond
             [(null? arrivals) eof]
             [else
              (define item (car arrivals))
              (set! arrivals (cdr arrivals))
              (cond [(eof-object? item) eof]
                    [else (bytes-set! buffer 0 item) 1])]))
         (define in (make-input-port 'logical-eof receive #f void))
         (list (eof-object? (peek-byte in 1))
               (read-byte in)
               (eof-object? (peek-byte in))
               (eof-object? (read-byte in))
               (peek-byte in)
               (read-byte in))))
(probe 'custom-output-deferred-write
       (lambda ()
         (define sink (open-output-bytes))
         (define calls 0)
         (define (receive bytes start end non-block? breakable?)
           (set! calls (add1 calls))
           (handle-evt
            always-evt
            (lambda (_)
              (handle-evt
               always-evt
               (lambda (_)
                 (if (= start end) 0 (write-bytes bytes sink start (add1 start))))))))
         (define out (make-output-port 'deferred always-evt receive void))
         (define count (write-bytes #"AB" out))
         (list count (void? (write-byte 67 out))
               (void? (flush-output out))
               (bytes->list (get-output-bytes sink)) calls)))
(probe 'custom-output-deferred-retry
       (lambda ()
         (define sink (open-output-bytes))
         (define calls 0)
         (define (receive bstr start end _non-block? _breakable?)
           (set! calls (add1 calls))
           (cond [(= calls 1) (handle-evt always-evt (lambda (_) #f))]
                 [else (write-bytes bstr sink start end)]))
         (define out (make-output-port 'retry always-evt receive void))
         (list (write-bytes #"AB" out) calls (bytes->list (get-output-bytes sink)))))
(define (observe-optional-ports progress0 progress1 commit3 commit4 write1 write2 write3 write4)
  (define in (open-input-bytes #"AB"))
  (define other-in (open-input-bytes #"XY"))
  (define out (open-output-bytes))
  (define other-out (open-output-bytes))
  (parameterize ([current-input-port in])
    (parameterize ([current-output-port out])
      (let ([event (progress0)] [other-event (progress1 other-in)])
        (peek-byte in)
        (peek-byte other-in)
        (list (progress-evt? event in) (progress-evt? other-event other-in)
              (commit3 1 event always-evt) (commit4 1 other-event always-evt other-in)
              (read-byte in) (read-byte other-in)
              (write1 #"A") (write2 #"BC" other-out) (write3 #"DE" other-out 1)
              (write4 #"FGH" other-out 1 2)
              (bytes->list (get-output-bytes out)) (bytes->list (get-output-bytes other-out)))))))
(probe 'optional-ports-direct
       (lambda ()
         (observe-optional-ports
          (lambda () (port-progress-evt)) (lambda (p) (port-progress-evt p))
          (lambda (n e d) (port-commit-peeked n e d))
          (lambda (n e d p) (port-commit-peeked n e d p))
          (lambda (b) (write-bytes b)) (lambda (b p) (write-bytes b p))
          (lambda (b p s) (write-bytes b p s)) (lambda (b p s e) (write-bytes b p s e)))))
(define (through-apply f) (lambda args (apply f args)))
(probe 'optional-ports-apply
       (lambda ()
         (define progress (through-apply port-progress-evt))
         (define commit (through-apply port-commit-peeked))
         (define write (through-apply write-bytes))
         (observe-optional-ports progress progress commit commit write write write write)))
(probe 'optional-ports-errors
       (lambda ()
         (define (contract? f)
           (catch exn:fail:contract? (lambda (_) #t) (lambda () (f) #f)))
         (list (arity-rejected? (lambda () (apply port-progress-evt '(1 2))))
               (arity-rejected? (lambda () (apply port-commit-peeked '(1 2))))
               (arity-rejected? (lambda () (apply port-commit-peeked '(1 2 3 4 5))))
               (arity-rejected? (lambda () (apply write-bytes '())))
               (arity-rejected? (lambda () (apply write-bytes '(1 2 3 4 5))))
               (contract? (lambda () (port-progress-evt #f)))
               (contract? (lambda () (apply port-progress-evt '(#f)))))))
(probe 'optional-ports-operands
       (lambda ()
         (define seen '())
         (define (mark n v) (set! seen (cons n seen)) v)
         (define out (open-output-bytes))
         (define n (write-bytes (mark 1 #"ABC") (mark 2 out) (mark 3 1) (mark 4 2)))
         (define shadow (let ([write-bytes list]) (write-bytes 1 2 3 4 5)))
         (list n (bytes->list (get-output-bytes out)) (reverse seen) shadow)))
(probe 'port-event-capabilities
       (lambda ()
         (define (receive bytes start end non-block? breakable?) (- end start))
         (define (write-evt bytes start end)
           (handle-evt always-evt (lambda (_) (- end start))))
         (list (port-provides-progress-evts? (open-input-bytes #"A"))
               (port-writes-atomic? (open-output-bytes))
               (port-writes-atomic? (make-output-port 'plain always-evt receive void))
               (port-writes-atomic?
                (make-output-port 'atomic always-evt receive void #f write-evt)))))
(probe 'port-progress-and-commit
       (lambda ()
         (define raw (open-input-bytes #"ABCD"))
         (define in (wrapped-input raw))
         (define progress (port-progress-evt in))
         (define buffer (make-bytes 1 95))
         (define idle (sync/timeout 0 progress))
         (define peeked (peek-bytes-avail! buffer 2 progress in))
         (define after-peek (sync/timeout 0 progress))
         (define commit? (port-commit-peeked 2 progress always-evt in))
         (define canceled (peek-bytes-avail!* buffer 0 progress in))
         (define next (read-byte raw))
         (define before-close (port-progress-evt raw))
         (close-input-port in)
         (list (evt? progress)
               (progress-evt? progress)
               (progress-evt? progress in)
               (progress-evt? progress raw)
               idle peeked after-peek commit? canceled (bytes-ref buffer 0) next
               (eq? (sync/timeout 0 progress) progress)
               (eq? (sync/timeout 0 before-close) before-close)
               (port-commit-peeked 1 progress always-evt in))))
(probe 'special-peek-canceled-by-progress
       (lambda ()
         (define in (open-input-bytes #"AB"))
         (define progress (port-progress-evt in))
         (define peeked (peek-byte-or-special in 1 progress))
         (read-byte in)
         (list peeked (peek-byte-or-special in 0 progress) (read-byte in))))
(probe 'custom-input-progress
       (lambda ()
         (define ready (make-semaphore 0))
         (define progress-evt (semaphore-peek-evt ready))
         (define seen? #f)
         (define committed? #f)
         (define (peek bstr skip progress)
           (set! seen? (eq? progress progress-evt))
           (bytes-set! bstr 0 65)
           1)
         (define (commit amount progress done)
           (and (= amount 1)
                (eq? progress progress-evt)
                (sync/timeout 0 done)
                (begin (set! committed? #t) (semaphore-post ready) #t)))
         (define in (make-input-port 'progress (lambda (_) eof) peek void
                                    (lambda () progress-evt) commit))
         (define progress (port-progress-evt in))
         (define buffer (make-bytes 1 95))
         (list (port-provides-progress-evts? in)
               (peek-bytes-avail! buffer 0 progress in)
               (bytes-ref buffer 0) seen?
               (port-commit-peeked 1 progress always-evt in)
               committed?
               (eq? (sync/timeout 0 progress) progress))))
(probe 'custom-read-progress-by-byte
       (lambda ()
         (define payload #"AB")
         (define offset 0)
         (define ready (make-semaphore 0))
         (define (receive buffer)
           (define count (min (bytes-length buffer) (- (bytes-length payload) offset)))
           (cond
             [(zero? count) eof]
             [else
              (bytes-copy! buffer 0 payload offset (+ offset count))
              (set! offset (+ offset count))
              (semaphore-post ready)
              (set! ready (make-semaphore 0))
              count]))
         (define in
           (make-input-port 'progress receive (lambda (_buffer _skip _progress) eof) void
                            (lambda () (semaphore-peek-evt ready))
                            (lambda (_amount _progress _done) #f)))
         (define first-progress (port-progress-evt in))
         (define first (read-byte in))
         (define second-progress (port-progress-evt in))
         (define second (read-byte in))
         (list first (eq? (sync/timeout 0 first-progress) first-progress)
               second (eq? (sync/timeout 0 second-progress) second-progress))))
(probe 'atomic-byte-write
       (lambda ()
         (define raw (open-output-bytes))
         (define out (wrapped-output raw))
         (define source (bytes 65 66 67))
         (define event (write-bytes-avail-evt source out 0 2))
         (define before (bytes-length (get-output-bytes raw)))
         (bytes-set! source 0 90)
         (define count (sync event))
         (define flush-count (sync (write-bytes-avail-evt source out 1 1)))
         (list (evt? event) (port-writes-atomic? out) before count flush-count
               (bytes->list (get-output-bytes raw)))))
(probe 'atomic-custom-write
       (lambda ()
         (define sink (open-output-bytes))
         (define ready (make-semaphore 0))
         (define armed 0)
         (define (write-evt bstr start end)
           (set! armed (add1 armed))
           (handle-evt (semaphore-peek-evt ready)
                       (lambda (_) (write-bytes bstr sink start end))))
         (define out
           (make-output-port 'atomic always-evt
                             (lambda (bstr start end non-block? breakable?) (- end start))
                             void #f write-evt))
         (define source (bytes 65 66))
         (define event (write-bytes-avail-evt source out))
         (define before (list armed (sync/timeout 0 event) (bytes-length (get-output-bytes sink))))
         (bytes-set! source 0 90)
         (semaphore-post ready)
         (list before (sync event) (sync event) armed (bytes->list (get-output-bytes sink)))))
(probe 'break-enabled-custom-write
       (lambda ()
         (define sink (open-output-bytes))
         (define calls 0)
         (define armed 0)
         (define (receive bstr start end _non-block? _breakable?)
           (set! calls (add1 calls))
           (write-bytes bstr sink start (add1 start)))
         (define (write-evt bstr start end)
           (set! armed (add1 armed))
           (handle-evt always-evt (lambda (_) (write-bytes bstr sink start end))))
         (define out (make-output-port 'atomic always-evt receive void #f write-evt))
         (define count (apply write-bytes-avail/enable-break (list #"AB" out)))
         (list count calls armed (bytes->list (get-output-bytes sink)))))
(probe 'port-event-contracts
       (lambda ()
         (define in (open-input-bytes #"A"))
         (define other (open-input-bytes #"B"))
         (define progress (port-progress-evt in))
         (define plain
           (make-output-port 'plain always-evt (lambda (_ start end _non-block? _breakable?) (- end start))
                             void))
         (define (rejects? thunk)
           (catch exn:fail:contract? (lambda (_) #t) (lambda () (thunk) #f)))
         (list (rejects? (lambda () (port-commit-peeked 1 progress always-evt other)))
               (rejects? (lambda () (peek-bytes-avail! (make-bytes 1) 0 progress other)))
               (rejects? (lambda () (apply write-bytes-avail-evt (list #"A" plain))))
               (read-byte in) (read-byte other))))
(probe 'port-event-printing
       (lambda ()
         (define buffer (open-output-string))
         (display (port-progress-evt (open-input-bytes #"")) buffer)
         (display (write-bytes-avail-evt #"A" (open-output-bytes)) buffer)
         (string=? (get-output-string buffer) "#<progress-evt>#<write-evt>")))
RKT
  )

(define expected
  '((module-path-index-split (sample #f))
    (unsafe-struct-set! 42)
    (check-range-generic #t)
    (make-inspector (#f #f #t))
    (struct->list ((7 9) (7 9)))
    (struct->vector ((struct:dispatch-point 7 9) (struct:dispatch-point 7 9)))
    (floating-point-bytes->real (0.5 0.5 0.5 0.5))
    (recompile-linklet (original (original (key))))
    (fx-/wraparound (-7 4 #t))
    (unsafe-fx-/wraparound (-7 4 #t (7 3 1)))
    (instance-variable-value (7 9 #t))
    (instance-set-variable-value! (9 #t))
    (namespace-set-variable-value! (#t #t #t #t #t))
    (namespace-undefine-variable! (#t #t #t #t))
    (unsafe-fxand (-1 7 0))
    (unsafe-fxior (0 7 7))
    (unsafe-fxxor (0 7 0))
    (unsafe-flmin (2.0 1.0))
    (unsafe-flmax (2.0 3.0))
    (unsafe-fl/ (0.25 4.0 4.0 #t 4.0 #t))
    (unsafe-fx< (#t #t #f))
    (unsafe-fx<= (#t #t #f))
    (unsafe-fx= (#t #t #f))
    (unsafe-fx> (#t #t #f))
    (unsafe-fx>= (#t #t #f))
    (unsafe-direct (#t -1 0 0))
    (chaperone-hash (#t #t #t))
    (make-input-port (65 66 #t))
    (make-output-port (1 1 #t #t))
    (write-byte-callback (#t (((65) 0 1 #f #t #t)) 1))
    (write-byte-delegate (#t (255) 1 1))
    (custom-current-output-port ((#t #t #t) (0 206 187 10) 4))
    (write-byte-closed-port (#t 0))
    (write-byte-callback-errors (((#t 0 0) (#t 0 0) (#t 0 0) (#t 0 0) (#t 0 0))
                                 (#t 0 0) (#t 0 0) (#t 0 0) (#t 0 0)))
    (write-bytes-short-write (3 (65 66 67) 3 ((65 66 67) (66 67) (67))))
    (write-string-short-write (2 (206 187 90) 3 ((206 187 90) (187 90) (90))))
    (write-bytes-delegated-progress ((3 (65 66 67) 3 3) (after-prefix (65) 1 1)))
    (custom-empty-writes ((0 0 0) 0 0 0))
    (write-bytes-callback-errors (((#t 0 0) (#t 0 0) (#t 0 0) (#t 0 0) (#t 0 0) (#t 0 0))
                                  (#t 0 0) (#t 0 0) (#t 0 0) (#t 0 0)))
    (flush-output-callback (3 () #t (65 66 67) ((0 0 0 #f #t #t)) 3 3))
    (flush-output-delegate (3 () #t (65 66 67) ((0 0 0 #f #t #t)) 3 3))
    (flush-output-current-port (3 () #t (65 66 67) ((0 0 0 #f #t #t)) 3 3))
    (flush-output-closed-port (#t #t (write close)))
    (flush-output-callback-errors (((#t 0 0) (#t 0 0) (#t 0 0) (#t 0 0))
                                   (#t 0 0) (#t 0 0) (#t 0 0) (#t 0 0)))
    (write-bytes-immutable-callback ((2 #t #t (65 66)) (65 66)))
    (write-string-immutable-callback (2 #t #t (206 187 90)))
    (write-bytes-immutable-slices
     ((3 (65 90 67) ((#t #f 3 0 3) (#t #f 2 0 2) (#t #f 1 0 1))
         (65 66 67) (120 65 90 67 121) 3 3)
      (3 (65 66 67) ((#t #t 5 1 4) (#t #t 5 2 4) (#t #t 5 3 4))
         (120 65 66 67 121) (120 65 66 67 121) 3 3)))
    (flush-output-property-field (#t 3 () #t (65 66 67) ((0 0 0 #f #t #t)) 3))
    (flush-output-property-direct (#t 3 () #t (65 66 67) ((0 0 0 #f #t #t)) 3))
    (flush-output-property-nested (#t 3 () #t (65 66 67) ((0 0 0 #f #t #t)) 3))
    (flush-output-property-discard (#t 3 #t))
    (flush-output-property-errors ("flush-output: output port is closed" #t ()))
    (flush-output-property-cycle (#t #t))
    (close-output-property-field (#t #t #t #t 1))
    (close-output-property-direct (#t #t #t #t 1))
    (close-output-property-nested (#t #t #t #t 1))
    (close-output-property-invalid #t)
    (close-output-property-file (3 0 #t #t (65 66 67)))
    (port-closed-property-concrete ((#f #f) (#t #t)))
    (port-closed-property-direct ((#f #f) (#t #t)))
    (port-closed-plain ((#f #f) (#t #t) contract))
    (port-closed-property-input ((#f #f) (#t #t)))
    (port-closed-property-input-direct ((#f #f) (#t #t)))
    (port-closed-property-dual (#f #f #t))
    (close-input-property-concrete ((#t #f) #t #t #t #t #f 1))
    (close-input-property-contract #t)
    (read-byte-through-input-property (65 65 66))
    (read-byte-through-current-input-property (#t 65 66))
    (read-and-peek-through-input-property (#t #t #\A (66 67) #\A (66 67) () (#\D #\E) #t))
    (position-through-port-property (1 2))
    (location-through-input-property ((2 0 3) (2 0 3)))
    (peek-char-input-byte-offset (65533 #\x #\λ))
    (utf8-location-through-port-property
     (((1 1 2) (1 1 2)) ((1 2 3) (1 2 3)) ((1 1 2) (1 1 2))
      ((2 0 3) (2 0 3)) ((2 0 3) (2 0 3)) ((2 8 4) (2 8 4)) ((2 9 5) (2 9 5))))
    (custom-input-automatic-peek (187 #\λ (206 187 65) #\λ 65 #t #t))
    (custom-input-lookahead-eof (#t 65 #t #t 66 66))
    (custom-output-deferred-write (2 #t #t (65 66 67) 4))
    (custom-output-deferred-retry (2 2 (65 66)))
    (optional-ports-direct (#t #t #t #t 66 89 1 2 1 1 (65) (66 67 69 71)))
    (optional-ports-apply (#t #t #t #t 66 89 1 2 1 1 (65) (66 67 69 71)))
    (optional-ports-errors (#t #t #t #t #t #t #t))
    (optional-ports-operands (1 (66) (1 2 3 4) (1 2 3 4 5)))
    (port-event-capabilities (#t #t #f #t))
    (port-progress-and-commit (#t #t #t #f #f 1 #f #t 0 67 67 #t #t #f))
    (special-peek-canceled-by-progress (66 0 66))
    (custom-input-progress (#t 1 65 #t #t #t #t))
    (custom-read-progress-by-byte (65 #t 66 #t))
    (atomic-byte-write (#t #t 0 2 0 (90 66)))
    (atomic-custom-write ((1 #f 0) 2 2 1 (65 66 65 66)))
    (break-enabled-custom-write (1 1 0 (65)))
    (port-event-contracts (#t #t #t 65 66))
    (port-event-printing #t)))

(define discard-close-source
  #<<RKT
(struct wrapped-output (port) #:property prop:output-port 0)
(struct another-output (port) #:property prop:output-port 0)
(struct wrapped-input (port) #:property prop:input-port 0)
(struct another-input (port) #:property prop:input-port 0)
(struct duplex (in out) #:property prop:input-port 0 #:property prop:output-port 1)

(define (observe thunk)
  (catch exn:fail? (lambda (e) (if (exn:fail:contract? e) 'contract 'closed)) thunk))

(define a (wrapped-output #f))
(define b (another-output 'discard))
(define before
  (list (output-port? a) (void? (write-byte 65 b))
        (write-bytes #"ABC" b) (void? (flush-output b))))
(define (location p)
  (call-with-values (lambda () (port-next-location p)) list))
(define position-before (list (file-position* a) (location a) (port-counts-lines? a)))
(port-count-lines! b)
(void (write-string "aλ\nb" a))
(displayln (list 'discard-output-property-location position-before
                 (list (file-position* b) (location b) (port-counts-lines? b))))
(define status-before
  (list (observe (lambda () (port-closed? a))) (observe (lambda () (port-closed? b)))))
(define closed (observe (lambda () (void? (close-output-port a)))))
(define new-alias (another-output #f))
(define repeated (observe (lambda () (void? (close-output-port new-alias)))))
(define after
  (list (observe (lambda () (write-byte 65 b)))
        (observe (lambda () (write-bytes #"A" new-alias)))
        (observe (lambda () (write-string "λ" b)))
        (observe (lambda () (void? (flush-output new-alias))))
        (write-bytes #"" new-alias)
        (write-string "" b)))
(displayln (list 'close-output-property-discard before closed repeated after))
(displayln
 (list 'port-closed-property-discard status-before
       (list (observe (lambda () (port-closed? a)))
             (observe (lambda () (port-closed? b)))
             (observe (lambda () (port-closed? new-alias))))))
(displayln
 (list 'port-closed-property-empty-input
       (observe (lambda () (port-closed? (wrapped-input #f))))
       (observe (lambda () (port-closed? (duplex #f new-alias))))))

(define input-a (wrapped-input #f))
(define input-b (another-input 'empty))
(define input-before
  (list (port-closed? input-a) (port-closed? input-b)
        (eof-object? (read-byte input-b))))
(define input-closed (observe (lambda () (void? (close-input-port input-a)))))
(define new-input-alias (wrapped-input #f))
(displayln
 (list 'close-input-property-shared-empty input-before input-closed
       (port-closed? input-a) (port-closed? input-b) (port-closed? new-input-alias)
       (observe (lambda () (void? (close-input-port input-b))))
       (observe (lambda () (read-byte new-input-alias)))))
RKT
  )

(define module-header
  #<<RKT
#lang webracket/base
(require (only-in webracket/primitives
                  catch open-input-file open-output-file
                  unsafe-struct-set! unsafe-struct-ref check-range-generic
                  struct->list struct->vector recompile-linklet
                  make-instance instance-variable-value instance-set-variable-value!
                  fx-/wraparound unsafe-fx-/wraparound unsafe-flmin unsafe-flmax unsafe-fl/
                  unsafe-fxand unsafe-fxior unsafe-fxxor unsafe-fx< unsafe-fx<= unsafe-fx= unsafe-fx> unsafe-fx>=))
RKT
  )

(define namespace-value-source
  #<<RKT
(probe 'namespace-values
       (lambda ()
         (define ns (make-empty-namespace))
         (parameterize ([current-namespace ns])
           (apply namespace-set-variable-value! '(mutable 17))
           (apply namespace-set-variable-value! (list 'constant 23 #t ns #t))
           (list (namespace-variable-value-simple ns 'mutable)
                 (namespace-variable-value-simple ns 'constant)))))
RKT
  )

;; observe : path? list? -> (list/c integer? string? string?)
;;   Capture the compiler and guest transcripts independently.
(define (observe exe args)
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-directory repo]
                   [current-output-port stdout] [current-error-port stderr])
      (apply system*/exit-code exe (map ~a args))))
  (list status (get-output-string stdout) (get-output-string stderr)))

;; check-program! : string? string? list? list? -> void?
;;   Compile a fresh program and require exact output and empty stderr.
(define (check-program! label text rows extra)
  (define work (make-temporary-file "primitive-dispatch-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (define path (build-path work "main.rkt"))
      (display-to-file text path)
      (match-define (list status stdout stderr)
        (observe racket-exe (append (list "-y" (build-path repo "webracket.rkt")
                                          "--node" "--no-stdlib" "--no-io-format-provider" "--dest" work)
                                    extra (list path))))
      (unless (zero? status)
        (error 'primitive-dispatch "~a compilation failed\n~a~a" label stdout stderr))
      (define result (observe node (list (build-path work "main.js"))))
      (printf "~a actual output ~s\n" label result)
      (define expected-output
        (apply string-append (append (map (lambda (row) (format "~a\n" row)) rows) '("#<void>\n"))))
      (check-equal? result (list 0 expected-output "") label))
    (lambda () (delete-directory/files work))))

(module+ test
  (define cache (make-temporary-file "primitive-dispatch-cache-~a" 'directory local-root))
  (dynamic-wind
    void
    (lambda ()
      (for* ([module? '(#f #t)]
             [runtime '("--no-split-runtime" "--split-runtime")]
             [simplify? '(#f #t)])
        (define label (format "dispatch module=~a ~a simplify=~a" module? runtime simplify?))
        (define text (if module?
                         (string-append module-header "\n" source)
                         (string-append source "\n" namespace-value-source)))
        (define rows (if module? expected (append expected '((namespace-values (17 23))))))
        (define options
          (append (list runtime "--runtime-provider-cache-dir" cache)
                  (if simplify? '("--enable-simplify") '())))
        (define discard-label (string-append label " discard"))
        (define discard-text (if module?
                                 (string-append "#lang webracket/base\n(require (only-in webracket/primitives catch))\n" discard-close-source)
                                 discard-close-source))
        (test-case label
          (check-program! label text rows options))
        (test-case discard-label
          (check-program! discard-label discard-text
                          '((discard-output-property-location (4 (#f #f 5) #f) (9 (2 1 9) #t))
                            (close-output-property-discard (#t #t 3 #t) #t #t (closed closed closed closed 0 0))
                            (port-closed-property-discard (#f #f) (#t #t #t))
                            (port-closed-property-empty-input #f #f)
                            (close-input-property-shared-empty (#f #f #t) #t #t #t #t #t closed))
                          options))))
    (lambda () (delete-directory/files cache))))
