#lang racket

(require rackunit
         file/glob
         (only-in racket/treelist treelist-add)
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" comp current-pass-dump-dir)
         "../pkgs/webracket-lib/compiler/private/parameters.rkt")

;; compile/anf : syntax? -> (values datum? datum?)
;;   Return the emitted Wasm and the ordinary compiler pipeline's ANF for this input.
(define (compile/anf source)
  (define dir (make-temporary-file "anf-let-values-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (define wasm
        (parameterize ([current-pass-dump-dir dir]
                       [current-enable-simplify? #f]
                       [current-frontend-cache-enabled? #f])
          (comp source)))
      (match-define (list anf) (glob (build-path dir "*-anormalize.sexp")))
      (values wasm (call-with-input-file anf read)))
    (lambda () (delete-directory/files dir))))

;; closure-storage? : datum? -> boolean?
;;   Find closure, environment, or argument storage allocations in a folded Wasm function.
(define (closure-storage? form)
  (match form
    [(list* 'struct.new (or '$Closure '$ArrayClosure '$Closure1 '$Closure2 '$Closure3 '$CaseClosure) _) #t]
    [(list* (or 'array.new_fixed 'array.new 'array.new_default) (or '$Free '$Args) _) #t]
    [(list parts ...) (ormap closure-storage? parts)]
    [_ #f]))

;; lifted-functions : datum? -> (listof datum?)
;;   Count each lifted body once, skipping its checked scalar entry adapter.
(define (lifted-functions wasm)
  (for/list ([form (in-list (cdr wasm))]
             #:when (match form
                      [(list* 'func label _)
                       (and (regexp-match? #rx"^\\$label\\." (~a label))
                            (not (match (last form)
                                   [`(return_call ,target ,_ ...)
                                    (equal? (~a target) (~a label ".scalar"))]
                                   [_ #f])))]
                      [_ #f]))
    form))

(test-case "add1 stays in its caller"
  (define-values (wasm anf)
    (compile/anf #'(lambda (x) (let ([y (add1 x)]) (cons y y)))))
  (match-define
    `(topbegin (#%expression (λ (,x) (let-values ([(,y) ,rhs]) (primapp cons ,use1 ,use2)))))
    anf)
  (check-equal? rhs `(primapp add1 ,x))
  (check-equal? (list use1 use2) (list y y))
  (define user-functions (lifted-functions wasm))
  (check-equal? (length user-functions) 1 "only the source lambda is lifted")
  (define caller (first user-functions))
  (check-not-false (member '$add1 (flatten caller)))
  (check-false (closure-storage? caller)))

(test-case "an empty binding group exposes its primitive inside the chosen branch"
  (define-values (_ anf)
    (compile/anf
     #'(lambda (x p)
         (if p
             (let ([y (let-values () (add1 x))]) (cons y y))
             #f))))
  (match-define
    `(topbegin (#%expression (λ (,x ,p) (if ,condition (let-values ([(,y) ,rhs]) ,body) '#f))))
    anf)
  (check-equal? condition p)
  (check-equal? rhs `(primapp add1 ,x))
  (check-equal? body `(primapp cons ,y ,y)))

(for ([kind '(call treelist read)]
      [initializer (list #'(input) #'(treelist-add input v) #'input)]
      [terminal (list #'(values v) #'(values v) #'v)])
  (test-case (format "forwarding a ~a preserves both bindings without an outer thunk" kind)
    (define-values (_ anf)
      (compile/anf
       #`(lambda (v input)
           (let ([x (let ([v #,initializer]) #,terminal)])
             (cons x v)))))
    (match-define
      `(topbegin (#%expression
                  (λ (,outer ,input)
                    (let-values ([(,inner) ,rhs])
                      (let-values ([(,x) ,forward]) ,body)))))
      anf)
    (check-not-equal? inner outer)
    (check-equal? rhs (case kind
                        [(call)    `(scoped-rhs (app ,input))]
                        [(treelist) `(primapp treelist-add ,input ,outer)]
                        [(read)    input]))
    (check-equal? forward (if (eq? kind 'read) inner `(primapp values ,inner)))
    (check-equal? body `(primapp cons ,x ,outer))))

(test-case "each binding clause keeps its own computation and scope"
  (define-values (_ anf)
    (compile/anf
     #'(lambda (x p call)
         (if p
             (let-values ([(x) 7] [(alias) x] [(nested) (+ x (* x x))]
                          [(called) (call x)] [(callbacks) (list (lambda () x))]
                          [(later) (lambda () x)] [(vec) (vector x)])
               (list x alias nested called callbacks later vec))
             #f))))
  (match-define
    `(topbegin
      (#%expression
       (λ (,x ,_ ,call)
         (if ,_
             (let-values ([(,inner-x) '7] [(,alias-name) ,alias] [(,nested-name) ,nested]
                          [(,called-name) ,called] [(,callbacks-name) ,callbacks]
                          [(,later-name) ,later] [(,vec-name) ,vec])
               ,result)
             '#f))))
    anf)
  (check-not-equal? inner-x x)
  (check-equal? alias x)
  (match-define `(scoped-rhs (let-values ([(,temp) ,product]) ,sum)) nested)
  (check-equal? product `(primapp * ,x ,x))
  (check-equal? sum `(primapp + ,x ,temp))
  (check-equal? called `(scoped-rhs (app ,call ,x)))
  (check-equal? callbacks `(scoped-rhs (primapp list (λ () ,x))))
  (check-equal? later `(λ () ,x))
  (check-equal? vec `(primapp vector ,x))
  (check-equal? result
                `(primapp list ,inner-x ,alias-name ,nested-name ,called-name
                               ,callbacks-name ,later-name ,vec-name)))

(test-case "a source binding exposed inside an operand stays inside the scoped RHS"
  (define-values (_ anf)
    (compile/anf
     #'(lambda (x)
         (let ([result (sub1 (let ([t (add1 x)]) t))])
           (cons result x)))))
  (match-define
    `(topbegin (#%expression (λ (,x) (let-values ([(,result) ,rhs]) ,body))))
    anf)
  (match-define `(scoped-rhs (let-values ([(,t) ,init]) ,compute)) rhs)
  (check-equal? init `(primapp add1 ,x))
  (check-equal? compute `(primapp sub1 ,t))
  (check-equal? body `(primapp cons ,result ,x)))

(test-case "a source let-values at the head of an RHS uses the single-clause guard"
  (define-values (_ anf)
    (compile/anf
     #'(lambda (get)
         (let ([first (let-values ([(x y) (get)]) (cons x y))])
           (let ([second (let-values ([(x y) (get)]) (cons x y))]
                 [previous first])
             (cons previous second))))))
  (match-define
    `(topbegin (#%expression
                (λ (,get)
                  (let-values ([(,first) (scoped-rhs ,single)])
                    (let-values ([(,second) (closedapp (λ () ,grouped))]
                                 [(,previous) ,alias])
                      ,result)))))
    anf)
  (for ([rhs (in-list (list single grouped))])
    (match-define `(let-values ([(,x ,y) (scoped-rhs (app ,source))]) ,body) rhs)
    (check-equal? source get)
    (check-equal? body `(primapp cons ,x ,y)))
  (check-equal? alias first)
  (check-equal? result `(primapp cons ,previous ,second)))

(test-case "the callback escapes in its port and the zero-value sequence stays scoped"
  (define-values (wasm anf)
    (compile/anf
     #'(lambda (base notify tag)
         (let ([port (make-input-port 'tracked base base (lambda () (notify tag)))])
           (let-values ([() (begin (notify 'ready) (values))])
             port)))))
  (match-define
    `(topbegin (#%expression
                (λ (,base ,notify ,tag)
                  (let-values ([(,port) (scoped-rhs ,make-port)])
                    (let-values ([() (scoped-rhs ,sequence)]) ,returned)))))
    anf)
  (check-equal? make-port
                `(primapp make-input-port 'tracked ,base ,base (λ () (app ,notify ,tag))))
  (check-equal? sequence `(begin (app ,notify 'ready) (primapp values)))
  (check-equal? returned port)
  (check-equal? (length (lifted-functions wasm)) 2
                "the enclosing function and the captured port callback are lifted"))

(test-case "an empty group around a sequence needs no administrative closure"
  (define-values (wasm anf)
    (compile/anf
     #'(lambda (v x)
         (let-values ([() (let () (vector-set! v 0 x) (values))]) v))))
  (match-define
    `(topbegin (#%expression
                (λ (,v ,x) (let-values ([() (scoped-rhs ,sequence)]) ,returned))))
    anf)
  (check-equal? sequence
                `(let-values () (begin (primapp vector-set! ,v '0 ,x) (primapp values))))
  (check-equal? returned v)
  (check-equal? (length (lifted-functions wasm)) 1)
  (check-false (closure-storage? (first (lifted-functions wasm)))))

(test-case "named-loop, mutual-recursion and case-lambda initializers"
  (define-values (_ anf)
    (compile/anf
     #'(lambda (n)
         (let* ([single (let loop ([i n])
                          (if (zero? i) i (loop (sub1 i))))]
                [pair   (letrec ([a (lambda (k) (if (zero? k) 1 (b (sub1 k))))]
                                 [b (lambda (k) (if (zero? k) 2 (a (sub1 k))))])
                          (a n))]
                [callbacks (list (case-lambda [() n] [(k) k]))])
           (list single pair callbacks)))))
  (match-define
    `(topbegin (#%expression
                (λ (,n) (let-values ([(,single) (scoped-rhs ,loop-group)])
                          (let-values ([(,pair) (closedapp (λ () ,pair-group))])
                            (let-values ([(,callbacks) (closedapp (λ () (primapp list ,proc)))])
                              ,result))))))
    anf)
  (match-define `(local-loop ,loop ([,i ,initial]) ,loop-body) loop-group)
  (check-equal? initial n)
  (check-match loop-body
               `(let-values ([(,test) (primapp zero? ,(== i))])
                  (if ,test ,(== i)
                      (let-values ([(,next) (primapp sub1 ,(== i))])
                        (loop-jump ,(== loop) ,next)))))
  (match-define `(letrec-values ([(,a) (λ (,_k) ,_)] [(,b) (λ (,_j) ,_)]) ,first-call) pair-group)
  (check-equal? first-call `(app ,a ,n))
  (check-equal? (car proc) 'case-lambda)
  (check-equal? result `(primapp list ,single ,pair ,callbacks)))

(test-case "with-handlers scopes its operand temporaries and retains its body thunk"
  (define-values (wasm anf)
    (compile/anf
     #'(lambda (pred handle run)
         (let ([result (with-handlers ([pred handle]) (run))])
           (cons result result)))))
  (match-define
    `(topbegin (#%expression (λ (,pred ,handle ,run) (let-values ([(,result) ,rhs]) ,body))))
    anf)
  (match-define
    `(scoped-rhs (let-values ([(,preds) ,first]) (let-values ([(,handlers) ,second]) ,call)))
    rhs)
  (check-equal? first `(primapp list ,pred))
  (check-equal? second `(primapp list ,handle))
  (check-equal? call `(primapp catch* ,preds ,handlers (λ () (app ,run))))
  (check-equal? body `(primapp cons ,result ,result))
  (check-equal? (length (lifted-functions wasm)) 2
                "only the enclosing procedure and the protected body are lifted"))

(test-case "forwarding a scoped initializer keeps both bindings in the caller"
  (define-values (wasm anf)
    (compile/anf
     #'(lambda (x)
         (let ([result (let ([v (let-values () (cons (+ x 1) x))])
                         (values v))])
           (cons result x)))))
  (match-define
    `(topbegin (#%expression
                (λ (,x) (let-values ([(,inner) (scoped-rhs ,_)])
                          (let-values ([(,result) ,forward]) ,body)))))
    anf)
  (check-equal? forward `(primapp values ,inner))
  (check-equal? body `(primapp cons ,result ,x))
  (check-equal? (length (lifted-functions wasm)) 1
                "neither the nested initializer nor the forwarding binding needs a thunk"))

(test-case "skipping a scoped initializer skips its backing arrays"
  (define-values (wasm _)
    (compile/anf
     #'(lambda (take? x ch)
         (if take?
             (let ([v (let-values ()
                        (cons (vector x x)
                              (cons (string ch ch)
                                    (case-lambda [() x] [(y) (+ y x)]))))])
               (let ([result (vector v x)]) result))
             #f))))
  ;; backing-arrays : datum? -> (listof symbol?)
  ;;   Collect vector storage and the string and case-lambda initializers.
  (define (backing-arrays form)
    (match form
      [`(local.set ,_ (array.new ,type ,_ ...)) (list type)]
      [`(array.new_fixed $Array 2 ,_ ,_) '($Array)]
      [(list parts ...) (append-map backing-arrays parts)]
      [_ '()]))
  ;; taken-branches : datum? -> (listof datum?)
  ;;   Find the arm selected when the source argument is true.
  (define (taken-branches form)
    (match form
      [`(if ,_ ... (ref.eq (local.get ,_) (global.get $false)) (then ,_ ...) (else ,taken ...))
       (list taken)]
      [(list parts ...) (append-map taken-branches parts)]
      [_ '()]))
  (define fs (lifted-functions wasm))
  (match-define (list taken) (taken-branches fs))
  (define allocations (backing-arrays fs))
  ;; Two i32 arrays hold string codepoints and case arities. The other
  ;; initializers allocate the case arms and the element storage for both vectors.
  (check-equal? (sort allocations symbol<?) '($Array $Array $Array $I32Array $I32Array))
  (check-equal? (backing-arrays taken) allocations
                "every backing allocation must execute inside the taken branch"))
