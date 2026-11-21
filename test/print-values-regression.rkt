#lang racket/base

(require racket/match
         rackunit
         (only-in "../pkgs/webracket-lib/compiler/compiler.rkt" comp)
         "../pkgs/webracket-lib/compiler/private/parameters.rkt"
         (only-in "../pkgs/webracket-lib/compiler/runtime-wasm.rkt"
                  split-runtime-modules?
                  split-runtime-modules-program))

;; print-values-calls : any/c -> list?
;;   Find direct calls without depending on generated procedure names.
(define (print-values-calls form)
  (match form
    [(list (or 'call 'return_call) '$print-values _ ...) (list form)]
    [(cons a d) (append (print-values-calls a) (print-values-calls d))]
    [_ '()]))

(module+ test
  (for* ([split? (in-list '(#f #t))]
         [context (in-list '(tail non-tail effect))]
         [arguments (in-list '(() (1) (1 2 3)))])
    (test-case (format "split=~a ~a with ~a arguments" split? context (length arguments))
      (define call `(print-values ,@arguments))
      (define body
        (case context
          [(tail) call]
          [(non-tail) `(begin0 ,call (js-log "after"))]
          [(effect) `(begin ,call 42)]))
      (define compiled
        (parameterize ([current-split-runtime? split?]
                       [current-debug-allocations? #f]
                       [current-frontend-cache-enabled? #f])
          (comp (datum->syntax #f `(call-with-values (lambda () ,body) list)))))
      (define program
        (if (split-runtime-modules? compiled)
            (split-runtime-modules-program compiled)
            compiled))
      (define calls (print-values-calls program))
      ;; Every source arity uses exactly one Wasm argument. Checking the payload
      ;; also catches a second packing step when a call becomes a tail call.
      (define packed
        (if (null? arguments)
            '(array.new $Args (global.get $null) (i32.const 0))
            `(array.new_fixed $Args ,(length arguments)
                              ,@(for/list ([value (in-list arguments)])
                                  `(ref.i31 (i32.const ,(* 2 value)))))))
      (check-equal? calls
                    `((,(if (eq? context 'tail) 'return_call 'call) $print-values ,packed))))))
