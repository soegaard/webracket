;;; Store private undefined-binding names as UTF-8 and intern them on error.
;;; This avoids eager symbol initialization for names used only in diagnostics.
;;; For example, if a private binding named missing is read too early, the
;;; error helper decodes and interns missing before raising the original error.

#lang racket/base

(provide defer-private-undefined-diagnostics)

(require racket/match
         "constant-symbols.rkt"
         (only-in "../private/wasm-data.rkt" wasm-data))

(define diagnostic-data-name '$bytes-data:private-undefined-binding-names)
(define diagnostic-raiser '$raise-private-unbound-variable-reference)

;; defer-private-undefined-diagnostics : list? hash? list? -> (values list? list? list? list?)
;;   Rewrite error-only symbol uses and return the eager symbols, passive data and cold helper.
(define (defer-private-undefined-diagnostics forms diagnostic-symbols eager-symbols)
  (define candidates
    (for/hasheq ([(name sym) (in-hash diagnostic-symbols)])
      (values (symbol-global-name name) (list name sym))))
  (define private (hash-copy candidates))
  (define used (make-hasheq))
  (define shared
    (for/hasheq ([entry (in-list eager-symbols)]
                 #:when (hash-has-key? diagnostic-symbols (car entry)))
      (values (symbol-global-name (car entry)) #t)))
  (for ([name (in-hash-keys shared)]) (hash-remove! private name))

  ;; scan : datum? -> void?
  ;;   Exclude any diagnostic global mentioned outside the original raiser's operand.
  (define (scan form)
    (match form
      [`(call $raise-unbound-variable-reference (global.get ,name))
       (when (hash-has-key? candidates name) (hash-set! used name #t))]
      [(? symbol?) (hash-remove! private form)]
      [(cons first rest) (scan first) (scan rest)]
      [_ (void)]))
  (unless (hash-empty? private) (scan forms))

  (define names (open-output-bytes))
  (define locations
    (for/hasheq ([name (in-list (sort (hash-keys private) symbol<?))]
                 #:when (hash-has-key? used name))
      (define text (string->bytes/utf-8 (symbol->string (cadr (hash-ref private name)))))
      (define offset (file-position names))
      (write-bytes text names)
      (values name (list offset (bytes-length text)))))
  (define eager-diagnostics
    (for/list ([(name entry) (in-hash candidates)]
               #:unless (or (hash-has-key? private name) (hash-has-key? shared name)))
      entry))

  ;; rewrite : datum? -> datum?
  ;;   Pass a byte offset and length to the cold path, sharing unchanged subtrees.
  (define (rewrite form)
    (match form
      [`(call $raise-unbound-variable-reference (global.get ,name))
       (match (hash-ref locations name #f)
         [(list offset length) `(call ,diagnostic-raiser (i32.const ,offset) (i32.const ,length))]
         [_ form])]
      [(cons first rest)
       (define first* (rewrite first))
       (define rest* (rewrite rest))
       (if (and (eq? first first*) (eq? rest rest*)) form (cons first* rest*))]
      [_ form]))

  (define eager (append eager-diagnostics eager-symbols))
  (cond
    [(hash-empty? locations) (values forms eager '() '())]
    [else
     (values
      (rewrite forms)
      eager
      `((data ,diagnostic-data-name ,(wasm-data (get-output-bytes names))))
      `((func ,diagnostic-raiser
              (param $offset i32) (param $length i32) (result (ref eq))
              (return_call $raise-unbound-variable-reference
                (call $string->symbol
                  (call $i8array->string
                    (array.new_data $I8Array ,diagnostic-data-name
                                    (local.get $offset) (local.get $length))))))))]))

(module+ test
  (require rackunit
           (only-in "../private/wasm-data.rkt" wasm-data-ref))

  (define bindings (hasheq 'wr-top-level/private 'private
                           'wr-top-level/shared 'shared
                           'wr-top-level/other 'other))
  (define forms
    '((call $raise-unbound-variable-reference (global.get $symbol:wr-top-level/private))
      (call $raise-unbound-variable-reference (global.get $symbol:wr-top-level/shared))
      (call $raise-unbound-variable-reference (global.get $symbol:wr-top-level/other))
      (global.get $symbol:wr-top-level/other)))
  (define-values (rewritten eager data helpers)
    (defer-private-undefined-diagnostics forms bindings '((wr-top-level/shared shared))))
  (check-equal? (car rewritten)
                '(call $raise-private-unbound-variable-reference (i32.const 0) (i32.const 7)))
  (check-equal? (cdr rewritten) (cdr forms))
  (check-equal? eager '((wr-top-level/other other) (wr-top-level/shared shared)))
  (check-equal? (wasm-data-ref (caddar data)) #"private")
  (check-equal? (length helpers) 1))
