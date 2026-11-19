#lang racket/base

;; Pack compiler-owned passive constants only after linking and ownership
;; analysis. Runtime objects and globals retain their original identity.

(require racket/list
         racket/match
         racket/port
         "../private/wasm-data.rkt")

(provide pack-constant-data)

;; constant-segment-name? : any/c -> boolean?
;;   Recognize the compiler's individual passive constant declarations.
(define (constant-segment-name? name)
  (and (symbol? name)
       (regexp-match? #rx"^\\$(string|bytes|symbol)-data:" (symbol->string name))))

;; payload-bytes : any/c -> (or/c bytes? #f)
;;   Recover raw bytes without interpreting WAT escapes or character offsets.
(define (payload-bytes payload)
  (cond
    [(wasm-data? payload) (wasm-data-ref payload)]
    [(string? payload) (string->bytes/utf-8 payload)]
    [else #f]))

;; pack-constant-data : list? [#:chunk-size exact-positive-integer?] -> list?
;;   Pack safe constant slices into deterministic, module-local passive segments.
;;   The default chunk size is 1 MiB; an oversized constant gets its own segment.
(define (pack-constant-data module #:chunk-size [chunk-size (* 1024 1024)])
  (unless (exact-positive-integer? chunk-size)
    (raise-argument-error 'pack-constant-data "exact-positive-integer?" chunk-size))
  (define-values (header forms)
    (match module
      [(list* 'module (? symbol? name) forms) (values (list 'module name) forms)]
      [(list* 'module forms) (values '(module) forms)]))
  (define constants (make-hasheq))
  (define declared-names (make-hasheq))
  (for ([form (in-list forms)])
    (match form
      [`(data ,(? symbol? name) ,parts ...)
       (hash-set! declared-names name #t)
       (when (and (constant-segment-name? name) (andmap payload-bytes parts))
         (hash-set! constants name (apply bytes-append (map payload-bytes parts))))]
      [_ (void)]))
  (cond
    [(zero? (hash-count constants)) module]
    [else
     (define unsafe (make-hasheq))
     (define numeric-data-reference? #f)
     ;; inspect : datum? -> void?
     ;;   Keep independent drop/trap semantics and avoid changing numeric indices.
     (define (inspect form)
       (match form
         [`(array.new_data $I8Array ,(? symbol? name)
                           (i32.const ,offset) (i32.const ,length))
          #:when (hash-has-key? constants name)
          (unless (and (exact-nonnegative-integer? offset)
                       (exact-nonnegative-integer? length)
                       (<= (+ offset length) (bytes-length (hash-ref constants name))))
            (hash-set! unsafe name #t))]
         [`(,(or 'array.new_data 'array.init_data) ,_ ,(? exact-nonnegative-integer?) ,_ ...)
          (set! numeric-data-reference? #t)]
         [`(,(or 'memory.init 'data.drop) ,(? exact-nonnegative-integer?) ,_ ...)
          (set! numeric-data-reference? #t)]
         [`(memory.init ,(? symbol?) ,(? exact-nonnegative-integer?) ,_ ...)
          (set! numeric-data-reference? #t)]
         [(? symbol? name)
          (when (hash-has-key? constants name) (hash-set! unsafe name #t))]
         [(cons first rest) (inspect first) (inspect rest)]
         [_ (void)]))
     (for ([form (in-list forms)]
           #:unless (eq? (car form) 'data))
       (inspect form))
     (define names
       (sort (filter (lambda (name) (not (hash-has-key? unsafe name)))
                     (hash-keys constants))
             symbol<?))
     (cond
       [(or numeric-data-reference? (null? names)) module]
       [else
        (define locations (make-hasheq))
        (define segments '())
        (define next-index 0)
        (define output (open-output-bytes))
        (define size 0)
        (define populated? #f)
        ;; fresh-segment-name : -> symbol?
        ;;   Choose a pool identifier that cannot collide with an existing segment.
        (define (fresh-segment-name)
          (define name (string->symbol (format "$constant-pool.~a" next-index)))
          (set! next-index (add1 next-index))
          (if (hash-has-key? declared-names name) (fresh-segment-name) name))
        (define segment-name (fresh-segment-name))
        ;; flush! : -> void?
        ;;   Finish a populated pool, including a pool containing only empty values.
        (define (flush!)
          (when populated?
            (set! segments (cons `(data ,segment-name ,(wasm-data (get-output-bytes output))) segments))
            (set! output (open-output-bytes))
            (set! size 0)
            (set! populated? #f)
            (set! segment-name (fresh-segment-name))))
        (for ([name (in-list names)])
          (define payload (hash-ref constants name))
          (define length (bytes-length payload))
          (when (> (+ size length) chunk-size) (flush!))
          (hash-set! locations name (cons segment-name size))
          (write-bytes payload output)
          (set! size (+ size length))
          (set! populated? #t))
        (flush!)
        ;; rewrite : datum? -> datum?
        ;;   Translate byte slices, sharing all unchanged parts of the module.
        (define (rewrite form)
          (match form
            [`(array.new_data $I8Array ,name (i32.const ,offset) ,length)
             #:when (hash-has-key? locations name)
             (define location (hash-ref locations name))
             `(array.new_data $I8Array ,(car location)
                              (i32.const ,(+ (cdr location) offset)) ,length)]
            [(cons first rest)
             (define first* (rewrite first))
             (define rest*  (rewrite rest))
             (if (and (eq? first first*) (eq? rest rest*)) form (cons first* rest*))]
            [_ form]))
        `(,@header
           ,@(reverse segments)
           ,@(for/list ([form (in-list forms)]
                         #:unless (match form
                                    [`(data ,name ,_ ...) (hash-has-key? locations name)]
                                    [_ #f]))
               (rewrite form)))])]))
