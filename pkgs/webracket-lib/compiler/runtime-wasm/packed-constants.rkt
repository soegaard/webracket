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
      [(or (list* 'func (? symbol? name) _)
           (list 'import _ _ (list* 'func (? symbol? name) _)))
       (hash-set! declared-names name #t)]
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
        (define pools
          (for/hasheq ([segment (in-list segments)]) (values (cadr segment) #t)))
        (define helpers '())
        (define packed-forms
          (for/list ([form (in-list forms)]
                     #:unless (match form
                                [`(data ,name ,_ ...) (hash-has-key? locations name)]
                                [_ #f]))
            (match (rewrite form)
              [`(func $initialize-split-runtime-constants! ,body ...)
               (define-values (instructions readers) (compact-initializers body pools declared-names))
               (set! helpers readers)
               `(func $initialize-split-runtime-constants! ,@instructions)]
              [other other])))
        `(,@header
           ,@(reverse segments)
           ,@packed-forms
           ,@helpers)])]))

;; Each reader consumes an offset and a byte count and leaves the next offset
;; below the converted object. global.set pops only the object. No mutable
;; scratch global or extra allocation is needed, even for nested initialization.
(struct slice (kind pool offset size target) #:transparent)

;; initializer-slice : datum? hash? -> (or/c slice? #f)
;;   Recognize the three compiler-owned conversions without moving other effects.
(define (initializer-slice form pools)
  (match form
    [`(global.set ,target (call ,converter ,source))
     (define-values (kind data)
       (match* (converter source)
         [('$string->symbol `(call $i8array->string ,raw)) (values 'symbol raw)]
         [('$i8array->string raw)                         (values 'string raw)]
         [('$i8array->immutable-bytes raw)               (values 'bytes raw)]
         [(_ _)                                         (values #f #f)]))
     (match data
       [`(array.new_data $I8Array ,(? symbol? pool)
                         (i32.const ,(? exact-nonnegative-integer? offset))
                         (i32.const ,(? exact-nonnegative-integer? size)))
        (and (hash-ref pools pool #f) (slice kind pool offset size target))]
       [_ #f])]
    [_ #f]))

;; constant-reader : symbol? symbol? symbol? -> list?
;;   Generate a private cursor reader for one conversion and passive segment.
(define (constant-reader name kind pool)
  (define raw `(array.new_data $I8Array ,pool (local.get 0) (local.get 1)))
  `(func ,name (param i32 i32) (result i32 (ref eq))
         (i32.add (local.get 0) (local.get 1))
         ,(case kind
            [(bytes)  `(call $i8array->immutable-bytes ,raw)]
            [(string) `(call $i8array->string ,raw)]
            [(symbol) `(call $string->symbol (call $i8array->string ,raw))])))

;; compact-initializers : list? hash? hash? -> (values list? list?)
;;   Share readers across long contiguous runs, restarting at gaps or chunk boundaries.
(define (compact-initializers body pools declared-names)
  (define next-id 0)
  ;; fresh-reader : -> symbol?
  ;;   Avoid collisions with existing imports and definitions.
  (define (fresh-reader)
    (define name (string->symbol (format "$constant-reader.~a" next-id)))
    (set! next-id (add1 next-id))
    (if (hash-has-key? declared-names name) (fresh-reader) name))
  (define readers (make-hash))
  (define helpers '())
  (define out '())
  ;; emit! : datum? -> void?
  ;;   Accumulate instructions in reverse execution order.
  (define (emit! instruction)
    (set! out (cons instruction out)))
  (let loop ([rest body])
    (unless (null? rest)
      (define first (initializer-slice (car rest) pools))
      (cond
        [first
         (match-define (slice kind pool start _ _) first)
         (define-values (run tail)
           (let collect ([pending rest] [offset start] [items '()])
             (match (and (pair? pending) (initializer-slice (car pending) pools))
               [(and item (slice (== kind) (== pool) (== offset) size _))
                (collect (cdr pending) (+ offset size) (cons item items))]
               [_ (values (reverse items) pending)])))
         (cond
           ;; Amortize the extra function body and type entry over several loads.
           [(< (length run) 8)
            (for ([_ (in-list run)] [form (in-list rest)]) (emit! form))]
           [else
            (define reader
              (hash-ref! readers (cons kind pool)
                         (lambda ()
                           (define name (fresh-reader))
                           (set! helpers (cons (constant-reader name kind pool) helpers))
                           name)))
            (emit! `(i32.const ,start))
            (for ([item (in-list run)])
              (emit! `(call ,reader (i32.const ,(slice-size item))))
              (emit! `(global.set ,(slice-target item))))
            (emit! '(drop))])
         (loop tail)]
        [else (emit! (car rest)) (loop (cdr rest))])))
  (values (reverse out) (reverse helpers)))
