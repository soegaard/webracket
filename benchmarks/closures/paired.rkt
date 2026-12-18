#lang racket/base

;; Build the same benchmark sources with two WebRacket installations. Each
;; compiler keeps its own provider caches and expansion batch.
(require json racket/file racket/list racket/port racket/runtime-path racket/string racket/system rackunit
         (only-in "run.rkt" selected-jobs prepare! reader-job?))

(define-runtime-path repo "../..")
(define initial-count 4)
(define repeat-count 16)
(define threshold 3)

(define-runtime-path parent "../../local/closure-benchmarks")

;; resolve-commit : string? -> string?
;;   Pin branch names before extracting either compiler.
(define (resolve-commit ref)
  (string-trim
   (with-output-to-string
     (lambda ()
       (unless (system* (find-executable-path "git") "rev-parse" "--verify" "--end-of-options"
                        (string-append ref "^{commit}"))
         (error 'resolve-commit "expected a Git revision, got ~s" ref))))))

;; export-compiler! : string? path? -> void?
;;   Export only tracked compiler and runner inputs, excluding local build products.
(define (export-compiler! commit dest)
  (make-directory dest)
  (define archive (build-path dest "source.tar"))
  (unless (and (system* (find-executable-path "git") "archive" "--format=tar" "-o" archive
                        commit "benchmarks/closures" "pkgs/webracket-lib" "pkgs/webracket"
                        "racket-src" "webracket.rkt")
               (system* (find-executable-path "tar") "-xf" archive "-C" dest))
    (error 'export-compiler! "failed to export ~a" commit))
  (delete-file archive))

;; call-with-compilers : string? string? (path? path? -> any) -> any
;;   Give both compilers equal-length paths and independent clean source trees.
(define (call-with-compilers baseline candidate proc)
  (define temp (make-temporary-file "sources-~a" 'directory parent))
  (define old (build-path temp "source-a"))
  (define new (build-path temp "source-b"))
  (dynamic-wind
    void
    (lambda ()
      (export-compiler! baseline old)
      (export-compiler! candidate new)
      (proc old new))
    (lambda () (delete-directory/files temp))))

;; load-runner : path? -> (values procedure? procedure?)
;;   Load compilation and expansion batching from the same revision.
(define (load-runner root)
  (define runner (build-path root "benchmarks" "closures" "run.rkt"))
  (values (dynamic-require runner 'compile!)
          (dynamic-require runner 'call-with-webracket-expansion-batch)))

;; build-pairs! : path? path? path? string? string? -> void?
;;   Warm both compilers, alternate order and independently recheck slow builds.
(define (build-pairs! before after work baseline candidate)
  (define-values (old-compile! old-batch) (load-runner before))
  (define-values (new-compile! new-batch) (load-runner after))
  (define base (build-path work "base"))
  (define final (build-path work "final"))
  (make-directory* work)
  (make-directory base)
  (make-directory final)
  (define jobs (selected-jobs (or (getenv "CLOSURE_CASES") "all")))
  (define cases (for/list ([job jobs]) (prepare! job base #:batches 36)))
  (define names (map (lambda (c) (hash-ref c 'name)) cases))
  (for ([n names])
    (define file (string-append n ".rkt"))
    (copy-file (build-path base file) (build-path final file)))

  ;; sample : procedure? path? string? -> pair?
  ;;   Count cumulative Racket allocation around the same warm compilation.
  (define (sample compile! dir name)
    (define start (current-memory-use 'cumulative))
    (define ms (compile! dir name))
    (cons ms (- (current-memory-use 'cumulative) start)))

  ;; measure : (listof string?) natural? -> (values hash? hash?)
  ;;   Keep adjacent builds paired. Rotate workloads without changing the order balance.
  (define (measure group rounds)
    (define rows (make-hash))
    (unless (null? group)
      (for ([i (in-range rounds)])
        (define offset (modulo (* 13 (quotient i 2)) (length group)))
        (for ([n (append (drop group offset) (take group offset))] [index (in-naturals)])
          (define first? (even? (+ index i)))
          (define pair
            (if first?
                (list (sample old-compile! base n) (sample new-compile! final n))
                (reverse (list (sample new-compile! final n) (sample old-compile! base n)))))
          (hash-update! rows (string->symbol n) (lambda (xs) (cons pair xs)) '()))
        (printf "Build round ~a/~a, ~a programs\n" (add1 i) rounds (length group))
        (flush-output)))
    ;; column : procedure? -> hash?
    ;;   Keep both metrics in chronological order with the baseline first.
    (define (column select)
      (for/hash ([(key rev) (in-hash rows)])
        (values key (for/list ([pair (in-list (reverse rev))]) (map select pair)))))
    (values (column car) (column cdr)))

  ;; middle : (listof real?) -> real?
  ;;   Take the median of an even number of observations.
  (define (middle xs)
    (define sorted (sort xs <))
    (define mid (quotient (length xs) 2))
    (/ (+ (list-ref sorted (sub1 mid)) (list-ref sorted mid)) 2))

  (define-values (initial allocations repeats repeat-allocations)
    (old-batch
     (lambda ()
       (new-batch
        (lambda ()
          (for ([n (remove-duplicates (filter values (list (first names) (findf reader-job? names))))])
            (old-compile! base n)
            (new-compile! final n))
          (define-values (first-pass bytes) (measure names initial-count))
          (define slow
            (for/list ([n names]
                       #:do [(define pairs (hash-ref first-pass (string->symbol n)))]
                       #:when (> (* 100 (middle (map second pairs)))
                                 (* (+ 100 threshold) (middle (map first pairs)))))
              n))
          (define-values (fresh fresh-bytes) (measure slow repeat-count))
          (values first-pass bytes fresh fresh-bytes))))))
  (check-equal? (hash-count initial) (length names))
  (call-with-output-file (build-path work "builds.json")
    (lambda (out)
      (write-json (hash 'baseline baseline 'candidate candidate
                        'allocations allocations 'repeat_allocations repeat-allocations
                        'cases cases 'initial initial 'repeats repeats 'racket (version)
                        'initial_count initial-count 'repeat_count repeat-count 'threshold threshold)
                  out))))

(module+ test
  (parameterize ([current-directory repo])
    (make-directory* parent)
    (when (or (directory-exists? (build-path repo ".git"))
              (file-exists? (build-path repo ".git")))
      (test-case "identical revisions use separate, symmetric clean archives"
        (define commit (resolve-commit "HEAD"))
        (define root #f)
        (call-with-compilers
         commit commit
         (lambda (a b)
           (set! root a)
           (check-not-equal? a b)
           (check-equal? (bytes-length (path->bytes a)) (bytes-length (path->bytes b)))
           (define driver "pkgs/webracket-lib/compiler/driver.rkt")
           (check-equal? (file->bytes (build-path a driver)) (file->bytes (build-path b driver)))
           (define extra "pkgs/webracket-lib/compiler/local.zo")
           (call-with-output-file (build-path a extra) void)
           (check-false (file-exists? (build-path b extra)))
           ;; A runner from the checkout or a shared module instance would
           ;; miss at least one of these revision-specific exports.
           (for ([dir (list a b)] [id '(1 2)])
             (call-with-output-file (build-path dir "benchmarks/closures/run.rkt")
               (lambda (out)
                 (displayln "#lang racket/base" out)
                 (displayln "(provide compile! call-with-webracket-expansion-batch)" out)
                 (fprintf out "(define (compile!) ~a)\n" id)
                 (fprintf out "(define (call-with-webracket-expansion-batch f) (f ~a))\n" id))
               #:exists 'truncate)
             (define-values (compile! batch) (load-runner dir))
             (check-equal? (compile!) id)
             (check-equal? (batch values) id))))
        (check-false (directory-exists? root))))
    (when (getenv "WEBRACKET_BASELINE")
      (define baseline (resolve-commit (getenv "WEBRACKET_BASELINE")))
      (define candidate (resolve-commit (or (getenv "WEBRACKET_CANDIDATE") "HEAD")))
      (define work (make-temporary-file "paired-~a" 'directory parent))
      (printf "Paired builds in ~a\n" (simplify-path work))
      (printf "Comparing ~a and ~a\n" baseline candidate)
      (flush-output)
      (call-with-compilers baseline candidate
        (lambda (a b) (build-pairs! a b work baseline candidate))))))
