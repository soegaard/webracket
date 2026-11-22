#lang racket

(require rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-extractor.rkt"
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt" provider-report->cache-datum))

(define-runtime-path repo "..")
(define work (simplify-path (make-temporary-file "artifact-recovery-~a" 'directory (build-path repo "local"))))
(define source (build-path work "lib.rkt"))
(define output (build-path work "private"))
(define package (build-path work "published"))
(define cache (build-path work "cache"))
(make-directory* package)
(display-to-file
 "#lang racket/base\n(require (for-syntax racket/base))\n(provide m answer (for-syntax answer))\n(displayln 'runtime-only)\n(define answer 41)\n(define (secret x) (+ x answer))\n(define-syntax-rule (m) (secret 1))\n(begin-for-syntax (displayln 'visit-only) (define answer 77))\n(module* child #f (provide result) (define result (secret 2))\n (module nested racket/base (provide n) (define n 9)))\n(module+ test (displayln 'test-only))\n"
 source)
(define family '())
(define-values (_report _descriptor _result)
  (compile-expansion-artifact source 'demo/lib output '() (hasheq) (hasheq)
                              #:family (lambda (rows) (set! family rows))))
(define paths
  (for/list ([row (in-list family)])
    (define from (hash-ref (caddr row) 'expansionInterface))
    (define to (build-path package (file-name-from-path from)))
    (copy-file from to)
    to))
(define directory (expansion-binary-path (car paths) (cadar family)))
(copy-file (expansion-binary-path (hash-ref (caddar family) 'expansionInterface) (cadar family)) directory)
(define source-unavailable (path-add-extension source #".unavailable"))
(define output-unavailable (path-add-extension output #".unavailable"))
(rename-file-or-directory source source-unavailable)
(rename-file-or-directory output output-unavailable)
(define forbidden (list source source-unavailable output output-unavailable))
(define guard
  (make-security-guard (current-security-guard)
    (lambda (who path modes)
      (when (and path (memq 'read modes))
        (define actual (simplify-path (path->complete-path path) #f))
        (for ([blocked (in-list forbidden)])
          (define relative (find-relative-path blocked actual))
          (when (or (equal? blocked actual) (and (relative-path? relative) (not (member 'up (explode-path relative)))))
            (error 'recovery-test "producer input read: ~a" path)))))
    (lambda args (void))))

;; recover : path? -> (values report? hash? hash?)
;;   Deny producer inputs and assert that no module body or transformer runs.
(define (recover path)
  (define out (open-output-string))
  (define err (open-output-string))
  (define-values (report d result)
    (parameterize ([current-security-guard guard] [current-output-port out] [current-error-port err])
      (recover-expansion-artifact path paths #:cache-directory cache)))
  (check-equal? (get-output-string out) "")
  (check-equal? (get-output-string err) "")
  (values report d result))

;; rewrite! : path? hash? -> void?
;;   Preserve the outer checksum while testing semantic metadata validation.
(define (rewrite! path d)
  (define value (hash-remove d 'manifest-hash))
  (display-to-file (format "~s\n" (hash-set value 'manifest-hash (artifact-digest value))) path #:exists 'replace))

(test-case "source-free recovery reproduces every original phase and submodule report without evaluation"
  (for ([path (in-list paths)] [row (in-list family)])
    (define-values (report d result) (recover path))
    (check-equal? (artifact-digest d) (artifact-digest (cadr row)))
    (check-equal? (artifact-digest (provider-report->cache-datum report)) (artifact-digest (provider-report->cache-datum (car row))))
    (check-equal? (hash-ref result 'recoveries) 1)
    (define-values (again _d cached) (recover path))
    (check-equal? (hash-ref cached 'recoveries) 0)
    (check-equal? (artifact-digest (provider-report->cache-datum again)) (artifact-digest (provider-report->cache-datum report)))))

(test-case "recovery cache corruption is rebuilt from the validated compiled directory"
  (define-values (_r _d old) (recover (car paths)))
  (display-to-file "invalid" (build-path cache (string-append (hash-ref old 'recoveryKey) ".rktd")) #:exists 'replace)
  (define-values (report _next rebuilt) (recover (car paths)))
  (check-equal? (hash-ref rebuilt 'recoveries) 1)
  (check-equal? (artifact-digest (provider-report->cache-datum report)) (artifact-digest (provider-report->cache-datum (caar family)))))

(test-case "cached reports never bypass compiled directory integrity checks"
  (define saved (file->bytes directory))
  (display-to-file "corrupt" directory #:exists 'replace)
  (check-exn #rx"directory digest mismatch" (lambda () (recover (car paths))))
  (display-to-file saved directory #:exists 'replace))

(test-case "missing family members and mismatched selected phases are rejected before recovery"
  (check-exn #rx"incomplete or mixed published module family"
             (lambda () (recover-expansion-artifact (car paths) '() #:cache-directory cache)))
  (define path (car paths))
  (define saved (file->bytes path))
  (rewrite! path (hash-set (read-expansion-interface path) 'code-phase 99))
  (check-exn #rx"inconsistent phase identity" (lambda () (recover path)))
  (display-to-file saved path #:exists 'replace))

(test-case "canonical MPI metadata and phase hashes must match the compiled directory"
  (define path (car paths))
  (define saved (file->bytes path))
  (define d (read-expansion-interface path))
  (rewrite! path (hash-set d 'module-path-indexes '#()))
  (check-exn #rx"cannot be recovered exactly" (lambda () (recover path)))
  (display-to-file saved path #:exists 'replace))

(test-case "stale dependency fingerprints are rejected even with a cached report"
  (define path (car paths))
  (define saved (file->bytes path))
  (rewrite! path (hash-set (read-expansion-interface path) 'dependency-key '((1 missing "stale"))))
  (check-exn #rx"stale published expansion" (lambda () (recover path)))
  (display-to-file saved path #:exists 'replace))

(test-case "compatible legacy phase manifests recover without private producer reports"
  (define saved (map file->bytes paths))
  (for ([path (in-list paths)])
    (rewrite! path (hash-remove (hash-set (read-expansion-interface path) 'version 3) 'module-path-indexes)))
  (for ([path (in-list paths)] [row (in-list family)])
    (define-values (report _d _result) (recover path))
    (check-equal? (artifact-digest (provider-report->cache-datum report)) (artifact-digest (provider-report->cache-datum (car row)))))
  (for ([path (in-list paths)] [bytes (in-list saved)]) (display-to-file bytes path #:exists 'replace)))

(test-case "legacy directories without recovery metadata work when their fingerprints are reconstructible"
  (define source (build-path work "legacy.rkt"))
  (display-to-file "#lang racket/base\n(provide answer)\n(define (answer) 42)\n" source)
  (define-values (original d result)
    (compile-expansion-artifact source 'demo/legacy (build-path work "legacy") '() (hasheq) (hasheq)))
  (define path (string->path (hash-ref result 'expansionInterface)))
  (rewrite! path (hash-remove (hash-remove (hash-set d 'version 3) 'module-path-indexes) 'source-location-base))
  (define unavailable (path-add-extension source #".unavailable"))
  (rename-file-or-directory source unavailable)
  (set! forbidden (append (list source unavailable) forbidden))
  (define-values (report _d recovered) (recover path))
  (check-equal? (hash-ref recovered 'recoveries) 1)
  ;; Legacy files did not retain the context of diagnostic correlation paths.
  ;; Their executable datum and import/export interface must still match.
  (for ([field (in-list (list webify-module-report-phase0-linklet-datum
                             webify-module-report-phase0-imports webify-module-report-phase0-exports))])
    (check-equal? (artifact-digest (field original)) (artifact-digest (field report)))))
