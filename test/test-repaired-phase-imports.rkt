#lang racket

(require rackunit racket/runtime-path
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/webify/module-extractor.rkt"
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt" provider-report->cache-datum))

(define-runtime-path repo "..")
(define-runtime-path repro "repro-native-reexport/render.rkt")
(define work (simplify-path (make-temporary-file "repaired-phase-imports-~a" 'directory (build-path repo "local"))))
(define source (build-path work "render.rkt"))
(define private (build-path work "private"))
(define published (build-path work "published"))
(define cache (build-path work "recovery-cache"))
(copy-file repro source)
(define-values (report descriptor result)
  (compile-expansion-artifact source 'app/render private '() (hasheq) (hasheq)))

(test-case "the format repro keeps its repaired import through phase selection"
  (check-not-false (member '((format format)) (webify-module-report-phase0-imports report)))
  (check-equal? (hash-ref result 'expansions) 1)
  (define-values (again _d warm)
    (compile-expansion-artifact source 'app/render private '() (hasheq) (hasheq)))
  (check-equal? (hash-ref warm 'expansions) 0)
  (check-equal? (artifact-digest (provider-report->cache-datum report)) (artifact-digest (provider-report->cache-datum again))))

(test-case "source-free recovery retains repaired imports and reuses the recovered report"
  (make-directory* published)
  (define from (hash-ref result 'expansionInterface))
  (define interface (build-path published (file-name-from-path from)))
  (copy-file from interface)
  (copy-file (expansion-binary-path from descriptor) (expansion-binary-path interface descriptor))
  (define hidden (path-add-extension source #".unavailable"))
  (rename-file-or-directory source hidden)
  (define guard
    (make-security-guard (current-security-guard)
      (lambda (who path modes)
        (when (and path (memq 'read modes))
          (define actual (simplify-path (path->complete-path path) #f))
          (for ([blocked (in-list (list source hidden private))])
            (define relative (find-relative-path blocked actual))
            (when (or (equal? actual blocked) (and (relative-path? relative) (not (member 'up (explode-path relative)))))
              (error 'repaired-import-test "producer input read by ~a: ~a" who path)))))
      (lambda args (void))))
  (parameterize ([current-security-guard guard])
    (for ([expected '(1 0)])
      (define-values (recovered d r) (recover-expansion-artifact interface (list interface) #:cache-directory cache))
      (check-equal? (hash-ref r 'recoveries) expected)
      (check-equal? (artifact-digest d) (artifact-digest descriptor))
      (check-equal? (artifact-digest (provider-report->cache-datum recovered)) (artifact-digest (provider-report->cache-datum report))))))
