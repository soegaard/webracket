#lang racket/base

(require racket/file
         racket/path
         racket/runtime-path
         racket/string
         racket/system
         rackunit)

(define-runtime-path repo-root "..")
(define-runtime-path main-file "test-sxml-lib.rkt")

;; check-sxml-module : path? path? path? string? -> void?
;;   Compile the SXML module fixture and verify its final assertion sentinel exactly.
(define (check-sxml-module source cwd dest runtime)
  (define stdout (open-output-string))
  (define stderr (open-output-string))
  (define status
    (parameterize ([current-directory cwd]
                   [current-output-port stdout]
                   [current-error-port stderr])
      (system*/exit-code
       (find-executable-path "racket") "-y"
       (path->string (build-path repo-root "webracket.rkt"))
       runtime "--dest" (path->string dest) "-r" (path->string source))))
  (check-equal? status 0 (get-output-string stderr))
  (check-equal? (get-output-string stderr) "")
  (check-equal? (get-output-string stdout) "12345\n#<void>\n")
  (printf "sxml-module-output: ~a ~a ~s\n"
          runtime (file-name-from-path source) (get-output-string stdout)))

(test-case "SXML module works from repository and unrelated source directories"
  (define local-root (build-path repo-root "local"))
  (make-directory* local-root)
  (define dest (make-temporary-file "sxml-module-~a" 'directory local-root))
  (define outside (make-temporary-file "sxml-outside-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (define source (build-path outside "outside-sxml.rkt"))
      ;; Preserve the same module import when moving the fixture outside the repo.
      (call-with-output-file source
        (lambda (out)
          (display
           (string-replace (file->string main-file)
                           "\"../pkgs/webracket/sxml.rkt\""
                           (format "(file ~s)"
                                   (path->string (build-path repo-root "pkgs" "webracket" "sxml.rkt"))))
           out)))
      (for ([runtime (in-list '("--no-split-runtime" "--split-runtime"))])
        (check-sxml-module main-file repo-root dest runtime)
        (check-sxml-module source outside dest runtime)))
    (lambda ()
      (delete-directory/files dest)
      (delete-directory/files outside))))

(module+ main (void))
