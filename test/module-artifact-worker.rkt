#lang racket/base

;; Fresh-process test driver. The guard makes dependency isolation observable:
;; even an attempted read from an earlier build fails, including cached bytecode.
(require racket/file racket/list racket/path racket/string)

(define args (vector->list (current-command-line-arguments)))
(define tool (path->complete-path (car args)))
(define denied
  (map (lambda (path) (simplify-path (path->complete-path path) #f))
       (call-with-input-file (cadr args) read)))
(define parent (current-security-guard))
(define guard
  (make-security-guard
   parent
   (lambda (who path modes)
     (when (and path (memq 'read modes))
       (define actual (path->string (simplify-path (path->complete-path path) #f)))
       (for ([directory (in-list denied)])
         (define prefix (path->string directory))
         (when (or (equal? actual prefix) (string-prefix? actual (string-append prefix "/")))
           (error 'artifact-isolation "forbidden dependency read by ~a: ~a" who path)))))
   (lambda args (void))))

(parameterize ([current-security-guard guard]
               [current-command-line-arguments (list->vector (cddr args))])
  (dynamic-require `(submod ,tool main) #f))
