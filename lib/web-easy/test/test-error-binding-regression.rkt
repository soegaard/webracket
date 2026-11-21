;; Bootstrap include/reader regression: deliberately no modules.
(require-lib define)
(include/reader "error-binding-body.rkt" read-syntax/skip-first-line)
