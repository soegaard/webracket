;; Bootstrap fixture: deliberately no module language or module imports.
(require-lib define)
(include/reader "bootstrap-include-body.rkt" read-syntax/skip-first-line)
(main-id 1)
