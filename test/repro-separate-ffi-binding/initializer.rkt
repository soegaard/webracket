#lang webracket/base
(require browser/document
         (only-in browser/element element-tag-name))
(provide tag)

;; Match the editor's DOM call during dependency initialization, before entry().
(define tag (element-tag-name (document-create-element 'main)))
(displayln "dom-wrapper-init")
