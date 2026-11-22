#lang racket

(require rackunit
         "../pkgs/webracket-lib/compiler/build-modules.rkt"
         "../pkgs/webracket-lib/compiler/module-artifact.rkt")

(test-case "scoped declaration reuse never hides a staged interface replacement"
  (define directory (make-temporary-file "build-interface-validation-~a" 'directory))
  (define path (build-path directory "module.wri"))
  (define descriptor (hasheq 'version 2 'kind 'module 'id 'example/value 'target 'node
                             'runtime-abi "test-abi" 'exports '((n example/value n)) 'wasm "unit.wasm"))
  (parameterize ([current-module-interface-cache (make-hash)])
    (write-module-interface! path descriptor)
    (define before (read-module-interface path))
    (check-eq? before (read-module-interface path))
    (write-module-interface! path (hash-set descriptor 'exports '((changed example/value changed))))
    (define after (read-module-interface path))
    (check-not-equal? (hash-ref before 'interface-hash) (hash-ref after 'interface-hash))
    (check-equal? (hash-ref after 'exports) '((changed example/value changed)))
    (check-equal? (car (hash-ref (current-module-interface-cache) path)) (artifact-file-digest path))))

(test-case "published indexes cannot redirect consumers into a producer checkout"
  (define directory (make-temporary-file "build-index-validation-~a" 'directory))
  (define path (build-path directory "index.rktd"))
  (for ([reference (in-list (list "../producer/core.wri" (path->string (build-path directory "core.wri"))))])
    (call-with-output-file path
      (lambda (out) (write (hasheq 'format 'webracket-build-index 'version 1 'core reference 'modules (hasheq)) out))
      #:exists 'replace)
    (check-exn #rx"artifact index path must remain inside its package" (lambda () (read-build-index path)))))
