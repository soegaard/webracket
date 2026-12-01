#lang racket

;; Installed ownership is resolved by Racket, never inferred from a sibling
;; checkout. Published identities do not contain the installation directory.
(provide installed-module-source installed-source-identity host-support-module? installed-host-module?)
(require setup/collects setup/dirs syntax/modresolve
         "module-identity.rkt" "webify/io-format-provider.rkt"
         (only-in "driver.rkt" webracket/base-language-provider-name? path-within?))

;; installed-host-module? : module-path? -> boolean?
;;   Recognize installed toolchain code without treating project collections as host tools.
(define (installed-host-module? spec)
  (define path (installed-module-source spec))
  (or (path-within? (find-collects-dir) path)
      (path-within? (find-pkgs-dir) path)))

;; host-support-module? : any/c -> boolean?
;;   Leave the language and its expansion machinery with the host compiler.
(define (host-support-module? name)
  (and (symbol? name)
       ;; The FFI facade declares a host-only placeholder. Its proven binding
       ;; origin is supplied by the core, just like webracket/primitives; making
       ;; it an opaque runtime provider hides that origin and compiles the stub.
       (or (memq name '(racket webracket/full racket/runtime-config webracket/private/ffi
                       webracket-lib/compiler/private/include-provider))
           (webracket/base-language-provider-name? name))))

;; installed-module-source : module-path? -> path?
;;   Use the active collection/package resolver without instantiating a module.
(define (installed-module-source spec)
  (define resolved (or (io-format-provider-source-path spec) (resolve-module-path spec #f)))
  (unless (path? resolved)
    (error 'build-modules "installed module has no source file: ~s" spec))
  (simplify-path (path->complete-path resolved) #f))

;; installed-source-identity : path? -> symbol?
;;   Derive a portable, unambiguous identity using the selected collection owner.
(define (installed-source-identity source)
  (or (io-format-provider-source-identity source)
      (collection-source-identity source)))

;; collection-source-identity : path? -> symbol?
;;   Identify ordinary installed dependencies through the active collection roots.
(define (collection-source-identity source)
  (define spec
    (parameterize ([current-library-collection-paths
                    (map (lambda (path) (simplify-path (path->complete-path path) #f)) (current-library-collection-paths))])
      (path->collects-relative source)))
  (unless (and (pair? spec) (eq? (car spec) 'collects))
    (error 'build-modules "dependency is outside the project and installed collections: ~a" source))
  (define parts (map bytes->string/utf-8 (cdr spec)))
  (define stem (path->string (path-replace-extension (last parts) #"")))
  (define id (string->symbol (string-join (append (drop-right parts 1) (list stem)) "/")))
  (unless (module-id-valid? id)
    (error 'build-modules "installed module name cannot be represented as an artifact identity: ~s" spec))
  id)
