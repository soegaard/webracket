#lang racket/base

(require rackunit
         racket/file
         racket/set
         (only-in "../pkgs/webracket-lib/compiler/driver.rkt"
                  assemble-split-runtime-sidecar/cached!
                  module-bridge-provider-compiled-fragment-cache-key)
         (only-in "../pkgs/webracket-lib/compiler/webify/provider-cache.rkt"
                  current-provider-cache-force?)
         (only-in "../pkgs/webracket-lib/compiler/private/parameters.rkt"
                  current-runtime-cache-dir))

(test-case "provider code and exported interface invalidate the compiled fragment cache"
  (define (key code exports)
    (module-bridge-provider-compiled-fragment-cache-key code #:interface-symbols exports))
  (define initial (key '(provider-v1) (seteq 'a 'b)))
  (check-equal? initial (key '(provider-v1) (seteq 'b 'a)))
  (check-not-equal? initial (key '(provider-v1) (seteq 'a)))
  (check-not-equal? initial (key '(provider-v2) (seteq 'a 'b)))
  (for ([options (in-list '(((tree-shake? #f) (ffi signature-a))
                            ((tree-shake? #t) (ffi signature-b))))])
    (check-not-equal?
     (module-bridge-provider-compiled-fragment-cache-key
      '(provider-v1) #:compiler-options '((tree-shake? #t) (ffi signature-a)))
     (module-bridge-provider-compiled-fragment-cache-key
      '(provider-v1) #:compiler-options options))))

(test-case "a provider binary cache hit skips code generation and assembly"
  (define work (make-temporary-file "provider-cache-regression-~a" 'directory))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-runtime-cache-dir work]
                     [current-provider-cache-force? #f])
        (define forces 0)
        (define assemblies 0)
        (define (module!)
          (set! forces (add1 forces))
          '(module (func $initialize (export "initialize"))))
        (define (assemble! module wat wasm)
          (set! assemblies (add1 assemblies))
          (display-to-file #"cached-provider" wasm #:exists 'replace)
          #t)
        (define (build! key)
          (assemble-split-runtime-sidecar/cached!
           module! (build-path work "provider.wat") (build-path work "provider.wasm")
           #f assemble! #:kind 'provider #:cache-key key))
        (check-true (build! '(provider-v1)))
        (check-equal? (list forces assemblies) '(1 1))
        (check-true (build! '(provider-v1)))
        (check-equal? (list forces assemblies) '(1 1))
        (check-equal? (file->bytes (build-path work "provider.wasm")) #"cached-provider")
        (check-true (build! '(provider-v2)))
        (check-equal? (list forces assemblies) '(2 2))))
    (lambda () (delete-directory/files work))))
