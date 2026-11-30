#lang racket
(require rackunit racket/runtime-path racket/linklet
         "../pkgs/webracket-lib/compiler/expansion-artifact.rkt"
         "../pkgs/webracket-lib/compiler/module-artifact.rkt"
         "../pkgs/webracket-lib/compiler/opaque-module-extraction.rkt")
(define-runtime-path repo "..")
(define work (make-temporary-file "expansion-validation-~a" 'directory (build-path repo "local")))

;; fixture! : string? string? -> path?
;;   Put each source in the same logical directory as its catalog declarations.
(define (fixture! name text)
  (define path (build-path work (string-append name ".rkt")))
  (display-to-file text path #:exists 'replace)
  path)

;; expand! : path? symbol? list? [hash?] [hash?] -> (values report? hash? hash?)
;;   Exercise host-only publication without a core or Wasm artifact.
(define (expand! source id dependencies [runtime (hasheq)] [aliases (hasheq)]) ; Defaults: no runtime imports or aliases.
  (compile-expansion-artifact source id (build-path work (format "~a-output" (file-name-from-path source)))
                              dependencies runtime aliases))

;; rewrite! : path? hash? -> void?
;;   Change one declared property while keeping the manifest integrity check valid.
(define (rewrite! path descriptor)
  (define d (hash-remove descriptor 'manifest-hash))
  (display-to-file (format "~s\n" (hash-set d 'manifest-hash (artifact-digest d))) path #:exists 'replace))

(define a-source (fixture! "a" "#lang racket/base\n(provide answer)\n(define answer 1)\n"))
(define b-source (fixture! "b" "#lang racket/base\n(provide answer)\n(define answer 2)\n"))
(define-values (_a a a-result) (expand! a-source 'demo/a '()))
(define-values (_b b b-result) (expand! b-source 'demo/b '()))
(define a-path (string->path (hash-ref a-result 'expansionInterface)))
(define b-path (string->path (hash-ref b-result 'expansionInterface)))

(test-case "published expansion bytes are Racket's serializable directory"
  (define code (parameterize ([read-accept-compiled #t])
                 (call-with-input-file (expansion-binary-path a-path a) read)))
  (check-true (linklet-directory? code))
  (check-true (hash-has-key? (linklet-bundle->hash (hash-ref (linklet-directory->hash code) #f)) 0)))

(test-case "Racket compatibility and manifest integrity are checked before loading code"
  (define copy (build-path work "invalid.wre"))
  (rewrite! copy (hash-set a 'host '(incompatible-host)))
  (check-exn #rx"incompatible Racket expansion host" (lambda () (read-expansion-interface copy)))
  (display-to-file (format "~s" (hash-set a 'expansion-hash "wrong")) copy #:exists 'replace)
  (check-exn #rx"manifest fingerprint mismatch" (lambda () (read-expansion-interface copy))))

(test-case "old keyword-worker compilation policies require rebuilding the artifact"
  (define copy (build-path work "old-provider-policy.wre"))
  (check-equal? (hash-ref a 'compilation-policy) 'opaque-module-imports)
  (rewrite! copy (hash-remove a 'compilation-policy))
  (check-exn #rx"incompatible provider compilation policy; rebuild artifact"
             (lambda () (read-expansion-interface copy)))
  (rewrite! copy (hash-set a 'native-declaration 'fixture/native))
  (check-exn #rx"incompatible provider compilation policy; rebuild artifact"
             (lambda () (read-expansion-interface copy))))

(test-case "catalog alias changes invalidate expansion even with unchanged source"
  (define source (fixture! "consumer" "#lang racket/base\n(require fixture/lib)\n(provide result)\n(define result answer)\n"))
  (define-values (_before _d before) (expand! source 'demo/consumer (list a-path b-path) (hasheq) (hasheq 'fixture/lib a-source)))
  (define-values (_cached _dc cached) (expand! source 'demo/consumer (list a-path b-path) (hasheq) (hasheq 'fixture/lib a-source)))
  (check-equal? (hash-ref cached 'expansions) 0)
  (define-values (_after d after) (expand! source 'demo/consumer (list a-path b-path) (hasheq) (hasheq 'fixture/lib b-source)))
  (check-equal? (hash-ref after 'expansions) 1)
  (check-equal? (hash-ref d 'requires) '((0 demo/b))))

(test-case "corrupt dependency directories are rejected even on cache hits"
  (define binary (expansion-binary-path a-path a))
  (define original (file->bytes binary))
  (display-to-file #"corrupt" binary #:exists 'replace)
  (check-exn #rx"directory digest mismatch"
             (lambda () (expand! (build-path work "consumer.rkt") 'demo/consumer (list a-path b-path))))
  (display-to-file original binary #:exists 'replace))

(test-case "shifted value-only imports require an executable expansion artifact"
  (define source (fixture! "shifted" "#lang racket/base\n(require (for-syntax racket/base \"runtime.rkt\"))\n(define-syntax (m stx) (datum->syntax stx answer))\n(m)\n"))
  (check-exn #rx"shifted import requires an expansion artifact"
             (lambda ()
               (expand! source 'demo/shifted '()
                        (hasheq 'demo/runtime
                                (cons (build-path work "runtime.wri")
                                      (hasheq 'exports '((answer demo/runtime answer)) 'interface-hash "runtime")))))))

(test-case "missing catalog entries never fall back to dependency source"
  (define source (fixture! "missing" "#lang racket/base\n(require \"a.rkt\")\nanswer\n"))
  (check-exn #rx"local dependency has no published interface"
             (lambda () (expand! source 'demo/missing '()))))

(test-case "user submodules and negative phases retain their compiled declarations"
  (define source (fixture! "submodules" "#lang racket/base\n(module nested racket/base)\n"))
  (define-values (_ d result) (expand! source 'demo/submodules '()))
  (check-equal? (hash-ref d 'family-members)
                (list 'demo/submodules (module-id 'demo/submodules '(nested))))
  (check-equal? (hash-ref result 'expansions) 1)
  (define negative (fixture! "negative" "#lang racket/base\n(require (for-template racket/base))\n"))
  (define-values (_negative negative-d negative-result) (expand! negative 'demo/negative '()))
  (check-equal? (hash-ref negative-result 'expansions) 1)
  (check-equal? (hash-ref negative-d 'runtime-initializations) '()))

(test-case "submodule metadata rejects mixed file identities even with a valid manifest hash"
  (define source (fixture! "family" "#lang racket/base\n(module child racket/base (provide n) (define n 1))\n"))
  (define-values (_ d result) (expand! source 'demo/family '()))
  (define path (string->path (hash-ref result 'expansionInterface)))
  (define invalid (build-path (path-only path) "invalid.wre"))
  (define bad-descriptors
    (list (hash-set d 'file-id 'other/file)
          (hash-set d 'submodule-path '(child))
          (hash-set d 'family-members (list 'demo/family (module-id 'other/file '(child))))))
  (for ([bad (in-list bad-descriptors)])
    (rewrite! invalid bad)
    (check-exn #rx"inconsistent module family identity" (lambda () (read-expansion-interface invalid)))))

(test-case "runtime submodule interfaces validate their structured identity without reading binaries"
  (define path (build-path work "child.wri"))
  (define id (module-id 'demo/family '(child)))
  (define d (write-module-interface! path
                (hasheq 'version 3 'kind 'module 'id id 'runtime-abi "core" 'target 'node
                        'exports '() 'wasm "unavailable.wasm")))
  (check-equal? (read-module-interface path) d)
  (check-equal? (hash-ref d 'file-id) 'demo/family)
  (check-equal? (hash-ref d 'submodule-path) '(child))
  (display-to-file (format "~s" (hash-set d 'submodule-path '(different))) path #:exists 'replace)
  (check-exn #rx"inconsistent submodule identity" (lambda () (read-module-interface path))))

(test-case "phase dependency cycles are rejected before evaluating artifacts"
  (define saved-a (file->bytes a-path))
  (define saved-b (file->bytes b-path))
  (rewrite! a-path (hash-set a 'requires '((1 demo/b))))
  (rewrite! b-path (hash-set b 'requires '((1 demo/a))))
  (check-exn #rx"expansion dependency cycle"
             (lambda () (expand! (build-path work "consumer.rkt") 'demo/consumer (list a-path b-path))))
  (display-to-file saved-a a-path #:exists 'replace)
  (display-to-file saved-b b-path #:exists 'replace))

(test-case "relocated directories preserve macro bindings and separate visiting from instantiation"
  (define source (fixture! "native" "#lang racket/base\n(provide m result)\n(displayln \"native-init\")\n(define (private-helper x) (+ x x))\n(define result 6)\n(define-syntax-rule (m) (private-helper 3))\n"))
  (define-values (_ d result) (expand! source 'demo/native '()))
  (check-equal? (hash-ref result 'expansionOutput) "")
  (define manifest (string->path (hash-ref result 'expansionInterface)))
  (define code (parameterize ([read-accept-compiled #t]) (call-with-input-file (expansion-binary-path manifest d) read)))
  (delete-file source)
  (define virtual (simplify-path (build-path work "relocated/native.rkt") #f))
  (define ns (make-base-namespace))
  (define base (current-module-name-resolver))
  (define resolver
    (case-lambda
      [(spec from stx load?)
       (define resolved (base spec from stx #f))
       (if (equal? (resolved-module-path-name resolved) virtual) resolved (base spec from stx load?))]
      [(name namespace) (base name namespace)]))
  (define out (open-output-string))
  (define guard
    (make-security-guard (current-security-guard)
      (lambda (who path modes)
        (when (and path (memq 'read modes)
                   (member (simplify-path (path->complete-path path) #f) (list (simplify-path source #f) virtual)))
          (error 'artifact-test "dependency source read: ~a" path)))
      (lambda args (void))))
  (parameterize ([current-namespace ns] [current-module-name-resolver resolver]
                 [current-security-guard guard] [current-output-port out])
    (parameterize ([current-module-declare-name (make-resolved-module-path virtual)]
                   [current-module-declare-source virtual])
      (eval code))
    (define consumer (compile `(module consumer racket/base
                                (require (file ,(path->string virtual)))
                                (provide answer) (define answer (m)))))
    (check-equal? (get-output-string out) "")
    (eval consumer)
    (check-equal? (get-output-string out) "")
    (check-equal? (dynamic-require ''consumer 'answer) 6)
    (check-equal? (get-output-string out) "native-init\n")))

(test-case "opaque runtime declarations preserve bindings named like declaration syntax"
  (define source (fixture! "opaque" "#lang racket/base\n(require (prefix-in r: \"runtime.rkt\"))\n(define value r:provide)\n"))
  (define-values (_ d result)
    (expand! source 'demo/opaque '()
             (hasheq 'demo/runtime
                     (cons (build-path work "runtime.wri")
                           (hasheq 'exports '((provide demo/runtime provide)) 'interface-hash "runtime")))))
  (check-equal? (hash-ref result 'expansionOutput) "")
  (check-equal? (hash-ref d 'requires) '((0 demo/runtime))))

(test-case "runtime interfaces pin their expansion generation without changing the Wasm ABI"
  (define d (read-expansion-interface a-path))
  (define runtime-d
    (hasheq 'exports (expansion-runtime-exports d) 'binding-map (hash-ref d 'binding-map)
            'expansion-manifest-hash "older-generation"))
  (check-exn #rx"artifact generation mismatch"
             (lambda () (expand! (build-path work "consumer.rkt") 'demo/consumer (list a-path)
                                (hasheq 'demo/a (cons (build-path work "a.wri") runtime-d)))))
  (check-exn #rx"invalid module identity"
             (lambda () (expand! a-source '../invalid '()))))

;; with-restored-file : path? (-> any/c) -> any/c
;;   Restore a deliberately damaged artifact even when an assertion fails.
(define (with-restored-file path thunk)
  (define bytes (file->bytes path))
  (define modified (file-or-directory-modify-seconds path))
  (dynamic-wind void thunk
                (lambda ()
                  (display-to-file bytes path #:exists 'replace)
                  (file-or-directory-modify-seconds path modified))))

(test-case "unchanged manifest contents reuse the validated descriptor"
  (define cache (make-hash))
  (define first (read-expansion-interface a-path #:cache cache))
  (for ([i (in-range 20)])
    (check-eq? (read-expansion-interface a-path #:cache cache) first))
  (check-eq? (read-expansion-interface (build-path (path-only a-path) 'same (file-name-from-path a-path)) #:cache cache) first)
  (check-equal? (hash-count cache) 1)
  (check-equal? first (read-expansion-interface a-path)))

(test-case "manifest reuse detects same-size corruption with a restored timestamp"
  (define cache (make-hash))
  (define first (read-expansion-interface a-path #:cache cache))
  (with-restored-file a-path
    (lambda ()
      (define modified (file-or-directory-modify-seconds a-path))
      (define bytes (file->bytes a-path))
      (define pos (caar (regexp-match-positions (string->bytes/utf-8 (hash-ref first 'manifest-hash)) bytes)))
      (bytes-set! bytes pos (if (= (bytes-ref bytes pos) 48) 49 48))
      (display-to-file bytes a-path #:exists 'replace)
      (file-or-directory-modify-seconds a-path modified)
      (check-exn #rx"manifest fingerprint mismatch"
                 (lambda () (read-expansion-interface a-path #:cache cache)))))
  (check-eq? (read-expansion-interface a-path #:cache cache) first))

(test-case "a valid replacement is revalidated and a missing cached manifest fails"
  (define path (build-path work "replacement.wre"))
  (define cache (make-hash))
  (rewrite! path a)
  (define first (read-expansion-interface path #:cache cache))
  (rewrite! path (hash-set a 'binding-hash "replacement"))
  (define next (read-expansion-interface path #:cache cache))
  (check-not-eq? first next)
  (check-equal? (hash-ref next 'binding-hash) "replacement")
  (delete-file path)
  (check-exn exn:fail:filesystem? (lambda () (read-expansion-interface path #:cache cache))))

(define leaf-source (fixture! "reuse-leaf" "#lang racket/base\n(provide answer)\n(define answer 42)\n(module test racket/base (error 'dormant \"must not run\"))\n"))
(define left-source (fixture! "reuse-left" "#lang racket/base\n(require \"reuse-leaf.rkt\")\n(provide left)\n(define left answer)\n"))
(define right-source (fixture! "reuse-right" "#lang racket/base\n(require \"reuse-leaf.rkt\")\n(provide right)\n(define right answer)\n"))
(define leaf-family '())
(define-values (_leaf leaf leaf-result)
  (compile-expansion-artifact leaf-source 'demo/reuse-leaf (build-path work "reuse-leaf-output") '() (hasheq) (hasheq)
                              #:family (lambda (rows) (set! leaf-family (map (lambda (row) (hash-ref (caddr row) 'expansionInterface)) rows)))))
(define-values (_left left left-result) (expand! left-source 'demo/reuse-left leaf-family))
(define-values (_right right right-result) (expand! right-source 'demo/reuse-right leaf-family))
(define leaf-path (hash-ref leaf-result 'expansionInterface))
(define left-path (hash-ref left-result 'expansionInterface))
(define right-path (hash-ref right-result 'expansionInterface))
(define reuse-paths (append leaf-family (list left-path right-path)))
(for-each delete-file (list leaf-source left-source right-source))

;; discover-expand! : string? (-> symbol? void?) -> (values report? hash? hash?)
;;   Replay overlapping dependency replies with producer sources unavailable.
(define (discover-expand! name before-reply)
  (define source (fixture! name "#lang racket/base\n(require \"reuse-left.rkt\" \"reuse-right.rkt\")\n(provide result)\n(define result (+ left right))\n"))
  (define calls (make-hasheq))
  (define-values (report d result)
    (compile-expansion-artifact source (string->symbol (string-append "demo/" name))
                                (build-path work (string-append name "-output")) '() (hasheq) (hasheq)
      #:cache? #f
      #:discover
      (lambda (spec owner host-only?)
        (define target
          (match spec
            ["reuse-leaf.rkt" 'demo/reuse-leaf]
            ["reuse-left.rkt" 'demo/reuse-left]
            ["reuse-right.rkt" 'demo/reuse-right]
            [_ #f]))
        (and target
             (begin
               (hash-update! calls target add1 0)
               (before-reply target)
               (list target reuse-paths))))))
  (check-true (> (apply + (hash-values calls)) 1))
  (values report d result))

(test-case "overlapping discovery reuses a source-free diamond including its dormant submodule"
  (define cache (make-hash))
  (define-values (_ d result)
    (parameterize ([current-expansion-interface-cache cache])
      (discover-expand! "reuse-consumer" void)))
  (check-equal? (hash-ref result 'expansionOutput) "")
  (check-equal? (sort (hash-ref d 'requires) symbol<? #:key cadr)
                '((0 demo/reuse-left) (0 demo/reuse-right)))
  (for ([path (in-list reuse-paths)])
    (check-eq? (read-expansion-interface path #:cache cache)
               (cdr (hash-ref cache (simplify-path (path->complete-path path) #f))))))

(test-case "repeated discovery still rejects a changed identity with a valid manifest"
  (define replies 0)
  (with-restored-file left-path
    (lambda ()
      (check-exn #rx"conflicting expansion identity"
        (lambda ()
          (discover-expand! "reuse-conflict"
            (lambda (_)
              (set! replies (add1 replies))
              (when (= replies 2) (rewrite! left-path (hash-set left 'binding-hash "conflicting"))))))))))

(test-case "repeated discovery still rejects a damaged directory behind a cached manifest"
  (define binary (expansion-binary-path leaf-path leaf))
  (define replies 0)
  (with-restored-file binary
    (lambda ()
      (check-exn #rx"directory digest mismatch"
        (lambda ()
          (discover-expand! "reuse-corrupt-directory"
            (lambda (_)
              (set! replies (add1 replies))
              (when (= replies 2)
                (define modified (file-or-directory-modify-seconds binary))
                (define bytes (file->bytes binary))
                (bytes-set! bytes 0 (bitwise-xor (bytes-ref bytes 0) 1))
                (display-to-file bytes binary #:exists 'replace)
                (file-or-directory-modify-seconds binary modified)))))))))

(test-case "discovered artifacts with stale phase inputs are rejected"
  (with-restored-file right-path
    (lambda ()
      (rewrite! right-path (hash-set right 'dependency-key '((0 demo/reuse-leaf "stale"))))
      (check-exn #rx"stale expansion dependency"
                 (lambda () (discover-expand! "reuse-stale" void))))))

(test-case "recovery rechecks directories across calls sharing validation caches"
  (define binary (expansion-binary-path leaf-path leaf))
  (parameterize ([current-expansion-interface-cache (make-hash)]
                 [current-expansion-host-digests (make-hash)])
    (define-values (_ _d _result) (recover-expansion-artifact leaf-path leaf-family))
    (with-restored-file binary
      (lambda ()
        (display-to-file #"corrupt" binary #:exists 'replace)
        (check-exn #rx"directory digest mismatch"
                   (lambda () (recover-expansion-artifact leaf-path leaf-family)))))))

(printf "Expansion validation artifacts: ~a\n" work)
