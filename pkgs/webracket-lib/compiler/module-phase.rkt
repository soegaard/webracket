#lang racket

(provide phase-dependency-key phase-use-fingerprint phase-runtime-dependencies)
(require "module-artifact.rkt")

;; phase-use-fingerprint : symbol? (or/c exact-integer? #f) hash? -> string?
;;   Hash code that can execute at or above a phase, composing every import shift.
(define (phase-use-fingerprint id threshold catalog [active '()] [memo (make-hash)]) ; Defaults: fresh traversal and memo.
  (when (memq id active) (error 'expansion-artifact "expansion dependency cycle: ~a" id))
  (define d (hash-ref catalog id (lambda () (error 'expansion-artifact "missing expansion dependency: ~a" id))))
  (hash-ref! memo (list id threshold)
    (lambda ()
      (cond
        [(hash-has-key? d 'phase-code-hashes)
         (artifact-digest
          (list (hash-ref d 'binding-hash)
                (and threshold (hash-ref d 'phase-metadata-hash))
                (if threshold (filter (lambda (row) (>= (car row) threshold)) (hash-ref d 'phase-code-hashes)) '())
                (phase-dependency-key (hash-ref d 'requires) catalog threshold (cons id active) memo)))]
        [(hash-has-key? d 'expansion-hash)
         ;; Older artifacts lack individual phase fingerprints. Their whole-code
         ;; key is conservative for nonstandard shifts, without weakening validation.
         (cond [(not threshold) (artifact-digest (list (hash-ref d 'value-exports) (hash-ref d 'syntax-exports)))]
               [(= threshold 1) (hash-ref d 'expansion-hash)]
               [else (hash-ref d 'implementation-hash)])]
        [else (hash-ref d 'interface-hash)]))))

;; phase-dependency-key : list? hash? [phase?] [list?] -> list?
;;   A label shift is absorbing; integer shifts compose by subtraction.
(define (phase-dependency-key requires catalog [threshold 1] [active '()] [memo (make-hash)]) ; Defaults: expansion inputs and fresh traversal.
  (for/list ([row (in-list requires)])
    (match-define (list shift id) row)
    (unless (or (eq? shift #f) (exact-integer? shift))
      (error 'expansion-artifact "invalid dependency phase: ~s" shift))
    (define d (hash-ref catalog id (lambda () (error 'expansion-artifact "missing expansion dependency: ~a" id))))
    (when (and shift (not (zero? shift)) (not (hash-has-key? d 'expansion-hash))
               (not (hash-has-key? d 'phase-code-hashes)))
      (error 'expansion-artifact "shifted import requires an expansion artifact: ~a" id))
    (list shift id (phase-use-fingerprint id (and threshold shift (- threshold shift)) catalog active memo))))

;; phase-runtime-dependencies : symbol? exact-integer? hash? -> (listof symbol?)
;;   Traverse phase-only declarations to retain transitive runtime initialization.
(define (phase-runtime-dependencies id phase catalog)
  (define active '())
  (define memo (make-hash))
  ;; visit : symbol? exact-integer? -> (listof symbol?)
  ;;   Select real linklets, transparently crossing phases that have no code.
  (define (visit name selected)
    (when (memq name active) (error 'build-modules "runtime phase dependency cycle: ~a" name))
    (define d (hash-ref catalog name (lambda () (error 'build-modules "missing phase declaration: ~a" name))))
    (define unit (module-phase-id name selected))
    (cond
      [(member selected (hash-ref d 'code-phases '(0))) (list unit)]
      [else
       (dynamic-wind (lambda () (set! active (cons name active)))
                     (lambda () (hash-ref! memo (list name selected) (lambda () (dependencies d selected))))
                     (lambda () (set! active (cdr active))))]))
  ;; dependencies : hash? exact-integer? -> (listof symbol?)
  ;;   Follow native require order and omit label-only edges.
  (define (dependencies d selected)
    (remove-duplicates
     (append-map (lambda (row) (if (car row) (visit (cadr row) (- selected (car row))) '()))
                 (hash-ref d 'initialization-requires (lambda () (hash-ref d 'requires '()))))))
  (dependencies (hash-ref catalog (module-id-base id)) phase))
