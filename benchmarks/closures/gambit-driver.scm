(declare (standard-bindings) (extended-bindings) (block))
(c-declare "#include <emscripten.h>")
(define bench-probe ((c-lambda () bool "___result = EM_ASM_INT({return +Module['benchProbe'];});")))
(define bench-counts (make-f64vector 72))

;; bench-mark : fixnum? -> void?
;;   Use a separate process to sample Gambit's cumulative allocated bytes.
(define (bench-mark i)
  (if bench-probe
      (##get-bytes-allocated! bench-counts i)
      (##c-code "EM_ASM({Module['benchMark']();}); ___RESULT = ___VOID;")))
