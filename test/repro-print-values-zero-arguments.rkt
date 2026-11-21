;; A direct zero-argument call must pass an empty argument container to Wasm.
;; It prints nothing and returns zero values, collected here as an empty list.
(format "~s" (call-with-values (lambda () (print-values)) list))
