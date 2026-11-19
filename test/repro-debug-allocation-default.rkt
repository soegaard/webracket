;; A direct call with no captured variables should need no debug instrumentation.
((lambda (x) x) 1)
