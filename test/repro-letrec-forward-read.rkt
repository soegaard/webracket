;; Reading y while initializing x must raise a variable-initialization error.
(displayln (letrec ([x y] [y 1]) x))
