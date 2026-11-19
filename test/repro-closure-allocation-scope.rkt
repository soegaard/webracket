;; f captures x but only needs a direct call with x as its environment argument.
(let ([x 1])
  (let ([f (lambda () x)])
    (f)))
