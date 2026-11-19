;; Discarding the result of car must still raise its contract error.
(displayln (begin (car #f) 42))
