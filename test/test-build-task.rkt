#lang racket
(require rackunit "../pkgs/webracket-lib/compiler/build-task.rkt")

(test-case "suspended graph continuations resume once and preserve multiple values"
  (define external #f)
  (define entered 0)
  (define-values (a b)
    (call-with-build-tasks
     (lambda ()
       (set! entered (add1 entered))
       (set! external (make-build-task 'external))
       (await-build-task external))
     (lambda (block?)
       (when (and block? external)
         (complete-build-task! external '(values 41 42))))))
  (check-equal? (list a b entered) '(41 42 1)))

(test-case "diamond consumers share one completed graph task"
  (define visits 0)
  (check-equal?
   (call-with-build-tasks
    (lambda ()
      (define dependency (start-build-task 'shared (lambda () (set! visits (add1 visits)) 41)))
      (define left (start-build-task 'left (lambda () (await-build-task dependency))))
      (define right (start-build-task 'right (lambda () (add1 (await-build-task dependency)))))
      (list (await-build-task left) (await-build-task right)))
    (lambda (block?) (when block? (error 'test "unexpected external wait"))))
   '(41 42))
  (check-equal? visits 1))

(test-case "dynamic parameters and exceptions survive a dependency suspension"
  (define context (make-parameter 'outside))
  (check-exn #rx"inside"
    (lambda ()
      (call-with-build-tasks
       (lambda ()
         (define dependency
           (parameterize ([context 'inside])
             (start-build-task 'failing (lambda () (error 'test "~a" (context))))))
         (await-build-task dependency))
       (lambda (block?) (when block? (error 'test "unexpected external wait"))))))
  (check-eq? (context) 'outside))
