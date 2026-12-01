#lang racket/base

(provide regexp-error
         call-with-regexp-error-handler)

;; WebRacket adaptation: this private escape uses supported exception handling
;; instead of continuation prompts. Only parser/validator failures are caught;
;; unrelated exceptions and exceptions from the caller's handler propagate.
(struct regexp-compile-error (message))

;; regexp-error : string? any/c ... -> none/c
;;   Escape regexp construction with the parser or validator's formatted message.
(define (regexp-error fmt . args)
  (raise (regexp-compile-error (apply format fmt args))))

;; call-with-regexp-error-handler : (-> any) (string? -> any) -> any
;;   Catch private construction failures and run the handler outside this catch.
(define (call-with-regexp-error-handler thunk handler)
  (with-handlers ([regexp-compile-error?
                   (lambda (failure) (handler (regexp-compile-error-message failure)))])
    (thunk)))
