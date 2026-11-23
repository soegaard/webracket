#lang webracket/base
(require (prefix-in p: "exports.rkt") (prefix-in user: "shadow.rkt")
         (for-syntax racket/base))

;; host-message : syntax? -> syntax?
;;   Exercise native host formatting while runtime formatting uses artifacts.
(define-syntax (host-message stx)
  (datum->syntax stx (format "host:~a" 7)))
(displayln (host-message))
(displayln (p:format "~a|~s|~v|~x|~c|~~" 'ok '(1 2) 'value 255 #\Z))
(displayln (equal? (p:format "a~\n    b") "ab"))
(define out (open-output-string))
(p:fprintf out "~x/~a" 255 42)
(parameterize ([current-output-port out]) (p:printf "/~x" 254))
(parameterize ([current-error-port out]) (p:eprintf "/~x" 253))
(displayln (equal? (get-output-string out) "ff/42/fe/fd"))
(displayln (user:format 43))
(displayln (with-handlers ([exn:fail:contract? (lambda (e) #t)]) (p:format "~q" 1) #f))
(displayln (with-handlers ([exn:fail:contract? (lambda (e) #t)]) (p:format "~a") #f))
(displayln (with-handlers ([exn:fail:contract? (lambda (e) #t)]) (p:fprintf 42 "x") #f))
(displayln (p:format "~a" #t))
