; #lang webracket

;;;
;;; TEST SUITE FOR THE STANDARD LIBRARY
;;;

;; The standard library consists of the functions
;; which are implemented in WebRacket in `stdlib/`.

;; Run the test suite like this:
;;
;;   racket -t ../webracket.rkt -- -r test-stdlib.rkt 
;;

(list
 (list "ports"
       (let* ([original (current-output-port)]
              [port     (open-output-string)])
         (current-output-port port)
         (write-string "ok")
         (let ([after (current-output-port)]
               [text  (get-output-string port)])
           (current-output-port original)
           (and (eq? after port)
                (equal? text "ok"))))

       (let* ([original (current-output-port)]
              [port     (open-output-string)])
         (current-output-port port)
         (write-string "x")
         (reset-current-output-port!)
         (let* ([after (current-output-port)]
                [text  (get-output-string after)])
           (current-output-port original)
           (and (not (eq? after port))
                (string=? text ""))))

       (let* ([original (current-output-port)]
              [port     (open-output-string)])
         (current-output-port port)
         (write-string "flush" port)
         (let ([flushed (flush-output)]
               [text    (get-output-string port)])
           (current-output-port original)
           (and (void? flushed)
                (string=? text "flush"))))

       (let* ([original (current-output-port)]
              [port     (open-output-string)])
         (current-output-port port)
         (write-byte 65)
         (write-char #\B)
         (write-bytes #"CD")
         (let ([text (get-output-string port)])
           (current-output-port original)
           (string=? text "ABCD")))

       (let* ([original (current-error-port)]
              [port     (open-output-string)])
         (current-error-port port)
         (write-string "problem" (current-error-port))
         (let ([after (current-error-port)]
               [text  (get-output-string port)])
           (current-error-port original)
           (and (eq? after port)
                (string=? text "problem"))))

       (let* ([original (current-error-port)]
              [port     (open-output-string)])
         (current-error-port port)
         (write-string "discard" (current-error-port))
         (reset-current-error-port!)
         (let* ([after (current-error-port)]
                [text (get-output-string after)])
           (current-error-port original)
           (and (not (eq? after port))
                (string=? text ""))))

       (let* ([original (current-input-port)]
              [port     (open-input-string "hi")])
         (current-input-port port)
         (let ([after (current-input-port)]
               [first (read-char)])
           (current-input-port original)
           (and (eq? after port)
                (char=? first #\h))))

       (let* ([original (current-input-port)]
              [port     (open-input-string "data")])
         (current-input-port port)
         (reset-current-input-port!)
         (let* ([after (current-input-port)]
                [value (read-char after)])
           (current-input-port original)
           (and (not (eq? after port))
                (eof-object? value))))
       )

 
 (list "Exceptions"
       (list "struct constructors"
             (let* ([marks (current-continuation-marks)]
                    [value (exn "message" marks)])
               (and (exn? value)
                    (string=? (exn-message value) "message")
                    (eq? (exn-continuation-marks value) marks)))

             (let* ([marks (current-continuation-marks)]
                    [value (make-exn "other" marks)])
               (and (exn? value)
                    (string=? (exn-message value) "other")
                    (eq? (exn-continuation-marks value) marks)))

             (let* ([marks (current-continuation-marks)]
                    [value (exn:fail "boom" marks)])
               (and (exn:fail? value)
                    (exn? value)
                    (string=? (exn-message value) "boom")
                    (eq? (exn-continuation-marks value) marks)))

             (let* ([marks (current-continuation-marks)]
                    [value (make-exn:fail "explode" marks)])
               (and (exn:fail? value)
                    (exn? value)
                    (string=? (exn-message value) "explode")
                    (eq? (exn-continuation-marks value) marks)))))
      
 #;(list "Writing"

       (list "parameters"
             (let ([original (print-pair-curly-braces)])
               (print-pair-curly-braces #t)
               (let ([after (print-pair-curly-braces)])
                 (print-pair-curly-braces original)
                 (and (eq? original #f)
                      (eq? after #t))))
             (let ([original (print-mpair-curly-braces)])
               (print-mpair-curly-braces #t)
               (let ([after (print-mpair-curly-braces)])
                 (print-mpair-curly-braces original)
                 (and (eq? original #f)
                      (eq? after #t))))
             (let ([original (print-unreadable)])
               (print-unreadable #f)
               (let ([after (print-unreadable)])
                 (print-unreadable original)
                 (and (eq? original #t)
                      (eq? after #f))))
             (let ([original (print-graph)])
               (print-graph #t)
               (let ([after (print-graph)])
                 (print-graph original)
                 (and (eq? original #f)
                      (eq? after #t))))
             (let ([original (print-struct)])
               (print-struct #f)
               (let ([after (print-struct)])
                 (print-struct original)
                 (and (eq? original #t)
                      (eq? after #f))))
             (let ([original (print-box)])
               (print-box #f)
               (let ([after (print-box)])
                 (print-box original)
                 (and (eq? original #t)
                      (eq? after #f))))
             (let ([original (print-vector-length)])
               (print-vector-length #t)
               (let ([after (print-vector-length)])
                 (print-vector-length original)
                 (and (eq? original #f)
                      (eq? after #t))))
             (let ([original (print-hash-table)])
               (print-hash-table #f)
               (let ([after (print-hash-table)])
                 (print-hash-table original)
                 (and (eq? original #t)
                      (eq? after #f))))
             (let ([original (print-boolean-long-form)])
               (print-boolean-long-form #t)
               (let ([after (print-boolean-long-form)])
                 (print-boolean-long-form original)
                 (and (eq? original #f)
                      (eq? after #t))))
             (let ([original (print-reader-abbreviations)])
               (print-reader-abbreviations #t)
               (let ([after (print-reader-abbreviations)])
                 (print-reader-abbreviations original)
                 (and (eq? original #f)
                      (eq? after #t))))
             (let ([original (print-as-expression)])
               (print-as-expression #f)
               (let ([after (print-as-expression)])
                 (print-as-expression original)
                 (and (eq? original #t)
                      (eq? after #f))))
             (let ([original (print-syntax-width)])
               (print-syntax-width 10)
               (let ([after (print-syntax-width)])
                 (print-syntax-width original)
                 (and (= original 40)
                      (= after 10))))
             (let ([original (print-value-columns)])
               (print-value-columns 60)
               (let ([after (print-value-columns)])
                 (print-value-columns original)
                 (and (= original 79)
                      (= after 60))))
             (let ([original (current-write-relative-directory)])
               (current-write-relative-directory 'relative)
               (let ([after (current-write-relative-directory)])
                 (current-write-relative-directory original)
                 (and (eq? original #f)
                      (eq? after 'relative)))))
       
       (list "write"
             (equal? (call-with-output-string (λ (out) (write 42 out)))
                     "42")

             (equal? (call-with-output-string (λ (out) (write "abc" out)))
                     "\"abc\"")

             (let ([original (print-pair-curly-braces)])
               (print-pair-curly-braces #t)
               (let ([text (call-with-output-string (λ (out) (write '(1 2) out)))])
                 (print-pair-curly-braces original)
                 (string=? text "{1 2}")))
             
             (equal? (call-with-output-string (λ (out) (write #"hi" out)))
                     "#\"hi\""))

       (list "display"
             (equal? (call-with-output-string (λ (out) (display "abc" out)))
                     "abc")
             (equal? (call-with-output-string (λ (out) (display '#:sample out)))
                     "#:sample")
             (equal? (call-with-output-string (λ (out) (display '(1 2) out)))
                     "(1 2)"))

       (list "print"
             (equal? (call-with-output-string (λ (out) (print 'sample out)))
                     "'sample")
             
             (equal? (call-with-output-string (λ (out) (print '(1 2) out)))
                     "'(1 2)")
             
             (let ([original (print-as-expression)])
               (print-as-expression #f)
               (let ([text (call-with-output-string (λ (out) (print '(1 2) out)))])
                 (print-as-expression original)
                 (string=? text "(1 2)")))
             
             (equal? (call-with-output-string (λ (out) (print '#(1 2) out)))
                     "'#(1 2)")
             
             (let ()
               (struct hidden-point (x) #:transparent)
               (let* ([value (hidden-point 5)]
                      [port  (open-output-string)]
                      [original (print-struct)])
                 (print-struct #f)
                 (print value port)
                 (let ([text (get-output-string port)])
                   (print-struct original)
                   (string=? text "#<struct:hidden-point>")))))

       (list "newline variants"
             (equal? (call-with-output-string (λ (out) (writeln "abc" out)))
                     "\"abc\"\n")
             (equal? (call-with-output-string (λ (out) (displayln "abc" out)))
                     "abc\n")
             (equal? (call-with-output-string (λ (out) (println '(1 2) out)))
                     "'(1 2)\n"))

       (list "error handling and format"
             (let ([original (error-print-width)])
               (error-print-width 12)
               (let ([after (error-print-width)])
                 (error-print-width original)
                 (and (= original 1024)
                      (= after 12))))
             
             #;(string=? (default-error-value->string-handler '(1 2) 50)
                         "'(1 2)")
             
             (let ([original (error-print-width)])
               (error-print-width 5)
               (let ([text (format "~.a" "abcdef")])
                 (error-print-width original)
                 (string=? text "ab...")))
             
             (let ([original (error-value->string-handler)])
               (error-value->string-handler (λ (value width) "oops"))
               (let ([text (format "~e" 'ignored)])
                 (error-value->string-handler original)
                 (string=? text "oops"))))
       
       (list "fprintf family"
             (equal? (call-with-output-string
                      (λ (out)
                        (fprintf out "~a ~s ~v~%~b ~X ~c"
                                 '(1 2)
                                 "hi"
                                 '(1 2)
                                 5
                                 31
                                 #\A)))
                     "(1 2) \"hi\" '(1 2)\n101 1F A")
             
             #;(let ([port (open-output-string)])
                 (fprintf* port "~a" (list '(1 2)))
                 (string=? (get-output-string port) "(1 2)"))
             
             (let* ([original (current-output-port)]
                    [port (open-output-string)])
               (current-output-port port)
               (printf "hello" #f)
               (let ([text (get-output-string port)])
                 (current-output-port original)
                 (string=? text "hello")))
             
             (let* ([original (current-error-port)]
                    [port (open-output-string)])
               (current-error-port port)
               (eprintf "problem" #f)
               (let ([text (get-output-string port)])
                 (current-error-port original)
                 (string=? text "problem"))))
       )

 (list "Reading"
       (let ([read-from-string
              (lambda (text)
                (let ([port (open-input-string text)])
                  (with-handlers ([(λ _ #t)
                                   (λ e e)])
                    (read port))))])
         (and (equal? (read-from-string "()")           '())
              (equal? (read-from-string "(1 2)")        '(1 2))
              (equal? (read-from-string "[1 2 (3)]")    '(1 2 (3)))
              (equal? (read-from-string "{1 [2] (3)}")  '(1 (2) (3)))
              (equal? (read-from-string "#(1 (2) [3])") '#(1 (2) (3)))
              (equal? (read-from-string "#[1 (2) {3}]") '#(1 (2) (3)))
              (equal? (read-from-string "#{1 (2) [3]}") '#(1 (2) (3)))))

       (let ([read-from-string (lambda (text)
                                 (let ([port (open-input-string text)])
                                   (read port)))])
         (and (equal? (read-from-string "(a . b)")   (cons 'a 'b))
              (equal? (read-from-string "(1 2 . 3)") (cons 1 (cons 2 3)))))

       (let ([read-from-string (lambda (text)
                                 (let ([port (open-input-string text)])
                                   (read port)))])
         (and (equal? (read-from-string "'x")    '(quote x))
              (equal? (read-from-string "`x")    '(quasiquote x))
              (equal? (read-from-string ",x")    '(unquote x))
              (equal? (read-from-string "(,@x)") '((unquote-splicing x)))))
       
       (let* ([port (open-input-string "#; (1 2) 3")]
              [value (read port)]
              [after (read port)])
         (and (equal? value 3)
              (eof-object? after)))

       (let* ([port (open-input-string "#; 1")]
              [first (read port)]
              [second (read port)])
         (and (eof-object? first)
              (eof-object? second)))

       (let ([read-from-string (lambda (text)
                                 (let ([port (open-input-string text)])
                                   (read port)))])
         (and (equal? (read-from-string "#:foo")       '#:foo)
              (equal? (read-from-string "#:|bar baz|") '#:|bar baz|)
              (equal? (read-from-string "#%foo")       '#%foo)))

       
       (let ([read-from-string (lambda (text)
                                 (let ([port (open-input-string text)])
                                   (read port)))])
         (define expected "read: unexpected EOF: expected `)` to close `(`")
         (with-handlers ([exn:fail:read? (λ (e) (equal? (exn-message e) expected))]
                         [(λ _ #t)       (λ (e) 'fail)])
           (read-from-string "(")))

       (let ([read-from-string (lambda (text)
                                 (let ([port (open-input-string text)])
                                   (read port)))])
         (define expected "read: unexpected EOF: expected `]` to close `[`")
         (with-handlers ([exn:fail:read? (λ (e) (equal? (exn-message e) expected))]
                         [(λ _ #t)       (λ (e) 'fail)])
           (read-from-string "[")))

       (let ([read-from-string (lambda (text)
                                 (let ([port (open-input-string text)])
                                   (read port)))])
         (define expected "read: unexpected EOF: expected `}` to close `{`")
         (with-handlers ([exn:fail:read? (λ (e) (equal? (exn-message e) expected))]
                         [(λ _ #t)       (λ (e) 'fail)])
           (read-from-string "{"))))

 
 )
      
