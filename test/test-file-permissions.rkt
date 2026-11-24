;; Bootstrap-only checks for positional file options and VFS permission metadata.
(define permissions-root "/tmp/file-permissions-fixture")
(make-directory* permissions-root)
(define permissions-counter 0)

;; permission-path : -> string?
;;   Allocate a distinct path for each operation without consulting the host filesystem.
(define (permission-path)
  (set! permissions-counter (+ permissions-counter 1))
  (string-append permissions-root "/file-" (number->string permissions-counter)))

;; permission-bits : path-string? -> exact-nonnegative-integer?
;;   Compare portable permission bits, excluding native file-type bits.
(define (permission-bits path)
  (bitwise-and (file-or-directory-permissions path 'bits) #o777))

;; permission-contract? : (-> any/c) string? -> boolean?
;;   Require a contract error that identifies the operation and permission range.
(define (permission-contract? thunk who)
  (with-handlers ([exn:fail:contract?
                   (lambda (e)
                     (and (string-contains? (exn-message e) who)
                          (string-contains? (exn-message e) "integer-in 0 65535")))])
    (thunk)
    #f))

(define permission-options
  (list '() '(binary) '(binary error) (list 'binary 'error #o600)
        (list 'binary 'error #o600 'replace-permissions)))

;; check-output-writer : procedure? -> (listof boolean?)
;;   Exercise every accepted arity through first-class invocation.
(define (check-output-writer writer)
  (map (lambda (options)
         (define path (permission-path))
         (define port #f)
         (define result
           (apply writer path
                  (lambda (out) (set! port out) (display "writer" out) 42)
                  options))
         (and (= result 42) (port-closed? port)
              (equal? (file->string path) "writer")
              (= (bitwise-and (permission-bits path) #o600) #o600)))
       permission-options))

(define permission-source (permission-path))
(call-with-output-file permission-source (lambda (out) (display "source" out))
                       'binary 'error #o600 'replace-permissions)

(list
 (list "creation and flush preserve requested permissions"
       (let* ([path (permission-path)]
              [out (open-output-file path 'binary 'error #o600)])
         (define created? (and (file-exists? path) (= (file-size path) 0)
                               (= (permission-bits path) #o600)))
         (display "a" out)
         (flush-output out)
         (define flushed? (and (= (permission-bits path) #o600)
                              (equal? (file->string path) "a")))
         (display "b" out)
         (close-output-port out)
         (and created? flushed? (= (permission-bits path) #o600)
              (equal? (file->string path) "ab"))))
 (list "append and truncate preserve existing permissions by default"
       (let ([path (permission-path)])
         (copy-file permission-source path)
         (define out (open-output-file path 'binary 'append #o640))
         (display "+" out)
         (close-output-port out)
         (define appended? (and (= (permission-bits path) #o600)
                                (equal? (file->string path) "source+")))
         (define truncated (open-output-file path 'binary 'truncate #o640 #f))
         (define empty? (= (file-size path) 0))
         (close-output-port truncated)
         (and appended? empty? (= (permission-bits path) #o600))))
 (list "explicit permission replacement and file replacement"
       (let ([path (permission-path)])
         (copy-file permission-source path)
         (define out (apply open-output-file (list path 'binary 'append #o640 'replace-permissions)))
         (define changed? (= (permission-bits path) #o640))
         (close-output-port out)
         (define replaced (open-output-file path 'binary 'replace #o600 #f))
         (close-output-port replaced)
         (and changed? (= (permission-bits path) #o600) (= (file-size path) 0))))
 (list "zero permission bits are a value"
       (let* ([path (permission-path)] [out (open-output-file path 'binary 'error 0 #t)])
         (display "x" out)
         (close-output-port out)
         (define zero? (= (permission-bits path) 0))
         (file-or-directory-permissions path #o600)
         (and zero? (equal? (file->string path) "x"))))
 (list "first-class callback wrappers" (check-output-writer call-with-output-file)
       (check-output-writer call-with-output-file*))
 (list "first-class current-output wrapper"
       (map (lambda (options)
              (define path (permission-path))
              (define old (current-output-port))
              (define result (apply with-output-to-file path (lambda () (display "current") 9) options))
              (and (= result 9) (eq? old (current-output-port))
                   (equal? (file->string path) "current")))
            permission-options))
 (list "star wrapper closes on exceptions without losing permission bits"
       (let ([path (permission-path)] [port #f])
         (define caught
           (with-handlers ([(lambda (v) (eq? v 'stop)) (lambda (_v) #t)])
             (call-with-output-file* path
               (lambda (out) (set! port out) (display "before" out) (raise 'stop))
               'binary 'error #o600 #t)
             #f))
         (and caught (port-closed? port) (= (permission-bits path) #o600)
              (equal? (file->string path) "before"))))
 (list "copy source bits and explicit bits"
       (let ([a (permission-path)] [b (permission-path)] [c (permission-path)])
         (copy-file permission-source a)
         (copy-file permission-source b #f #o640)
         (apply copy-file (list permission-source c #f #f #f))
         (and (= (permission-bits a) #o600) (= (permission-bits b) #o640)
              (= (permission-bits c) #o600) (equal? (file->string b) "source"))))
 (list "copy replacement flag distinguishes existing and new destinations"
       (let ([path (permission-path)] [fresh (permission-path)])
         (copy-file permission-source path #f #o640 #t)
         (copy-file permission-source path #t #o600 #f)
         (define retained? (= (permission-bits path) #o640))
         (copy-file permission-source path #t #f #t)
         (copy-file permission-source fresh #f #o640 #f)
         (and retained? (= (permission-bits path) #o600) (= (permission-bits fresh) #o640))))
 (list "reflected arities match first-class calls"
       (equal? (procedure-arity open-output-file) '(1 2 3 4 5))
       (equal? (procedure-arity copy-file) '(2 3 4 5))
       (equal? (procedure-arity call-with-output-file) '(2 3 4 5 6))
       (equal? (procedure-arity call-with-output-file*) '(2 3 4 5 6))
       (equal? (procedure-arity with-output-to-file) '(2 3 4 5 6)))
 (list "first-class wrappers reject arguments outside their finite ranges"
       (map (lambda (proc maximum)
              (with-handlers ([exn:fail:contract:arity? (lambda (_e) #t)])
                (apply proc (make-list (+ maximum 1) #f))
                #f))
            (list open-output-file copy-file call-with-output-file call-with-output-file* with-output-to-file)
            '(5 5 6 6 6))
       (map (lambda (proc)
              (with-handlers ([exn:fail:contract:arity? (lambda (_e) #t)])
                (apply proc '())
                #f))
            (list open-output-file copy-file call-with-output-file call-with-output-file* with-output-to-file)))
 (list "invalid permission values fail before creating a file"
       (map (lambda (bad)
              (define path (permission-path))
              (and (permission-contract? (lambda () (open-output-file path 'binary 'error bad)) "open-output-file")
                   (not (file-exists? path))))
            (list -1 65536 536870912 #f 1.5 'bad)))
 (list "copy validates permissions before changing the destination"
       (map (lambda (bad)
              (define path (permission-path))
              (and (permission-contract? (lambda () (copy-file permission-source path #f bad)) "copy-file")
                   (not (file-exists? path))))
            (list -1 65536 536870912 1.5 'bad)))
 (list "callback wrappers identify invalid permissions"
       (permission-contract? (lambda () (call-with-output-file (permission-path) void 'binary 'error -1)) "call-with-output-file")
       (permission-contract? (lambda () (call-with-output-file* (permission-path) void 'binary 'error -1)) "call-with-output-file*")
       (permission-contract? (lambda () (with-output-to-file (permission-path) void 'binary 'error -1)) "with-output-to-file")))
