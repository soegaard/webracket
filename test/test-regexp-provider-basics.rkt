;; Regexp behavior moved out of the bootstrap-only test-basics suite.
;; Run through test-provider-result-tree-runner.rkt with the regexp provider.

(list
 (list "byte-regexp/envvar-name"
       (and (regexp-match? #rx#"^[^\0=]*$" #"PLTPLANETDIR")
            (regexp-match? #rx#"^[^\0=]*$" #"")
            (not (regexp-match? #rx#"^[^\0=]*$" #"A=B"))))
 (list "regexp literal values"
       (and (equal? (object-name #rx"a") "a")
            (equal? (object-name #px"a") "a")
            (equal? (object-name #rx#"a") #"a")
            (equal? (object-name #px#"a") #"a")
            (equal? (equal? #rx"a" #rx"a") #t)
            (equal? (equal? #rx"a" #px"a") #f)
            (equal? (equal? #rx#"a" #rx#"a") #t)
            (equal? (equal? #rx#"a" #px#"a") #f)))
 (list "regexp-match? bootstrap subset"
       (and (equal? (regexp-match? #rx"a" "cat") #t)
            (equal? (regexp-match? #rx"z" "cat") #f)
            (equal? (regexp-match? #rx"[.]" "x.y") #t)
            (equal? (regexp-match? #rx"[.]zo$" "x.zo") #t)
            (equal? (regexp-match? #rx"[.]zo$" "x.zot") #f)
            (equal? (regexp-match? #rx"^id(:|$)" "id:rest") #t)
            (equal? (regexp-match? #rx"^id(:|$)" "idea") #f)))
 (list "regexp-match? bounded single-digit pregexp"
       (and (equal? (regexp-match? #px"^[1-8]$" "2") #t)
            (equal? (regexp-match? #px"^[1-8]$" "2.0") #f)
            (equal? (regexp-match? #px"^[1-8]$" "09") #f)))
 (list "byte-regexp bootstrap subset"
       (and (byte-regexp? (byte-regexp #"a"))
            (byte-pregexp? (byte-pregexp #"a"))
            (equal? (regexp-match? (byte-regexp #"a") #"cat") #t)
            (equal? (regexp-match? (byte-regexp #"z") #"cat") #f)
            (equal? (regexp-match? #rx#"[.]" #"x.y") #t)
            (equal? (regexp-match? #rx#"[.]zo$" #"x.zo") #t)
            (equal? (regexp-match? #rx#"[.]zo$" #"x.zot") #f)
            (equal? (regexp-match? #rx#"^id(:|$)" #"id:rest") #t)
            (equal? (regexp-match? #rx#"^id(:|$)" #"idea") #f)
            (equal? (regexp-match? #rx#"\0" #"abc") #f)))
 (list "regexp-match byte path-list bootstrap"
       (and (equal? (regexp-match (byte-regexp #"([^:]*):(.*)") #"/a:/b")
                    (list #"/a:/b" #"/a" #"/b"))
            (equal? (regexp-match (byte-regexp #"([^:]*):(.*)") #"/a")
                    #f)
            (equal? (regexp-match (byte-regexp #"([^;]*);(.*)") #"c;d")
                    (list #"c;d" #"c" #"d"))))
 (list "regexp-match string captures bootstrap"
       (and (equal? (regexp-match #px"^([1-8]),([1-8])$" "2,2")
                    (list "2,2" "2" "2"))
            (equal? (regexp-match #px"^([1-8]),([1-8])$" "8,1")
                    (list "8,1" "8" "1"))
            (equal? (regexp-match #px"^([1-8]),([1-8])$" "2,9") #f)
            (equal? (regexp-match #px"^([1-8]),([1-8])$" "22") #f)))
 (list "regexp-match-positions matrix-environment bootstrap"
       (and (equal?
             (regexp-match-positions
              #px"\\\\begin\\{(array|matrix|pmatrix|bmatrix|Bmatrix|vmatrix|Vmatrix|smallmatrix|cases)\\}"
              "\\begin{matrix}")
             (list (cons 0 14) (cons 7 13)))
            (equal?
             (regexp-match-positions
              #px"\\\\begin\\{(array|matrix|pmatrix|bmatrix|Bmatrix|vmatrix|Vmatrix|smallmatrix|cases)\\}"
              "x\\begin{pmatrix}")
             (list (cons 1 16) (cons 8 15)))
            (equal?
             (regexp-match-positions
              #px"\\\\begin\\{(array|matrix|pmatrix|bmatrix|Bmatrix|vmatrix|Vmatrix|smallmatrix|cases)\\}"
              "\\begin{Bmatrix}")
             (list (cons 0 15) (cons 7 14)))
            (equal?
             (regexp-match-positions
              #px"\\\\begin\\{(array|matrix|pmatrix|bmatrix|Bmatrix|vmatrix|Vmatrix|smallmatrix|cases)\\}"
              "\\begin{not-a-matrix}")
             #f)))
 (list "regexp-replace bootstrap subset"
       (and (equal? (regexp-replace #rx"\n" "a\nb" " ") "a b")
            (equal? (regexp-replace* #rx"-" "a-b-c" "_") "a_b_c")
            (equal? (regexp-replace #rx"z" "abc" "x") "abc"))))
