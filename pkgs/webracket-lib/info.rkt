#lang info

(define collection "webracket-lib")
(define compile-omit-paths '("compiler/legacy-stdlib"))
(define deps '("base"
               "compiler-lib"
               "math-lib"
               "nanopass"
               "libbrotli"
               "net-lib"
               "web-server-lib"))
(define build-deps '("rackunit-lib"))
(define pkg-desc "WebRacket compiler and runtime implementation support")
