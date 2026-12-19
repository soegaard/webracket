#lang racket/base
(require "../common/struct-star.rkt"
         "../common/parameter-like.rkt"
         "readtable-parameter.rkt")

(provide (struct*-out read-config)
         (struct-out read-config-state)
         current-read-config
         make-read-config
         read-config-update
         port+config->srcloc
         reading-at
         disable-wrapping
         keep-comment
         discard-comment
         reading-at/discard
         next-readtable)

(struct* read-config (readtable
                      next-readtable ; readtable to use for recursive reads
                      for-syntax?   ; impose restrictions on graphs, fxvectors, etc?
                      source
                      * wrap          ; wrapper applied to each datum, intended for syntax objects
                      read-compiled   ; for `#~`: input-port -> any/c
                      call-with-root-namespace ; around extension callback
                      dynamic-require ; for reader extensions: module-path sym -> any
                      module-declared? ; for `#lang`: module-path -> any/c
                      coerce        ; coerce for syntax or not: any boolean -> any
                      coerce-key    ; coerce unwrapped key for hash
                      * line
                      * col
                      * pos
                      * indentations  ; stack of `indentation` records
                      * keep-comment? ; make main dispatch return on comment
                      parameter-override ; hash of parameter -> value
                      parameter-cache   ; hash of parameter -> value
                      st)) ; other shared mutable state

(struct read-config-state ([accum-str #:mutable] ; string-buffer cache
                           [graph #:mutable]))   ; #f or hash of number -> value

(define-parameter-like current-read-config #f) ; for `read/recursive`

;; WebRacket (see ../../READER.md). These private defaults close over no
;; per-read state. The provider API exposes their results only.
;; default-read-compiled : input-port? -> none/c
;;   Reject compiled input when no compiled reader was supplied.
(define (default-read-compiled in)
  (error 'read "no `read-compiled` provided"))

;; default-call-with-root-namespace : procedure? -> none/c
;;   Reject reader extensions when no namespace hook was supplied.
(define (default-call-with-root-namespace thunk)
  (error 'read "no `call-with-root-namespace` provided"))

;; default-dynamic-require : any/c symbol? procedure? -> none/c
;;   Report the missing module loader.
(define (default-dynamic-require mod-path sym failure-k)
  (error 'read "no `dynamic-require` provided"))

;; default-module-declared? : any/c -> none/c
;;   Report the missing module query.
(define (default-module-declared? mod-path)
  (error 'read "no `module-declare?` provided"))

;; default-coerce : boolean? any/c any/c -> any/c
;;   Preserve an unwrapped datum.
(define (default-coerce for-syntax? v srcloc) v)

;; default-coerce-key : boolean? any/c -> any/c
;;   Preserve an unwrapped hash key.
(define (default-coerce-key for-syntax? v) v)

(define (make-read-config
         #:source [source #f]
         #:for-syntax? [for-syntax? #f]
         #:readtable [readtable (current-readtable)]
         #:next-readtable [next-readtable readtable]
         #:wrap [wrap #f #;(lambda (s-exp srcloc) s-exp)]
         #:read-compiled [read-compiled #f]
         #:call-with-root-namespace [call-with-root-namespace #f]
         #:dynamic-require [dynamic-require #f]
         #:module-declared? [module-declared? #f]
         #:coerce [coerce #f]
         #:coerce-key [coerce-key #f]
         #:keep-comment? [keep-comment? #f])
  (read-config readtable
               next-readtable
               for-syntax?
               source
               wrap
               (or read-compiled default-read-compiled)
               (or call-with-root-namespace default-call-with-root-namespace)
               (or dynamic-require default-dynamic-require)
               (or module-declared? default-module-declared?)
               (or coerce default-coerce)
               (or coerce-key default-coerce-key)
               #f ; line
               #f ; col
               #f ; pos
               null ; indentations
               keep-comment?
               #hasheq()     ; parameter-override
               (make-hasheq) ; parameter-cache
               (read-config-state #f    ; accum-str
                                  #f))) ; graph

(define (read-config-update config
                            #:for-syntax? for-syntax?
                            #:wrap wrap
                            #:readtable readtable
                            #:next-readtable [next-readtable (read-config-readtable config)]
                            #:reset-graph? local-graph?
                            #:keep-comment? keep-comment?)
  (struct*-copy read-config config
                [for-syntax? for-syntax?]
                [wrap wrap]
                [readtable readtable]
                [next-readtable next-readtable]
                [keep-comment? keep-comment?]
                [st (if local-graph?
                        (read-config-state #f #f)
                        (read-config-st config))]
                [parameter-override #hasheq()]
                [parameter-cache (make-hasheq)]))

(define (port+config->srcloc in config
                             #:end-pos [given-end-pos #f])
  (define end-pos
    (or given-end-pos
        (let-values ([(end-line end-col end-pos) (port-next-location in)])
          end-pos)))
  (srcloc (or (read-config-source config)
              (object-name in)
              "UNKNOWN")
          (read-config-line config)
          (read-config-col config)
          (read-config-pos config)
          (and (read-config-pos config) end-pos (max 0 (- end-pos (read-config-pos config))))))

(define (reading-at config line col pos)
  (struct*-copy read-config config
                [line line]
                [col col]
                [pos pos]))

;; reading-at/discard : read-config? any/c any/c any/c -> read-config?
;;   Set the datum position and clear the comment flag in a single copy.
(define (reading-at/discard config line col pos)
  (struct*-copy read-config config
                [keep-comment? #f]
                [line line]
                [col col]
                [pos pos]))

(define (disable-wrapping config)
  (struct*-copy read-config config
                [wrap #f]))

(define (keep-comment config)
  (struct*-copy read-config config
                [keep-comment? #t]))

(define (discard-comment config)
  (cond
   [(not (read-config-keep-comment? config))
    config]
   [else
    (struct*-copy read-config config
                  [keep-comment? #f])]))

(define (next-readtable config)
  (cond
   [(eq? (read-config-readtable config)
         (read-config-next-readtable config))
    config]
   [else
    (struct*-copy read-config config
                  [readtable (read-config-next-readtable config)])]))
