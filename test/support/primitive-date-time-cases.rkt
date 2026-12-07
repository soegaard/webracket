#lang racket/base

(provide date-time-arities date-time-primitives date-time-boolean-primitives date-time-single-refinements
         date-time-arity-checks date-time-arguments date-time-cases
         date-time-repros date-time-clock-milliseconds native-date-time-imports date-time-imports
         date-time-library-definition date-time-consumer-check date-time-consumer-expected)

(define date-time-arities
  '((date . 10) (make-date . 10) (date* . 12) (make-date* . 12)
    (date? . 1) (date*? . 1)
    (date-second . 1) (date-minute . 1) (date-hour . 1) (date-day . 1) (date-month . 1) (date-year . 1)
    (date-week-day . 1) (date-year-day . 1) (date-dst? . 1) (date-time-zone-offset . 1)
    (date*-nanosecond . 1) (date*-time-zone-name . 1)
    (current-seconds . 0) (current-inexact-milliseconds . 0) (current-milliseconds . 0)
    (current-process-milliseconds . (0 1)) (current-gc-milliseconds . 0)
    (seconds->date . (1 2)) (current-date . 0)))

(define date-time-primitives (map car date-time-arities))
(define date-time-boolean-primitives '(date? date*? date-dst?))
(define date-time-single-refinements
  '(date make-date date* make-date*
    date-second date-minute date-hour date-day date-month date-year date-week-day date-year-day
    date-dst? date-time-zone-offset date*-nanosecond date*-time-zone-name
    current-process-milliseconds current-date))

(define date-time-arity-checks
  (for/list ([spec (in-list date-time-arities)])
    (define arity (cdr spec))
    (for/list ([count '(0 1 2 3 6)])
      (if (list? arity) (and (memv count arity) #t) (= count arity)))))

(define native-date-time-imports '((require (only-in racket/date current-date))))
(define date-time-imports '((require (only-in webracket/primitives current-date))))

;; date-time-arguments : symbol? -> (listof list?)
;;   Exercise the range-checked fields, inherited accessors, and optional arguments.
(define (date-time-arguments name)
  (define fields '(59 58 23 29 2 2024 4 59 #f 0))
  (define star-fields (append fields '(750000000 (string-copy "UTC"))))
  (define date-value `(date ,@fields))
  (define star-value `(date* ,@star-fields))
  (case name
    [(date make-date) (list fields (cons 61 (cdr fields)))]
    [(date* make-date*)
     (list star-fields (append fields '(1000000000 "UTC")) (append fields '(0 #f)))]
    [(date*-nanosecond date*-time-zone-name) (list (list star-value) (list date-value) '(#f))]
    [(current-process-milliseconds) '(() (#f) ('subprocesses) ((current-thread)) ('invalid))]
    [(current-seconds current-inexact-milliseconds current-milliseconds current-gc-milliseconds current-date) '(())]
    [(seconds->date) '((0) (0 #f) (3/4 #f) (-1/1000000 #f) (1719806400 'local) (+nan.0 #f) (#f #f))]
    [else (list (list date-value) (list star-value) '(#f))]))

;; The Node and browser hosts see this value through Date.now.
(define date-time-clock-milliseconds 1700000000750)

(define date-time-repros
  '((date-constructor-arities
     (let ([constructors (list date make-date date* make-date*)])
       (map (lambda (constructor)
              (define arity (procedure-arity constructor))
              (list (if (arity-at-least? arity) (list 'at-least (arity-at-least-value arity)) arity)
                    (procedure-arity-includes? constructor 0)
                    (procedure-arity-includes? constructor 10)
                    (procedure-arity-includes? constructor 12)))
            constructors))
     (returned ((10 #f #t #f) (10 #f #t #f) (12 #f #f #t) (12 #f #f #t))))
    (current-seconds-preserves-the-epoch
     (current-seconds)
     (returned 1700000000))
    (seconds-to-date-preserves-fractional-seconds
     (map (lambda (seconds)
            (define d (seconds->date seconds #f))
            (list (date-second d) (date*-nanosecond d)))
          (list 3/4 -1/1000000))
     (returned ((0 750000000) (59 999999000))))
    (local-year-day-counts-calendar-days
     (let ([d (seconds->date 1719806400 #t)])
       (list (date-year d) (date-month d) (date-day d) (date-year-day d) (date-dst? d)))
     (returned (2024 7 1 182 #t)))))

(define date-time-cases
  (append
   (list (car date-time-repros) (caddr date-time-repros))
   '((date-constructors-reflect-exact-masks
      (map procedure-arity-mask (list date make-date date* make-date*))
      (returned (1024 1024 4096 4096)))
     (date-constructor-widths-are-checked-in-first-class-calls
      (let* ([fields '(59 58 23 29 2 2024 4 59 #t -14400)]
             [extended (append fields '(750000000 "EDT"))])
        (map (lambda (constructor args predicate)
               (list (observe-single-result (lambda () (runtime-apply constructor (cdr args))))
                     (predicate (runtime-apply constructor args))
                     (observe-single-result (lambda () (runtime-apply constructor (cons 0 args))))))
             (list date make-date date* make-date*) (list fields fields extended extended)
             (list date? date? date*? date*?)))
      (returned ((arity #t arity) (arity #t arity) (arity #t arity) (arity #t arity))))
     (direct-date-arity-error-keeps-operand-effects
      (let ([visited #f])
        (list (observe-single-result (lambda () (date (begin (set! visited #t) 0)))) visited))
      (returned (arity #t)))
     (direct-date-star-rejects-one-extra-field
      (make-date* 0 0 0 1 1 1900 1 0 #f 0 0 "UTC" 'extra)
      arity)
     (checked-constructor-result-and-inherited-date-fields
      (let* ([zone (string-copy "EDT")]
             [d (let ([result (make-date* 59 58 23 29 2 2024 4 59 #t -14400 750000000 zone)]) result)])
        (string-set! zone 0 #\X)
        (list (date? d) (date*? d) (immutable? (date*-time-zone-name d))
              (date-second d) (date-minute d) (date-hour d) (date-day d) (date-month d) (date-year d)
              (date-week-day d) (date-year-day d) (date-dst? d) (date-time-zone-offset d)
              (date*-nanosecond d) (string=? (date*-time-zone-name d) "EDT")))
      (returned (#t #t #t 59 58 23 29 2 2024 4 59 #t -14400 750000000 #t)))
     (date-boolean-result-uses-the-fields
      (let ([winter (make-date 0 0 0 1 1 2024 1 0 #f 0)]
            [summer (make-date 0 0 0 1 7 2024 1 182 #t 0)])
        (list (boolean=? (date? winter) (date? summer))
              (boolean=? (date*? winter) #f)
              (boolean=? (date-dst? winter) (date-dst? summer))))
      (returned (#t #t #f)))
     (date-boolean-proof-keeps-contract-check
      (boolean=? (date-dst? #f) #f)
      contract)
     (seconds-to-date-rounds-down-to-nanoseconds
      (map (lambda (seconds)
             (define d (let ([v (seconds->date seconds #f)]) v))
             (list (date-second d) (date*-nanosecond d)))
           (list -1/2000000000 -1.1 0.9999999999 1.25))
      (returned ((59 999999999) (58 899999999) (0 999999999) (1 250000000))))
     (utc-year-day-counts-leap-days
      (map (lambda (seconds)
             (define d (seconds->date seconds #f))
             (list (date-year d) (date-month d) (date-day d) (date-year-day d)))
           (list -2203891200 951868800 1709251200))
      (returned ((1900 3 1 59) (2000 3 1 60) (2024 3 1 60))))
     (every-clock-has-one-result-of-the-expected-type
      (list (exact-integer? (let ([v (current-seconds)]) v))
            (flonum? (let ([v (current-inexact-milliseconds)]) v))
            (exact-integer? (let ([v (current-milliseconds)]) v))
            (exact-integer? (let ([v (current-process-milliseconds #f)]) v))
            (exact-integer? (let ([v (current-gc-milliseconds)]) v))
            (date*? (let ([v (current-date)]) v)))
      (returned (#t #t #t #t #t #t))))))

(define date-time-library-definition
  '(define (date-time-export seconds)
     (let ([record (seconds->date seconds #f)])
       (list (date? record) (date*? record) (date-dst? record)
             (date-second record) (date-year-day record) (date*-nanosecond record)
             (string=? (date*-time-zone-name record) "UTC")))))
(define date-time-consumer-check '(date-time-export 3/4))
(define date-time-consumer-expected '(#t #t #f 0 0 750000000 #t))
