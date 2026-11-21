#lang webracket/base

(require js/console
         (only-in webracket/unsafe/standard js-global-this js-set! js-eval js-ref js-var)
         (only-in webracket/unsafe/console js-console-clear js-console-count js-console-log js-console-time-log))

;;;
;;; console.ffi
;;;

;; Focused tests for `console.ffi` and the `console` wrapper library.
;;
;; Build:
;;   racket ../webracket.rkt -r test-console.rkt


(define (check-equal got want label)
  (unless (equal? got want)
    (error 'check-equal label)))

(define (check-true got label)
  (unless got
    (error 'check-true label)))

(define (check-false got label)
  (when got
    (error 'check-false label)))

(define (expect-contract-error thunk)
  (with-handlers ([exn:fail:contract? (lambda (_e) #t)])
    (thunk)
    #f))

(define (install!)
  (js-eval
   "globalThis.console = {
      calls: [],
      log(...args) { this.calls.push(['log', ...args]); },
      info(...args) { this.calls.push(['info', ...args]); },
      warn(...args) { this.calls.push(['warn', ...args]); },
      error(...args) { this.calls.push(['error', ...args]); },
      debug(...args) { this.calls.push(['debug', ...args]); },
      assert(condition, ...args) { this.calls.push(['assert', condition, ...args]); },
      clear() { this.calls.push(['clear']); },
      dir(...args) { this.calls.push(['dir', ...args]); },
      dirxml(...args) { this.calls.push(['dirxml', ...args]); },
      table(...args) { this.calls.push(['table', ...args]); },
      group(...args) { this.calls.push(['group', ...args]); },
      groupCollapsed(...args) { this.calls.push(['groupCollapsed', ...args]); },
      groupEnd() { this.calls.push(['groupEnd']); },
      count(...args) { this.calls.push(['count', ...args]); },
      countReset(...args) { this.calls.push(['countReset', ...args]); },
      time(...args) { this.calls.push(['time', ...args]); },
      timeEnd(...args) { this.calls.push(['timeEnd', ...args]); },
      timeLog(...args) { this.calls.push(['timeLog', ...args]); },
      timeStamp(...args) { this.calls.push(['timeStamp', ...args]); },
      trace(...args) { this.calls.push(['trace', ...args]); },
      profile(...args) { this.calls.push(['profile', ...args]); },
      profileEnd(...args) { this.calls.push(['profileEnd', ...args]); },
      exception(...args) { this.calls.push(['exception', ...args]); }
    };"))

(define original-console (js-var "console"))

(define results
  (list
 (list "Console raw"
       (let ()
         (install!)
         (js-console-log (vector "hello" 1))
         (js-console-clear)
         (js-console-count (vector "hits"))
         (js-console-time-log (vector "timer" "phase"))
         (check-equal (js-ref (js-var "console") "calls")
                      (vector (vector "log" "hello" 1)
                              (vector "clear")
                              (vector "count" "hits")
                              (vector "timeLog" "timer" "phase"))
                      "raw calls")
         #t))
 (list "Console wrappers"
       (let ()
         (install!)
         (define dir-options (js-eval "({depth: 2})"))
         (console-log "hello" 1)
         (console-info "info")
         (console-warn "warn")
         (console-error "error")
         (console-debug "debug")
         (console-assert #f "bad" 'value)
         (console-clear)
         (console-dir "obj" dir-options)
         (console-dirxml "xml" "node")
         (console-table (vector 1 2 3) (vector "id"))
         (console-group "group")
         (console-group-collapsed "collapsed")
         (console-group-end)
         (console-count 'hits)
         (console-count-reset "hits")
         (console-time 'phase)
         (console-time-end 'phase)
         (console-time-log 'phase "extra" 2)
         (console-time-stamp 'phase)
         (console-trace "trace")
         (console-profile 'profile)
         (console-profile-end 'profile)
         (console-exception "deprecated")
         (define calls (js-ref (js-var "console") "calls"))
         (check-equal (vector-length calls) 23 "wrapper call count")
         (check-equal (vector-ref calls 0) (vector "log" "hello" 1) "wrapper log")
         (check-equal (vector-ref calls 1) (vector "info" "info") "wrapper info")
         (check-equal (vector-ref calls 2) (vector "warn" "warn") "wrapper warn")
         (check-equal (vector-ref calls 3) (vector "error" "error") "wrapper error")
         (check-equal (vector-ref calls 4) (vector "debug" "debug") "wrapper debug")
         (check-equal (vector-ref calls 5) (vector "assert" #f "bad" "value") "wrapper assert")
         (check-equal (vector-ref calls 6) (vector "clear") "wrapper clear")
         (define dir-call (vector-ref calls 7))
         (check-equal (vector-ref dir-call 0) "dir" "wrapper dir name")
         (check-equal (vector-ref dir-call 1) "obj" "wrapper dir value")
         (check-equal (js-ref (vector-ref dir-call 2) "depth") 2 "wrapper dir options")
         (check-equal (vector-ref calls 8) (vector "dirxml" "xml" "node") "wrapper dirxml")
         (check-equal (vector-ref calls 9) (vector "table" (vector 1 2 3) (vector "id")) "wrapper table")
         (check-equal (vector-ref calls 10) (vector "group" "group") "wrapper group")
         (check-equal (vector-ref calls 11) (vector "groupCollapsed" "collapsed") "wrapper group-collapsed")
         (check-equal (vector-ref calls 12) (vector "groupEnd") "wrapper group-end")
         (check-equal (vector-ref calls 13) (vector "count" "hits") "wrapper count")
         (check-equal (vector-ref calls 14) (vector "countReset" "hits") "wrapper count-reset")
         (check-equal (vector-ref calls 15) (vector "time" "phase") "wrapper time")
         (check-equal (vector-ref calls 16) (vector "timeEnd" "phase") "wrapper time-end")
         (check-equal (vector-ref calls 17) (vector "timeLog" "phase" "extra" 2) "wrapper time-log")
         (check-equal (vector-ref calls 18) (vector "timeStamp" "phase") "wrapper time-stamp")
         (check-equal (vector-ref calls 19) (vector "trace" "trace") "wrapper trace")
         (check-equal (vector-ref calls 20) (vector "profile" "profile") "wrapper profile")
         (check-equal (vector-ref calls 21) (vector "profileEnd" "profile") "wrapper profile-end")
         (check-equal (vector-ref calls 22) (vector "exception" "deprecated") "wrapper exception")
         #t))
 (list "Console wrapper validation"
       (let ()
         (install!)
         (check-true (expect-contract-error (lambda () (console-count 1 2))) "console-count arity")
         (check-true (expect-contract-error (lambda () (console-count-reset 1 2))) "console-count-reset arity")
         (check-true (expect-contract-error (lambda () (console-time 1 2))) "console-time arity")
         (check-true (expect-contract-error (lambda () (console-time-end 1 2))) "console-time-end arity")
         (check-true (expect-contract-error (lambda () (console-time-stamp 1 2))) "console-time-stamp arity")
         (check-true (expect-contract-error (lambda () (console-profile 1 2))) "console-profile arity")
         (check-true (expect-contract-error (lambda () (console-profile-end 1 2))) "console-profile-end arity")
         (check-false (expect-contract-error (lambda () (console-count 'hits))) "console-count symbol label")
         (check-false (expect-contract-error (lambda () (console-time 'phase))) "console-time symbol label")
         (check-false (expect-contract-error (lambda () (console-time-log 'phase "x"))) "console-time-log symbol label")
         #t))))

(void (js-set! (js-global-this) "console" original-console))
;; Emit every result explicitly: module initialization discards expression values.
(js-log (format "~s" results))
