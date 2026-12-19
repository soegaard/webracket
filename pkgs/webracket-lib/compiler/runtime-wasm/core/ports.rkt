#lang racket

(provide port-predicate-runtime-helper-forms
         port-predicate-runtime-string-constants
         port-runtime-symbol-constants
         port-event-runtime-string-constants
         port-event-runtime-symbol-constants
         port-output-runtime-string-constants
         port-closed-error-runtime-string-constants
         port-output-predicate-runtime-helper-forms
         port-state-runtime-helper-forms
         port-location-runtime-helper-forms
         port-string-constructor-runtime-helper-forms
         port-output-string-runtime-helper-forms
         port-custom-constructor-runtime-helper-forms
         port-call-with-output-string-runtime-helper-forms
         port-input-runtime-helper-forms
         port-state-global-forms
         port-state-global-names
         port-primitive-global-forms
         port-primitive-global-names
         port-output-runtime-helper-forms
         port-core-runtime-helpers
         port-runtime-only-helpers)

(require "../core-helper.rkt"
         "../../private/wasm-utils.rkt"
         (only-in "../../private/immediates.rkt"
                  char-mask
                  char-shift
                  char-tag
                  eof-value))

;; port-predicate-runtime-string-constants : (listof (list/c symbol? string?))
;;   Declare string constants used by port predicate and contract checks.
(define port-predicate-runtime-string-constants
  '((port?                      "port?")
    (input-port?                "input-port?")
    (output-port?               "output-port?")
    (call-with-output-string-procedure "(output-port? . -> . any)")
    (input-port-read-contract   "(or/c (procedure-arity-includes/c 1) input-port?)")
    (input-port-peek-contract   "(or/c (procedure-arity-includes/c 3) input-port? #f)")
    (output-port-write-contract "(or/c output-port? (procedure-arity-includes/c 5))")
    (port-procedure-arity-0     "(procedure-arity-includes/c 0)")
    (port-procedure-arity-0-or-false "(or/c (procedure-arity-includes/c 0) #f)")
    (port-procedure-arity-3-or-false "(or/c (procedure-arity-includes/c 3) #f)")
    (port-procedure-arity-1-or-false "(or/c #f (procedure-arity-includes/c 1))")
    (port-init-position-contract "(or/c exact-positive-integer? port? #f (procedure-arity-includes/c 0))")
    (port-buffer-mode-contract "(or/c #f (and/c (procedure-arity-includes/c 0) (procedure-arity-includes/c 1)))")
    (output-port-write-special-contract "(or/c #f output-port? (procedure-arity-includes/c 3))")
    (port-or-false-contract     "(or/c port? #f)")
    (progress-or-false-contract "(or/c #f progress-evt?)")
    (evt-or-false-contract      "(or/c #f evt?)")
    (read-special-wrap-contract "(or/c #f (procedure-arity-includes/c 1))")
    (peek-special-wrap-contract "(or/c (any/c -> any/c) #f 'special)")
    (string-port-backend-unsupported
     ": only string-backed ports are supported by WebRacket for this operation")
    (file-stream-port?          "file-stream-port?")
    (terminal-port?             "terminal-port?")
    (read-line-mode-contract    "(or/c 'linefeed 'return 'return-linefeed 'any 'any-one)")))

;; port-runtime-symbol-constants : (listof symbol?)
;;   Declare symbols used by string-port modes and line-ending modes.
(define port-runtime-symbol-constants
  '(string
    empty
    nowhere
    call-with-output-string
    make-input-port
    make-output-port
    read-bytes
    read-bytes!
    read-bytes-avail!
    read-bytes-avail!*
    peek-bytes!
    peek-bytes-avail!
    peek-bytes-avail!*
    peek-bytes
    peek-byte
    peek-char
    write-bytes
    read-string
    read-string!
    peek-string!
    peek-string
    write-byte
    write-char
    write-string
    newline
    display
    displayln
    get-output-bytes
    read-line
    read-bytes-line
    file-position*
    port-count-lines!
    port-counts-lines?
    port-next-location
    byte-ready?
    char-ready?
    read-byte-or-special
    read-char-or-special
    peek-byte-or-special
    peek-char-or-special
    special
    linefeed
    return
    return-linefeed
    any
    any-one))

;; port-event-runtime-string-constants : (listof (list/c symbol? string?))
;;   Declare strings used by port event capability predicates.
(define port-event-runtime-string-constants
  '((port-writes-atomic?         "port-writes-atomic?")
    (port-writes-special?        "port-writes-special?")
    (port-provides-progress-evts? "port-provides-progress-evts?")
    (progress-input-port?         "(and/c input-port? port-provides-progress-evts?)")
    (port-progress-evt?           "progress-evt? for the given input port")
    (commit-evt?                  "(or/c channel? channel-put-evt? semaphore? semaphore-peek-evt? always-evt never-evt)")
    (progress-evt:paired-callbacks "make-input-port: progress and commit procedures must be supplied together with a peek procedure")
    (atomic-output-port?          "(and/c output-port? port-writes-atomic?)")
    (write-event:output-port-closed "write-bytes-avail-evt: output port is closed")))

;; port-event-runtime-symbol-constants : (listof symbol?)
;;   Declare symbols used by port event capability predicates.
(define port-event-runtime-symbol-constants
  '(port-writes-atomic?
    port-writes-special?
    port-provides-progress-evts?
    port-progress-evt
    port-commit-peeked
    write-bytes-avail-evt
    write-bytes-avail/enable-break))

;; port-output-runtime-string-constants : (listof (list/c symbol? string?))
;;   Declare strings used by byte/string output port error messages.
(define port-output-runtime-string-constants
  '((get-output-bytes:output-string-port-contract "(and/c output-port? string-port?)")
    (get-output-bytes:end-index-contract         "(or/c exact-nonnegative-integer? #f)")
    (get-output-bytes:valid-range-open           "\n  valid range: [")
    (get-output-bytes:valid-range-separator      ", ")
    (get-output-bytes:port-content               "\n  port content: ")
    (get-output-bytes:output-port-prefix         "#<output-port:")
    (get-output-bytes:output-port-suffix         ">")
    (write-byte:custom-write-count              "1")
    (write-bytes:custom-write-count             "an exact integer between 1 and the number of bytes offered")
    (flush-output:custom-write-count            "0")
    (custom-output-write:deferred-suffix        ": custom-port write would block or returned an event without a byte count")))

;; port-closed-error-runtime-string-constants : (listof (list/c symbol? string?))
;;   Declare string constants used by closed-port error messages.
(define port-closed-error-runtime-string-constants
  '((input-port-closed-suffix ": input port is closed")
    (read-byte:input-port-closed "read-byte: input port is closed")
    (byte-ready?:input-port-closed "byte-ready?: input port is closed")
    (char-ready?:input-port-closed "char-ready?: input port is closed")
    (write-byte:output-port-closed "write-byte: output port is closed")
    (write-bytes:output-port-closed "write-bytes: output port is closed")
    (flush-output:output-port-closed "flush-output: output port is closed")
    (file-position*:input-port-closed "file-position*: input port is closed")
    (file-position*:output-port-closed "file-position*: output port is closed")
    (port-count-lines!:input-port-closed "port-count-lines!: input port is closed")
    (port-count-lines!:output-port-closed "port-count-lines!: output port is closed")
    (port-next-location:input-port-closed "port-next-location: input port is closed")
    (port-next-location:output-port-closed "port-next-location: output port is closed")))

;; port-state-global-forms : (listof datum?)
;;   Declare the current ports and the lazily created fallback ports.
(define port-state-global-forms
  '((global $current-input-port-value   (mut (ref eq)) (ref.i31 (i32.const 0)))
    (global $current-output-port-value  (mut (ref eq)) (ref.i31 (i32.const 0)))
    (global $current-error-port-value   (mut (ref eq)) (ref.i31 (i32.const 0)))
    (global $empty-input-port-value     (mut (ref null $InputStringPort)) (ref.null $InputStringPort))
    (global $discard-output-port-value  (mut (ref null $OutputStringPort)) (ref.null $OutputStringPort))))

;; port-state-global-names : (listof symbol?)
;;   Enumerate port state globals shared by runtime modules.
(define port-state-global-names
  (for/list ([form (in-list port-state-global-forms)])
    (match form
      [`(global ,name . ,_) name]
      [_ (error 'port-state-global-names
                "expected global form, got: ~s"
                form)])))

;; port-primitive-global-forms : (listof datum?)
;;   Declare primitive globals used by port helpers for arity/error reporting.
(define port-primitive-global-forms
  '(
               (global $prim:make-input-port       (mut (ref eq)) (global.get $undefined))
               (global $prim:make-output-port      (mut (ref eq)) (global.get $undefined))
               (global $prim:peek-bytes-avail!     (mut (ref eq)) (global.get $undefined))
               (global $prim:peek-bytes-avail!*    (mut (ref eq)) (global.get $undefined))))

;; port-primitive-global-names : (listof symbol?)
;;   Enumerate port primitive globals shared by split modules.
(define port-primitive-global-names
  (for/list ([form (in-list port-primitive-global-forms)])
    (match form
      [`(global ,name . ,_) name]
      [_ (error 'port-primitive-global-names
                "expected global form, got: ~s"
                form)])))

;; port-predicate-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for port predicate and wrapper helpers.
(define port-predicate-runtime-only-helper-names
  '($raise-check-string-port
    $raise-check-port-or-false
    $string-port?
    $struct-has-property?/i32
    $input-port-like?/i32
    $output-port-like?/i32
    $prop-port-target
    $prop-output-port-target
    $empty-input-port
    $discard-output-port
    $resolve-input-port/who
    $resolve-output-port/who
    $resolve-port/who
    $port-like?/i32
    $port?
    $input-port?
    $file-stream-port?
    $terminal-port?))

;; port-state-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for current, close, and flush port helpers.
(define port-state-runtime-only-helper-names
  '($check-input-port-open
    $port-closed?
    $close-input-port
    $current-input-port
    $current-output-port
    $current-error-port
    $reset-current-input-port!
    $reset-current-output-port!
    $reset-current-error-port!
    $advance-discard-output-port
    $flush-output
    $close-output-port))

;; port-core-runtime-helper-names : (listof symbol?)
;;   Name port helpers available in the standalone core runtime.
(define port-core-runtime-helper-names
  '($raise-check-string-port
    $input-port-like?/i32
    $prop-port-target
    $empty-input-port
    $discard-output-port
    $resolve-input-port/who
    $resolve-output-port/who
    $resolve-port/who
    $port-like?/i32
    $output-port?
    $check-input-port-open
    $close-input-port
    $current-input-port
    $advance-discard-output-port
    $flush-output
    $close-output-port
    $valid-utf8-scalar?/i32
    $advance-port-location
    $open-input-bytes
    $advance-input-progress
    $port-progress-ready?/i32
    $read-byte/custom-source
    $read-byte/custom
    $peek-byte/automatic
    $peek-byte/custom
    $read-byte
    $webify-try-short-decimal
    $read-char
    $check-read-special-wrap/who
    $raise-port-bytes-index-expected
    $raise-bad-port-bytes-range
    $read-bytes!/who
    $raise-port-range-index-expected
    $raise-read-line:bad-mode
    $read-line-mode-code
    $peek-byte/offset
    $peek-byte
    $check-peek-special-wrap/who
    $write-byte/custom
    $custom-output-port-writer
    $custom-output-write-slice
    $invoke-custom-output-port-writer
    $raise-custom-output-write-result
    $write-bytes/custom-once
    $write-bytes/custom
    $output-byte-range/who
    $sync-port-write-evt
    $write-bytes
    $raise-bad-string-range
    $write-string))

;; port-location-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for port location helpers.
(define port-location-runtime-only-helper-names
  '($valid-utf8-scalar?/i32
    $advance-port-location
    $port-count-lines!
    $port-counts-lines?
    $file-position*
    $port-next-location
    $port-next-location.results))

;; port-string-constructor-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for string and byte string port constructors.
(define port-string-constructor-runtime-only-helper-names
  '($open-input-bytes
    $open-input-string
    $open-output-bytes
    $open-output-string
    $format-get-output-bytes:port-content
    $raise-get-output-bytes:port-expected
    $raise-get-output-bytes:start-expected
    $raise-get-output-bytes:end-expected
    $raise-get-output-bytes:range
    $get-output-bytes))

;; port-custom-constructor-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for custom input/output port constructors.
(define port-custom-constructor-runtime-only-helper-names
  '($check-port-procedure-or-false/who
    $check-port-init-position/who
    $check-port-buffer-mode/who
    $check-output-write-special/who
    $make-port-initial-location
    $make-input-port
    $make-output-port))

;; port-event-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for port event capability predicates.
(define port-event-runtime-only-helper-names
  '($advance-input-progress
    $port-progress-ready?/i32
    $progress-evt?
    $port-provides-progress-evts?
    $port-progress-evt
    $port-commit-peeked
    $port-writes-atomic?
    $port-writes-special?))

;; port-custom-byte-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for custom byte peek/read helpers.
(define port-custom-byte-runtime-only-helper-names
  '($read-byte/custom-source
    $read-byte/custom
    $peek-byte/automatic
    $peek-byte/custom))

;; port-byte-char-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for byte and character input helpers.
(define port-byte-char-runtime-only-helper-names
  '($read-byte
    $read-char
    $webify-try-short-decimal))

;; port-byte-char-special-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for byte and character special input helpers.
(define port-byte-char-special-runtime-only-helper-names
  '($check-read-special-wrap/who
    $read-byte-or-special
    $read-char-or-special))

;; port-read-bytes-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for byte-vector read helpers.
(define port-read-bytes-runtime-only-helper-names
  '($raise-port-bytes-index-expected
    $raise-bad-port-bytes-range
    $read-bytes!/who
    $read-bytes!
    $read-bytes-avail!
    $read-bytes-avail!*))

;; port-read-string-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for string and bytes read helpers.
(define port-read-string-runtime-only-helper-names
  '($raise-port-range-index-expected
    $read-string!
    $read-bytes
    $read-string))

;; port-ready-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for ready predicates.
(define port-ready-runtime-only-helper-names
  '($check-ready-input-port
    $byte-ready?
    $char-ready?))

;; port-read-line-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for line-reading helpers.
(define port-read-line-runtime-only-helper-names
  '($raise-read-line:bad-mode
    $read-line-mode-code
    $read-line/custom
    $read-line
    $read-bytes-line))

;; port-peek-bytes-bang-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for mutating byte peek helpers.
(define port-peek-bytes-bang-runtime-only-helper-names
  '($peek-bytes!/custom
    $peek-bytes!/who
    $peek-bytes!
    $peek-bytes-avail!/who
    $peek-bytes-avail!
    $peek-bytes-avail!*))

;; port-peek-byte-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for byte and character peek helpers.
(define port-peek-byte-runtime-only-helper-names
  '($peek-byte/offset
    $peek-next-codepoint
    $peek-byte
    $peek-char
    $check-peek-progress-evt/who
    $check-peek-special-wrap/who
    $peek-byte-or-special
    $peek-char-or-special))

;; port-peek-bytes-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for byte and string peek helpers.
(define port-peek-bytes-runtime-only-helper-names
  '($peek-bytes
    $peek-string))

;; port-write-basic-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for basic byte/string output helpers.
(define port-write-basic-runtime-only-helper-names
  '($write-byte/custom
    $write-byte
    $write-char
    $newline
    $display
    $displayln))

;; port-write-bytes-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for byte/string output range helpers.
(define port-write-bytes-runtime-only-helper-names
  '($custom-output-port-writer
    $custom-output-write-slice
    $invoke-custom-output-port-writer
    $raise-custom-output-write-result
    $write-bytes/custom-once
    $write-bytes/custom
    $output-byte-range/who
    $make-port-write-evt
    $sync-port-write-evt
    $write-bytes-avail-evt
    $write-bytes-avail/enable-break
    $write-bytes
    $raise-bad-string-range
    $write-string))

;; port-output-predicate-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for the output-port? predicate.
(define port-output-predicate-runtime-only-helper-names
  '($output-port?))

;; port-output-string-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for output string extraction helpers.
(define port-output-string-runtime-only-helper-names
  '($get-output-string))

;; port-call-with-output-string-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for call-with-output-string.
(define port-call-with-output-string-runtime-only-helper-names
  '($call-with-output-string))

;; port-input-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for byte/string input helpers.
(define port-input-runtime-only-helper-names
  (append port-event-runtime-only-helper-names
          port-custom-byte-runtime-only-helper-names
          port-byte-char-runtime-only-helper-names
          port-byte-char-special-runtime-only-helper-names
          port-read-bytes-runtime-only-helper-names
          port-read-string-runtime-only-helper-names
          port-ready-runtime-only-helper-names
          port-read-line-runtime-only-helper-names
          port-peek-bytes-bang-runtime-only-helper-names
          '($peek-string!/who $peek-string!)
          port-peek-byte-runtime-only-helper-names
          port-peek-bytes-runtime-only-helper-names))

;; port-output-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for byte/string output helpers.
(define port-output-runtime-only-helper-names
  (append port-write-basic-runtime-only-helper-names
          port-write-bytes-runtime-only-helper-names))

;; port-helper-forms : hasheq? (listof symbol?) -> (listof datum?)
;;   Render the given port helper names from the runtime helper index.
(define (port-helper-forms helper-index names)
  (for/list ([name (in-list names)])
    (core-runtime-helper-form helper-index name)))

;; port-predicate-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render port predicate and wrapper-recognition helpers in runtime assembly order.
(define (port-predicate-runtime-helper-forms helper-index)
  (port-helper-forms helper-index port-predicate-runtime-only-helper-names))

;; port-output-predicate-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render output-port? in runtime assembly order.
(define (port-output-predicate-runtime-helper-forms helper-index)
  (port-helper-forms helper-index port-output-predicate-runtime-only-helper-names))

;; port-state-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render current, close, and flush port helpers in runtime assembly order.
(define (port-state-runtime-helper-forms helper-index)
  (port-helper-forms helper-index port-state-runtime-only-helper-names))

;; port-location-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render port location helpers in runtime assembly order.
(define (port-location-runtime-helper-forms helper-index)
  (port-helper-forms helper-index port-location-runtime-only-helper-names))

;; port-string-constructor-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render string and byte string port constructors in runtime assembly order.
(define (port-string-constructor-runtime-helper-forms helper-index)
  (port-helper-forms helper-index port-string-constructor-runtime-only-helper-names))

;; port-output-string-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render output string extraction helpers in runtime assembly order.
(define (port-output-string-runtime-helper-forms helper-index)
  (port-helper-forms helper-index port-output-string-runtime-only-helper-names))

;; port-custom-constructor-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render custom input/output port constructors in runtime assembly order.
(define (port-custom-constructor-runtime-helper-forms helper-index)
  (port-helper-forms helper-index port-custom-constructor-runtime-only-helper-names))

;; port-call-with-output-string-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render call-with-output-string in runtime assembly order.
(define (port-call-with-output-string-runtime-helper-forms helper-index)
  (port-helper-forms helper-index port-call-with-output-string-runtime-only-helper-names))

;; port-input-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render byte/string input helpers in runtime assembly order.
(define (port-input-runtime-helper-forms helper-index)
  (port-helper-forms helper-index port-input-runtime-only-helper-names))

;; port-output-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render byte/string output helpers in runtime assembly order.
(define (port-output-runtime-helper-forms helper-index)
  (port-helper-forms helper-index port-output-runtime-only-helper-names))

;; port-predicate-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate port predicate and wrapper-recognition helpers.
(define port-predicate-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-predicate-runtime-only-helpers
   '(
     (func $raise-check-string-port
           (param $who (ref eq))
           (param $x   (ref eq))

           (local $message (ref $String))

           (local.set $message
                      (call $string-append/2
                            (call $format/display (local.get $who))
                            (global.get $string:string-port-backend-unsupported)))
           (call $raise
                 (call $exn:fail:unsupported/make
                       (local.get $message)
                       (call $current-continuation-marks (global.get $missing)))
                 (global.get $true))
           (unreachable))

     (func $raise-check-port-or-false
           (param $who (ref eq))
           (param $x   (ref eq))

           (call $raise-argument-error1
                 (local.get $who)
                 (global.get $string:port-or-false-contract)
                 (local.get $x))
           (unreachable))

     (func $string-port? (type $Prim1)
           (param $v (ref eq))
           (result (ref eq))
           (if (result (ref eq))
               (i32.or (ref.test (ref $InputStringPort)  (local.get $v))
                       (ref.test (ref $OutputStringPort) (local.get $v)))
               (then (global.get $true))
               (else (global.get $false))))

     ;; struct-has-property?/i32 : any/c struct-type-property? -> i32
     ;;   Check whether a struct instance's type has a property.
     (func $struct-has-property?/i32
           (param $v    (ref eq))
           (param $prop (ref $StructTypeProperty))
           (result      i32)

           (local $type     (ref $StructType))
           (local $sentinel (ref eq))
           (local $prop-val (ref eq))

           (if (i32.eqz (ref.test (ref $Struct) (local.get $v)))
               (then (return (i32.const 0))))
           (local.set $type
                      (struct.get $Struct $type
                                  (ref.cast (ref $Struct) (local.get $v))))
           (local.set $sentinel (call $cons (global.get $false)
                                      (global.get $false)))
           (local.set $prop-val
                      (call $struct-type-property-lookup
                            (local.get $type)
                            (local.get $prop)
                            (local.get $sentinel)))
           (i32.eqz (ref.eq (local.get $prop-val) (local.get $sentinel))))

     ;; input-port-like?/i32 : any/c -> i32
     ;;   Recognize native input ports and prop:input-port wrappers.
     (func $input-port-like?/i32
           (param $v (ref eq))
           (result   i32)
           (if (ref.test (ref $InputPort) (local.get $v))
               (then (return (i32.const 1))))
           (call $struct-has-property?/i32
                 (local.get $v)
                 (ref.cast (ref $StructTypeProperty)
                           (global.get $prop:input-port))))

     ;; output-port-like?/i32 : any/c -> i32
     ;;   Recognize native output ports and prop:output-port wrappers.
     (func $output-port-like?/i32
           (param $v (ref eq))
           (result   i32)
           (if (ref.test (ref $OutputPort) (local.get $v))
               (then (return (i32.const 1))))
           (call $struct-has-property?/i32
                 (local.get $v)
                 (ref.cast (ref $StructTypeProperty)
                           (global.get $prop:output-port))))

     ;; prop-port-target : any/c i32 -> (or/c port? #f)
     ;;   Follow one port property through direct values and indexed fields.
     ;;   Return #f when no concrete port in the selected direction is reachable.
     (func $prop-port-target
           (param $v      (ref eq)) ;; value to resolve
           (param $input? i32)      ;; 1 for input, 0 for output
           (result        (ref eq))

           (local $property   (ref $StructTypeProperty))
           (local $struct     (ref $Struct))
           (local $prop-val   (ref eq))
           (local $idx        i32)
           (local $fields     (ref $Array))
           (local $checkpoint (ref eq))
           (local $interval   i32)
           (local $distance   i32)

           (local.set $property
                      (ref.cast (ref $StructTypeProperty)
                                (if (result (ref eq)) (local.get $input?)
                                    (then (global.get $prop:input-port))
                                    (else (global.get $prop:output-port)))))
           (local.set $checkpoint (local.get $v))
           (local.set $interval (i32.const 1))
           (loop $resolve
                 (if (if (result i32) (local.get $input?)
                         (then (ref.test (ref $InputPort) (local.get $v)))
                         (else (ref.test (ref $OutputPort) (local.get $v))))
                     (then (return (local.get $v))))
                 (if (i32.eqz (ref.test (ref $Struct) (local.get $v)))
                     (then (return (global.get $false))))
                 (local.set $struct (ref.cast (ref $Struct) (local.get $v)))
                 (local.set $prop-val
                            (call $struct-type-property-lookup
                                  (struct.get $Struct $type (local.get $struct))
                                  (local.get $property)
                                  (global.get $false)))
                 (if (call $fixnum?/i32 (local.get $prop-val))
                     (then
                      (local.set $idx
                                 (i32.shr_u (i31.get_u (ref.cast (ref i31) (local.get $prop-val)))
                                            (i32.const 1)))
                      (local.set $fields (call $struct-fields/array (local.get $struct)))
                      (if (i32.ge_u (local.get $idx) (array.len (local.get $fields)))
                          (then (return (global.get $false))))
                      (local.set $v (array.get $Array (local.get $fields) (local.get $idx))))
                     (else (local.set $v (local.get $prop-val))))
                 ;; Compare against checkpoints at doubling intervals to detect cycles.
                 (if (ref.eq (local.get $v) (local.get $checkpoint))
                     (then (return (global.get $false))))
                 (local.set $distance (i32.add (local.get $distance) (i32.const 1)))
                 (if (i32.eq (local.get $distance) (local.get $interval))
                     (then (local.set $checkpoint (local.get $v))
                           (local.set $interval (i32.shl (local.get $interval) (i32.const 1)))
                           (local.set $distance (i32.const 0))))
                 (br $resolve))
           (unreachable))

     ;; prop-output-port-target : any/c -> (or/c output-port? #f)
     ;;   Follow output wrappers to their concrete port or return #f for the fallback.
     (func $prop-output-port-target
           (param $v (ref eq)) ;; value to resolve
           (result   (ref eq))
           (return_call $prop-port-target (local.get $v) (i32.const 0)))

     ;; empty-input-port : -> input-port?
     ;;   Return the shared empty input used when a wrapper has no concrete target.
     (func $empty-input-port
           (result (ref $InputStringPort))
           (local $port (ref null $InputStringPort))
           (local $location (ref $Location))
           (local.set $port (global.get $empty-input-port-value))
           (if (ref.is_null (local.get $port))
               (then (local.set $port
                                (ref.cast (ref $InputStringPort)
                                          (call $open-input-bytes
                                                (global.get $bytes:empty)
                                                (global.get $symbol:empty))))
                     (local.set $location (struct.get $InputStringPort $loc (local.get $port)))
                     (struct.set $Location $line (local.get $location) (global.get $false))
                     (struct.set $Location $col (local.get $location) (global.get $false))
                     (global.set $empty-input-port-value (local.get $port))))
           (ref.as_non_null (local.get $port)))

     ;; discard-output-port : -> output-port?
     ;;   Return the shared output that tracks writes without storing their bytes.
     (func $discard-output-port
           (result (ref $OutputStringPort))
           (local $port (ref null $OutputStringPort))
           (local $location (ref $Location))
           (local.set $port (global.get $discard-output-port-value))
           (if (ref.is_null (local.get $port))
               (then (local.set $location
                                (ref.cast (ref $Location) (call $make-initial-location)))
                     (struct.set $Location $line (local.get $location) (global.get $false))
                     (struct.set $Location $col (local.get $location) (global.get $false))
                     (local.set $port
                                (struct.new $OutputStringPort
                                            (i32.const 0) ;; hash
                                            (global.get $symbol:nowhere)
                                            (i32.const 0) ;; closed
                                            (ref.cast (ref $Bytes) (global.get $bytes:empty))
                                            (i32.const 0) ;; buffer length
                                            (i32.const 0) ;; byte position
                                            (local.get $location)
                                            (i32.const 0) ;; UTF-8 length
                                            (i32.const 0) ;; UTF-8 bytes left
                                            (i32.const 0))) ;; UTF-8 bytes seen
                     (global.set $discard-output-port-value (local.get $port))))
           (ref.as_non_null (local.get $port)))

     ;; resolve-input-port/who : symbol? any/c -> input-port?
     ;;   Validate the argument and follow the input property to its target.
     (func $resolve-input-port/who
           (param $who (ref eq)) ;; operation name
           (param $v   (ref eq)) ;; input port or wrapper
           (result     (ref $InputPort))
           (if (ref.test (ref $InputPort) (local.get $v))
               (then (return (ref.cast (ref $InputPort) (local.get $v)))))
           (if (i32.eqz (call $input-port-like?/i32 (local.get $v)))
               (then (call $raise-argument-error1
                           (local.get $who)
                           (global.get $string:input-port?)
                           (local.get $v))
                     (unreachable)))
           (local.set $v (call $prop-port-target (local.get $v) (i32.const 1)))
           (if (ref.eq (local.get $v) (global.get $false))
               (then (return (call $empty-input-port))))
           (ref.cast (ref $InputPort) (local.get $v)))

     ;; resolve-output-port/who : symbol? any/c -> output-port?
     ;;   Validate the argument and follow the output property to its target.
     (func $resolve-output-port/who
           (param $who (ref eq)) ;; symbol?
           (param $p   (ref eq)) ;; any/c
           (result     (ref eq))

           (if (ref.test (ref $OutputPort) (local.get $p))
               (then (return (local.get $p))))
           (if (i32.eqz (call $output-port-like?/i32 (local.get $p)))
               (then (call $raise-argument-error1
                           (local.get $who)
                           (global.get $string:output-port?)
                           (local.get $p))
                     (unreachable)))
           (local.set $p (call $prop-output-port-target (local.get $p)))
           (if (ref.eq (local.get $p) (global.get $false))
               (then (return (call $discard-output-port))))
           (local.get $p))

     ;; resolve-port/who : symbol? any/c -> port?
     ;;   Follow a wrapper's port property, selecting input when it has both.
     (func $resolve-port/who
           (param $who (ref eq)) ;; operation name
           (param $v   (ref eq)) ;; port or wrapper
           (result     (ref $Port))
           (if (ref.test (ref $Port) (local.get $v))
               (then (return (ref.cast (ref $Port) (local.get $v)))))
           (if (call $input-port-like?/i32 (local.get $v))
               (then (return (call $resolve-input-port/who (local.get $who) (local.get $v)))))
           (if (call $output-port-like?/i32 (local.get $v))
               (then (return (ref.cast (ref $Port)
                                       (call $resolve-output-port/who (local.get $who) (local.get $v))))))
           (call $raise-argument-error1 (local.get $who) (global.get $string:port?) (local.get $v))
           (unreachable))

     ;; port-like?/i32 : any/c -> i32
     ;;   Recognize native ports and prop:input-port/prop:output-port wrappers.
     (func $port-like?/i32
           (param $v (ref eq))
           (result   i32)
           (if (ref.test (ref $Port) (local.get $v))
               (then (return (i32.const 1))))
           (i32.or (call $input-port-like?/i32 (local.get $v))
                   (call $output-port-like?/i32 (local.get $v))))

     (func $port? (type $Prim1)
           (param $v (ref eq)) ;; any/c
           (result   (ref eq))
           (if (result (ref eq))
               (call $port-like?/i32 (local.get $v))
               (then (global.get $true))
               (else (global.get $false))))

     (func $input-port? (type $Prim1)
           (param $v (ref eq)) ;; any/c
           (result   (ref eq))
           (if (result (ref eq))
               (call $input-port-like?/i32 (local.get $v))
               (then (global.get $true))
               (else (global.get $false))))

     ;; file-stream-port? : any/c -> boolean?
     ;;   Recognize VFS-backed file ports. WebRacket currently represents
     ;;   input files as input-string ports with a path source name, while
     ;;   output files have a dedicated OutputFilePort subtype.
     (func $file-stream-port? (type $Prim1)
           (param $v (ref eq)) ;; any value
           (result   (ref eq))

           (local $in (ref $InputStringPort))

           (if (ref.test (ref $OutputFilePort) (local.get $v))
               (then (return (global.get $true))))
           (if (ref.test (ref $InputStringPort) (local.get $v))
               (then
                (local.set $in (ref.cast (ref $InputStringPort) (local.get $v)))
                (if (ref.test (ref $Path)
                              (struct.get $InputStringPort $name (local.get $in)))
                    (then (return (global.get $true))))))
           (global.get $false))

     ;; terminal-port? : any/c -> boolean?
     ;;   WebRacket currently has string/VFS/browser ports, but no
     ;;   interactive terminal port. The predicate is intentionally false
     ;;   until a terminal-backed port subtype exists.
     (func $terminal-port? (type $Prim1)
           (param $v (ref eq)) ;; any value
           (result   (ref eq))
           (global.get $false))

     (func $output-port? (type $Prim1)
           (param $v (ref eq)) ;; any/c
           (result   (ref eq))
           (if (result (ref eq))
               (call $output-port-like?/i32 (local.get $v))
               (then (global.get $true))
               (else (global.get $false)))))))

;; port-state-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate port status, current-port, flush, and close helpers.
(define port-state-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-state-runtime-only-helpers
   '(
     ;; check-input-port-open : input-port? symbol? -> void
     ;;   Raise the closed-port error under the operation that received the port.
     (func $check-input-port-open
           (param $port (ref $InputPort)) ;; input-port?
           (param $who  (ref eq))        ;; symbol?
           (if (struct.get $InputPort $closed (local.get $port))
               (then (call $raise-input-port-closed
                           (call $string-append/2
                                 (call $format/display (local.get $who))
                                 (global.get $string:input-port-closed-suffix)))
                     (unreachable))))

     ;; port-closed? : port? -> boolean?
     ;;   Read the closed state of a concrete port or a wrapper's target.
     (func $port-closed? (type $Prim1)
           (param $p (ref eq)) ;; port?
           (result   (ref eq))

           (if (result (ref eq))
               (struct.get $Port $closed
                           (call $resolve-port/who (global.get $symbol:port-closed?) (local.get $p)))
               (then (global.get $true))
               (else (global.get $false))))

     ;; close-input-port : input-port? -> void?
     ;;   Call a custom input port's close thunk once, then mark the port closed.
     (func $close-input-port (type $Prim1)
           (param $p (ref eq)) ;; input-port?
           (result   (ref eq))

           (local $port       (ref $InputPort))
           (local $custom     (ref $CustomInputPort))
           (local $close-proc (ref eq))
           (local $f          (ref $Procedure))
           (local $finv       (ref $ProcedureInvoker))
           (local $args       (ref $Args))

           (local.set $port
                      (call $resolve-input-port/who
                            (global.get $symbol:close-input-port) (local.get $p)))
           (if (struct.get $InputPort $closed (local.get $port))
               (then (return (global.get $void))))
           (if (ref.test (ref $CustomInputPort) (local.get $port))
               (then
                (local.set $custom (ref.cast (ref $CustomInputPort) (local.get $port)))
                (local.set $close-proc
                           (struct.get $CustomInputPort $close-proc
                                       (local.get $custom)))
                (if (ref.test (ref $Procedure) (local.get $close-proc))
                    (then
                     (local.set $f (ref.cast (ref $Procedure)
                                             (local.get $close-proc)))
                     (local.set $finv
                                (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $f))))
                     (local.set $args (array.new_fixed $Args 0))
                     (drop (call_ref $ProcedureInvoker
                                     (local.get $f)
                                     (local.get $args)
                                     (local.get $finv)))))))
           (struct.set $InputPort $closed (local.get $port) (i32.const 1))
           (global.get $void))

     ;; current-input-port : [input-port?] -> input-port? or void?
     ;;   Get or set the dynamically scoped input port, falling back to the root.
     (func $current-input-port (type $Prim01)
           (param $p (ref eq)) ;; optional input-port?; defaults to $missing (read)
           (result   (ref eq))

           (if (ref.eq (local.get $p) (global.get $missing))
               (then (return (call $parameter-value-or-global
                                   (global.get $prim:current-input-port)
                                   (global.get $current-input-port-value)))))
           (if (i32.eqz (call $input-port-like?/i32 (local.get $p)))
               (then (call $raise-argument-error1
                           (global.get $symbol:current-input-port)
                           (global.get $string:input-port?)
                           (local.get $p))
                     (unreachable)))
           (if (i32.eqz (ref.eq (global.get $current-parameterization-value) (global.get $false)))
               (then (return (call $extend-current-parameterization!
                                   (global.get $prim:current-input-port) (local.get $p)))))
           (global.set $current-input-port-value (local.get $p))
           (global.get $void))

     ;; current-output-port : [output-port?] -> output-port? or void?
     ;;   Get or set the dynamically scoped output port, falling back to the root.
     (func $current-output-port (type $Prim01)
           (param $p (ref eq)) ;; optional output-port?; defaults to $missing (read)
           (result   (ref eq))

           (if (ref.eq (local.get $p) (global.get $missing))
               (then (return (call $parameter-value-or-global
                                   (global.get $prim:current-output-port)
                                   (global.get $current-output-port-value)))))
           (if (i32.eqz (ref.test (ref $OutputPort) (local.get $p)))
               (then (call $raise-argument-error1
                           (global.get $symbol:current-output-port)
                           (global.get $string:output-port?)
                           (local.get $p))
                     (unreachable)))
           (if (i32.eqz (ref.eq (global.get $current-parameterization-value) (global.get $false)))
               (then (return (call $extend-current-parameterization!
                                   (global.get $prim:current-output-port) (local.get $p)))))
           (global.set $current-output-port-value (local.get $p))
           (global.get $void))

     ;; current-error-port : [output-port?] -> output-port? or void?
     ;;   Get or set the dynamically scoped error port, falling back to the root.
     (func $current-error-port (type $Prim01)
           (param $p (ref eq)) ;; optional output-port?; defaults to $missing (read)
           (result   (ref eq))

           (if (ref.eq (local.get $p) (global.get $missing))
               (then (return (call $parameter-value-or-global
                                   (global.get $prim:current-error-port)
                                   (global.get $current-error-port-value)))))
           (if (i32.eqz (ref.test (ref $OutputPort) (local.get $p)))
               (then (call $raise-argument-error1
                           (global.get $symbol:current-error-port)
                           (global.get $string:output-port?)
                           (local.get $p))
                     (unreachable)))
           (if (i32.eqz (ref.eq (global.get $current-parameterization-value) (global.get $false)))
               (then (return (call $extend-current-parameterization!
                                   (global.get $prim:current-error-port) (local.get $p)))))
           (global.set $current-error-port-value (local.get $p))
           (global.get $void))

     ;; reset-current-input-port! : -> void?
     ;;   Reset the runtime current input port to an empty string port.
     (func $reset-current-input-port! (type $Prim0)
           (result (ref eq))

           (global.set $current-input-port-value
                       (call $open-input-string
                             (global.get $string:empty)
                             (global.get $missing)))
           (global.get $void))

     ;; reset-current-output-port! : -> void?
     ;;   Reset the runtime current output port to a fresh output string port.
     (func $reset-current-output-port! (type $Prim0)
           (result (ref eq))

           (global.set $current-output-port-value
                       (call $open-output-string (global.get $missing)))
           (global.get $void))

     ;; reset-current-error-port! : -> void?
     ;;   Reset the runtime current error port to a fresh output string port.
     (func $reset-current-error-port! (type $Prim0)
           (result (ref eq))

           (global.set $current-error-port-value
                       (call $open-output-string (global.get $missing)))
           (global.get $void))

     ;; advance-discard-output-port : output-port? i32 string? -> void
     ;;   Count discarded bytes while line counting is off.
     (func $advance-discard-output-port
           (param $port (ref $OutputStringPort)) ;; shared discard port
           (param $count i32)                   ;; byte count
           (param $message (ref eq))            ;; closed-port error string
           (local $idx i32)
           (if (struct.get $OutputStringPort $closed (local.get $port))
               (then (call $raise-output-port-closed (local.get $message))
                     (unreachable)))
           (local.set $idx
                      (i32.add (struct.get $OutputStringPort $idx (local.get $port))
                               (local.get $count)))
           (struct.set $OutputStringPort $idx (local.get $port) (local.get $idx))
           (struct.set $Location $pos
                       (struct.get $OutputStringPort $loc (local.get $port))
                       (call $integer-from-i64 (i64.add (i64.extend_i32_u (local.get $idx)) (i64.const 1)))))

     ;; flush-output : [output-port?] -> void?
     ;;   Flush buffered output from a custom or VFS file output port.
     (func $flush-output (type $Prim01)
           (param $p (ref eq)) ;; optional output-port?, default = current output port
           (result   (ref eq))

           (local $port      (ref $OutputPort))
           (local $file-port (ref $OutputFilePort))
           (local $writer    (ref eq))
           (local $result    (ref eq))

           (if (ref.eq (local.get $p) (global.get $missing))
               (then (local.set $p (call $current-output-port
                                         (global.get $missing)))))
           (local.set $p (call $resolve-output-port/who (global.get $symbol:flush-output) (local.get $p)))
           (local.set $port (ref.cast (ref $OutputPort) (local.get $p)))
           (if (struct.get $OutputPort $closed (local.get $port))
               (then (call $raise-output-port-closed
                           (global.get $string:flush-output:output-port-closed))
                     (unreachable)))
           (if (ref.test (ref $CustomOutputPort) (local.get $port))
               (then
                (local.set $writer
                           (struct.get $CustomOutputPort $write-proc
                                       (ref.cast (ref $CustomOutputPort) (local.get $port))))
                (if (ref.test (ref $OutputPort) (local.get $writer))
                    (then (return_call $flush-output (local.get $writer))))
                (local.set $result
                           (call $invoke-custom-output-port-writer
                                 (ref.cast (ref $Procedure) (local.get $writer))
                                 (ref.cast (ref $Bytes) (global.get $bytes:empty))
                                 (i32.const 0)
                                 (i32.const 0)))
                (if (i32.eqz (ref.eq (local.get $result) (ref.i31 (i32.const 0))))
                    (then (call $raise-custom-output-write-result
                                (global.get $symbol:flush-output)
                                (global.get $string:flush-output:custom-write-count)
                                (local.get $result))
                          (unreachable)))
                (return (global.get $void))))
           (if (ref.test (ref $OutputFilePort) (local.get $p))
               (then
                (local.set $file-port (ref.cast (ref $OutputFilePort) (local.get $p)))
                (drop (call $webracket-vfs-write-file
                            (struct.get $OutputFilePort $path (local.get $file-port))
                            (call $get-output-bytes
                                  (local.get $p)
                                  (global.get $missing)
                                  (global.get $missing)
                                  (global.get $missing))))))
           (global.get $void))

     ;; close-output-port : output-port? -> void?
     ;;   Flush a VFS file or call a custom closer, then mark the port closed.
     (func $close-output-port (type $Prim1)
           (param $p (ref eq)) ;; output-port?
           (result   (ref eq))

           (local $port       (ref $OutputPort))
           (local $custom     (ref $CustomOutputPort))
           (local $close-proc (ref eq))
           (local $f          (ref $Procedure))
           (local $finv       (ref $ProcedureInvoker))

           (local.set $p (call $resolve-output-port/who (global.get $symbol:close-output-port) (local.get $p)))
           (local.set $port (ref.cast (ref $OutputPort) (local.get $p)))
           (if (struct.get $OutputPort $closed (local.get $port))
               (then (return (global.get $void))))
           (if (ref.test (ref $OutputFilePort) (local.get $port))
               (then (drop (call $flush-output (local.get $port)))))
           (if (ref.test (ref $CustomOutputPort) (local.get $p))
               (then
                (local.set $custom (ref.cast (ref $CustomOutputPort) (local.get $p)))
                (local.set $close-proc
                           (struct.get $CustomOutputPort $close-proc (local.get $custom)))
                (local.set $f (ref.cast (ref $Procedure) (local.get $close-proc)))
                (local.set $finv (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $f))))
                (drop (call_ref $ProcedureInvoker
                                (local.get $f)
                                (array.new_fixed $Args 0)
                                (local.get $finv)))))
           (struct.set $OutputPort $closed (local.get $port) (i32.const 1))
           (global.get $void)))))

;; port-location-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate port line-count, position, and location helpers.
(define port-location-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-location-runtime-only-helpers
   '(
     ;; valid-utf8-scalar?/i32 : i32 i32 -> i32
     ;;   Check Unicode range, surrogate exclusion, and canonical UTF-8 width.
     (func $valid-utf8-scalar?/i32
           (param $cp i32)   ;; decoded scalar
           (param $need i32) ;; number of continuation bytes
           (result i32)
           (if (i32.or (i32.gt_u (local.get $cp) (i32.const #x10FFFF))
                       (i32.and (i32.ge_u (local.get $cp) (i32.const #xD800))
                                (i32.lt_u (local.get $cp) (i32.const #xE000))))
               (then (return (i32.const 0))))
           (i32.ge_u (local.get $cp)
                     (if (result i32) (i32.eq (local.get $need) (i32.const 1))
                         (then (i32.const #x80))
                         (else
                          (if (result i32) (i32.eq (local.get $need) (i32.const 2))
                              (then (i32.const #x800))
                              (else (i32.const #x10000)))))))

     ;; advance-port-location : location? i32 i32 i32 i32 -> (values i32 i32 i32)
     ;;   Account for one byte and return the port's new UTF-8 and CRLF state.
     (func $advance-port-location
           (param $loc (ref $Location)) ;; current tracked location
           (param $byte i32)            ;; byte read or written
           (param $width i32)           ;; pending sequence width, or -1 after CR
           (param $left i32)            ;; expected continuation bytes
           (param $accum i32)           ;; partial code point
           (result i32 i32 i32)
           (local $advance i32)
           (local $delta (ref eq))
           (local $column (ref eq))

           (if (i32.and (i32.eq (local.get $width) (i32.const -1))
                        (i32.eq (local.get $byte) (i32.const 10)))
               (then (return (i32.const 0) (i32.const 0) (i32.const 0))))
           (local.set $advance (i32.const 1))
           (if (i32.and (i32.gt_u (local.get $left) (i32.const 0))
                        (i32.eq (i32.and (local.get $byte) (i32.const #xC0)) (i32.const #x80)))
               (then
                (local.set $left (i32.sub (local.get $left) (i32.const 1)))
                (local.set $accum (i32.or (i32.shl (local.get $accum) (i32.const 6))
                                          (i32.and (local.get $byte) (i32.const #x3F))))
                (if (i32.eqz (local.get $left))
                    (then
                     ;; A partial sequence counts one position per byte until a
                     ;; complete scalar lets us count it as a single character.
                     (if (call $valid-utf8-scalar?/i32
                               (local.get $accum)
                               (i32.sub (local.get $width) (i32.const 1)))
                         (then (local.set $advance (i32.sub (i32.const 2) (local.get $width)))))
                     (local.set $width (i32.const 0))
                     (local.set $accum (i32.const 0)))))
               (else
                (local.set $width (i32.const 0))
                (local.set $left (i32.const 0))
                (local.set $accum (i32.const 0))
                (if (i32.and (i32.ge_u (local.get $byte) (i32.const #xC2))
                             (i32.le_u (local.get $byte) (i32.const #xF4)))
                    (then (call $bytes->string/utf-8:determine-utf-8-sequence (local.get $byte))
                          (local.set $accum)
                          (local.set $left)
                          (local.set $width (i32.add (local.get $left) (i32.const 1)))))))
           (local.set $delta (ref.i31 (i32.shl (local.get $advance) (i32.const 1))))
           (struct.set $Location $pos (local.get $loc)
                       (call $integer-add/2 (struct.get $Location $pos (local.get $loc)) (local.get $delta)))
           (if (i32.or (i32.eq (local.get $byte) (i32.const 13))
                       (i32.eq (local.get $byte) (i32.const 10)))
               (then
                (struct.set $Location $line (local.get $loc)
                            (call $integer-add/2 (struct.get $Location $line (local.get $loc))
                                  (ref.i31 (i32.const 2))))
                (struct.set $Location $col (local.get $loc) (ref.i31 (i32.const 0)))
                (local.set $width (if (result i32) (i32.eq (local.get $byte) (i32.const 13))
                                      (then (i32.const -1))
                                      (else (i32.const 0)))))
               (else
                (local.set $column (struct.get $Location $col (local.get $loc)))
                (if (i32.eq (local.get $byte) (i32.const 9))
                    (then (local.set $delta
                                     (ref.i31
                                      (i32.shl
                                       (i32.sub (i32.const 8)
                                                (i32.and (call $exact-nonnegative-integer->i32/saturating
                                                               (local.get $column))
                                                         (i32.const 7)))
                                       (i32.const 1))))))
                (struct.set $Location $col (local.get $loc)
                            (call $integer-add/2 (local.get $column) (local.get $delta)))))
           (local.get $width)
           (local.get $left)
           (local.get $accum))

     ;; Note:
     ;;   WebRacket's current string ports always track line and column
     ;;   information, so enabling line counting is a no-op.
     ;;
     ;;   For now the primitives port-count-lines! and port-counts-lines?
     ;;   exists to preserve compatibility with Racket
     ;;   programs that explicitly request line counting.
     ;;
     (func $port-count-lines! (type $Prim1)
           (param $p (ref eq))
           (result   (ref eq))

           (local $port (ref $Port))
           (local $loc (ref $Location))

           (local.set $port (call $resolve-port/who (global.get $symbol:port-count-lines!) (local.get $p)))
           (if (struct.get $Port $closed (local.get $port))
               (then
                (if (ref.test (ref $OutputPort) (local.get $port))
                    (then (call $raise-output-port-closed
                                (global.get $string:port-count-lines!:output-port-closed)))
                    (else (call $raise-input-port-closed
                                (global.get $string:port-count-lines!:input-port-closed))))
                (unreachable)))
           (local.set $loc (struct.get $Port $loc (local.get $port)))
           (if (ref.eq (struct.get $Location $line (local.get $loc)) (global.get $false))
               (then (struct.set $Location $line (local.get $loc) (ref.i31 (i32.const 2)))
                     (struct.set $Location $col (local.get $loc) (ref.i31 (i32.const 0)))))
           (global.get $void))

     ;; Note:
     ;;   See previous note.
     (func $port-counts-lines? (type $Prim1)
           (param $p (ref eq))
           (result   (ref eq))

           (local $port (ref $Port))

           (local.set $port (call $resolve-port/who (global.get $symbol:port-counts-lines?) (local.get $p)))
           (if (i32.or (struct.get $Port $closed (local.get $port))
                       (ref.eq (struct.get $Location $line
                                           (struct.get $Port $loc (local.get $port)))
                               (global.get $false)))
               (then (return (global.get $false))))
           (global.get $true))

     ;; file-position* : port? -> (or/c exact-nonnegative-integer? #f)
     ;;   Return the known byte position for WebRacket string/VFS ports.
     ;;   Other future port kinds should return #f when the position is
     ;;   unknown instead of raising.
     (func $file-position* (type $Prim1)
           (param $p (ref eq)) ;; port?
           (result   (ref eq))

           (local $port (ref $Port))

           (local.set $port (call $resolve-port/who (global.get $symbol:file-position*) (local.get $p)))
           (if (struct.get $Port $closed (local.get $port))
               (then (if (ref.test (ref $OutputPort) (local.get $port))
                         (then (call $raise-output-port-closed
                                     (global.get $string:file-position*:output-port-closed)))
                         (else (call $raise-input-port-closed
                                     (global.get $string:file-position*:input-port-closed))))
                     (unreachable)))
           (call $integer-from-i64 (i64.extend_i32_u (struct.get $Port $idx (local.get $port)))))

     ;; $port-next-location : port? -> $Values
     ;;   Preserve the ordinary primitive ABI for first-class and indirect calls.
     (func $port-next-location (type $Prim1)
           (param $p (ref eq)) ;; port
           (result (ref eq))
           (array.new_fixed $Values 3 (call $port-next-location.results (local.get $p))))

     ;; $port-next-location.results : port? -> (values any/c any/c any/c)
     ;;   Validate once and return the tagged line, column and position in order.
     (func $port-next-location.results
           (param $p (ref eq)) ;; port
           (result (ref eq) (ref eq) (ref eq))

           (local $port (ref $Port))
           (local $loc  (ref null $Location))
           (local.set $port (call $resolve-port/who (global.get $symbol:port-next-location) (local.get $p)))
           (if (struct.get $Port $closed (local.get $port))
               (then (if (ref.test (ref $OutputPort) (local.get $port))
                         (then (call $raise-output-port-closed
                                     (global.get $string:port-next-location:output-port-closed)))
                         (else (call $raise-input-port-closed
                                     (global.get $string:port-next-location:input-port-closed))))
                     (unreachable)))
           (local.set $loc (struct.get $Port $loc (local.get $port)))
           (struct.get $Location $line (local.get $loc))
           (struct.get $Location $col  (local.get $loc))
           (struct.get $Location $pos  (local.get $loc))))))

;; port-byte-string-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate byte/string port constructors and byte extraction helpers.
(define port-byte-string-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-byte-string-runtime-only-helpers
   '(
     (func $open-input-bytes (type $Prim12)
           (param $bstr-raw (ref eq)) ;; bytes?
           (param $name     (ref eq)) ;; optional any/c, default = 'string
           (result          (ref eq))

           (local $bstr      (ref $Bytes))
           (local $port-bs   (ref $Bytes))
           (local $name-val  (ref eq))
           (local $src-arr   (ref $I8Array))
           (local $arr       (ref $I8Array))
           (local $len       i32)
           (local $loc       (ref $Location))
           (local $immutable i32)

           ;; --- Initialize non-defaultable locals ---
           (local.set $bstr    (ref.cast (ref $Bytes) (global.get $bytes:empty)))
           (local.set $port-bs (ref.cast (ref $Bytes) (global.get $bytes:empty)))
           ;; --- Validate byte string argument ---
           (if (i32.eqz (ref.test (ref $Bytes) (local.get $bstr-raw)))
               (then (call $raise-argument-error1
                           (global.get $symbol:open-input-bytes)
                           (global.get $string:bytes?)
                           (local.get $bstr-raw))
                     (unreachable)))
           (local.set $bstr (ref.cast (ref $Bytes) (local.get $bstr-raw)))
           ;; --- Determine port name, honoring optional argument ---
           (local.set $name-val
                      (if (result (ref eq))
                          (ref.eq (local.get $name) (global.get $missing))
                          (then (global.get $symbol:string))
                          (else (local.get $name))))
           ;; --- Ensure the port holds an immutable copy of the bytes ---
           (local.set $immutable (struct.get $Bytes $immutable (local.get $bstr)))
           (local.set $src-arr (struct.get $Bytes $bs (local.get $bstr)))
           (if (i32.eq (local.get $immutable) (i32.const 1))
               (then (local.set $port-bs (local.get $bstr)))
               (else
                (local.set $port-bs
                           (struct.new $Bytes
                                       (struct.get $Bytes $hash (local.get $bstr))
                                       (i32.const 1)
                                       (call $i8array-copy
                                             (local.get $src-arr)
                                             (i32.const 0)
                                             (call $i8array-length (local.get $src-arr)))))))
           ;; --- Cache backing array and byte length ---
           (local.set $arr (struct.get $Bytes $bs (local.get $port-bs)))
           (local.set $len (array.len (local.get $arr)))
           ;; --- Initialize location and construct the port ---
           (local.set $loc (ref.cast (ref $Location) (call $make-initial-location)))
           (struct.new $InputStringPort
                       (i32.const 0)         ;; $hash
                       (local.get $name-val) ;; $name
                       (i32.const 0)         ;; $closed
                       (local.get $port-bs)  ;; $bytes
                       (local.get $len)      ;; $len
                       (i32.const 0)         ;; $idx
                       (local.get $loc)      ;; $loc
                       (global.get $false)   ;; $read-handler
                       (i32.const 0)         ;; $utf8-len
                       (i32.const 0)         ;; $utf8-left
                       (i32.const 0)         ;; $utf8-accum
                       (i64.const 0)))       ;; $progress

     (func $open-input-string (type $Prim12)
           (param $str-raw (ref eq)) ;; string?
           (param $name    (ref eq)) ;; optional any/c, default = 'string
           (result         (ref eq))

           (local $str      (ref $String))
           (local $name-val (ref eq))
           (local $bytes    (ref $Bytes))
           (local $arr      (ref $I8Array))
           (local $len      i32)
           (local $loc      (ref $Location))

           ;; --- Validate string argument ---
           (if (i32.eqz (ref.test (ref $String) (local.get $str-raw)))
               (then (call $raise-argument-error1
                           (global.get $symbol:open-input-string)
                           (global.get $string:string?)
                           (local.get $str-raw))
                     (unreachable)))
           (local.set $str (ref.cast (ref $String) (local.get $str-raw)))
           ;; --- Determine port name, honoring optional argument ---
           (local.set $name-val
                      (if (result (ref eq))
                          (ref.eq (local.get $name) (global.get $missing))
                          (then (global.get $symbol:string))
                          (else (local.get $name))))
           ;; --- Convert string contents to immutable UTF-8 bytes ---
           (local.set $bytes
                      (ref.cast (ref $Bytes)
                                (call $string->bytes/utf-8
                                      (local.get $str)
                                      (global.get $missing)
                                      (global.get $missing)
                                      (global.get $missing))))
           (local.set $arr (struct.get $Bytes $bs (local.get $bytes)))
           (local.set $len (array.len (local.get $arr)))
           ;; --- Initialize location and construct the port ---
           (local.set $loc (ref.cast (ref $Location) (call $make-initial-location)))
           (struct.new $InputStringPort
                       (i32.const 0)          ;; $hash
                       (local.get $name-val)  ;; $name
                       (i32.const 0)          ;; $closed
                       (local.get $bytes)     ;; $bytes
                       (local.get $len)       ;; $len (byte length)
                       (i32.const 0)          ;; $idx
                       (local.get $loc)       ;; $loc
                       (global.get $false)    ;; $read-handler
                       (i32.const 0)          ;; $utf8-len
                       (i32.const 0)          ;; $utf8-left
                       (i32.const 0)          ;; $utf8-accum
                       (i64.const 0)))        ;; $progress


     (func $open-output-bytes (type $Prim01)
           (param $name (ref eq)) ;; optional any/c, default = 'string
           (result (ref eq))

           (local $bs       (ref $Bytes))
           (local $loc      (ref $Location))
           (local $name-val (ref eq))
           (local $port     (ref $OutputStringPort))
           ;; Step 1: Allocate the backing I8Array with capacity 32 and fill with 0
           (local.set $bs
                      (struct.new $Bytes
                        (i32.const 0)                                       ;; hash = 0
                        (i32.const 0)                                       ;; mutable = false
                        (call $i8make-array (i32.const 32) (i32.const 0)))) ;; backing array
           ;; Step 2: Make initial location: (line 1, col 0, pos 1)
           (local.set $loc (ref.cast (ref $Location) (call $make-initial-location)))
           ;; Step 3: Determine the port name, defaulting to 'string
           (local.set $name-val
                      (if (result (ref eq))
                          (ref.eq (local.get $name) (global.get $missing))
                          (then (global.get $symbol:string))
                          (else (local.get $name))))
           ;; Step 4: Construct and return the StringPort
           (local.set $port
                      (struct.new $OutputStringPort
                                  (i32.const 0)                 ;; $hash
                                  (local.get $name-val)         ;; $name  : (ref eq)
                                  (i32.const 0)                 ;; $closed
                                  (local.get $bs)               ;; $bytes : (ref $Bytes)
                                  (i32.const 32)                ;; $len   : i32
                                  (i32.const 0)                 ;; $idx   : i32
                                  (local.get $loc)              ;; $loc   : (ref $Location)
                                  (i32.const 0)                 ;; $utf8-len
                                  (i32.const 0)                 ;; $utf8-left
                                  (i32.const 0)))               ;; $utf8-accum
           (local.get $port))

     (func $open-output-string (type $Prim01)
           (param $name (ref eq)) ;; optional any/c, default = 'string
           (result (ref eq))

           (local $port     (ref $OutputStringPort))
           (local $name-val (ref eq))
           ;; Determine the port name, defaulting to 'string when omitted
           (local.set $name-val
                      (if (result (ref eq))
                          (ref.eq (local.get $name) (global.get $missing))
                          (then (global.get $symbol:string))
                          (else (local.get $name))))
           ;; Reuse the byte-backed string port and update its name field
           (local.set $port (ref.cast (ref $OutputStringPort)
                                      (call $open-output-bytes (global.get $missing))))
           (struct.set $OutputStringPort $name (local.get $port) (local.get $name-val))
           (local.get $port))

     (func $format-get-output-bytes:port-content
           (param $port (ref null $OutputStringPort))
           (result      (ref $String))

           (call $string-append/2
                 (call $string-append/2
                       (global.get $string:get-output-bytes:output-port-prefix)
                       (call $format/display
                             (struct.get $OutputStringPort $name (local.get $port))))
                 (global.get $string:get-output-bytes:output-port-suffix)))

     (func $raise-get-output-bytes:port-expected
           (param $x (ref eq))

           (call $raise-argument-error1
                 (global.get $symbol:get-output-bytes)
                 (global.get $string:get-output-bytes:output-string-port-contract)
                 (local.get $x))
           (unreachable))

     (func $raise-get-output-bytes:start-expected
           (param $x (ref eq))

           (call $raise-argument-error1
                 (global.get $symbol:get-output-bytes)
                 (global.get $string:exact-nonnegative-integer?)
                 (local.get $x))
           (unreachable))

     (func $raise-get-output-bytes:end-expected
           (param $x (ref eq))

           (call $raise-argument-error1
                 (global.get $symbol:get-output-bytes)
                 (global.get $string:get-output-bytes:end-index-contract)
                 (local.get $x))
           (unreachable))

     (func $raise-get-output-bytes:range
           (param $reason      (ref eq))
           (param $index-label (ref eq))
           (param $port        (ref null $OutputStringPort))
           (param $idx         i32)
           (param $range-start i32)
           (param $range-end   i32)

           (local $out     (ref $GrowableArray))
           (local $message (ref $String))

           (local.set $out
                      (call $make-growable-array (i32.const 11)))
           (call $growable-array-add! (local.get $out)
                 (call $format/display (global.get $symbol:get-output-bytes)))
           (call $growable-array-add! (local.get $out)
                 (local.get $reason))
           (call $growable-array-add! (local.get $out)
                 (local.get $index-label))
           (call $growable-array-add! (local.get $out)
                 (call $format/display
                       (call $integer-from-i64
                             (i64.extend_i32_u (local.get $idx)))))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:get-output-bytes:valid-range-open))
           (call $growable-array-add! (local.get $out)
                 (call $format/display
                       (call $integer-from-i64
                             (i64.extend_i32_u (local.get $range-start)))))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:get-output-bytes:valid-range-separator))
           (call $growable-array-add! (local.get $out)
                 (call $format/display
                       (call $integer-from-i64
                             (i64.extend_i32_u (local.get $range-end)))))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:string-ref:valid-range-close))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:get-output-bytes:port-content))
           (call $growable-array-add! (local.get $out)
                 (call $format-get-output-bytes:port-content (local.get $port)))
           (local.set $message
                      (call $growable-array-of-strings->string (local.get $out)))
           (call $raise
                 (call $exn:fail:contract/make
                       (local.get $message)
                       (call $current-continuation-marks (global.get $missing)))
                 (global.get $true))
           (unreachable))

     (func $get-output-bytes (type $Prim14)
           (param $out    (ref eq))
           (param $reset? (ref eq)) ;; optional any/c, default = #f
           (param $start  (ref eq)) ;; optional exact-nonnegative-integer?, default = 0
           (param $end    (ref eq)) ;; optional exact-nonnegative-integer?, default = current output length
           (result        (ref eq))

           (local $sp   (ref null $OutputStringPort))
           (local $bs   (ref $Bytes))
           (local $idx  i32)
           (local $from i32)
           (local $to   i32)
           (local $src  (ref $I8Array))
           (local $dest (ref $I8Array))
           (local $res  (ref $Bytes))
           ;; 1. Check that $out is a StringPort
           (if (ref.test (ref $OutputStringPort) (local.get $out))
               (then (local.set $sp (ref.cast (ref $OutputStringPort) (local.get $out))))
               (else (call $raise-get-output-bytes:port-expected (local.get $out))))
           ;; 2. Get internal byte string and index
           (local.set $bs  (struct.get $OutputStringPort $bytes (local.get $sp)))
           (local.set $idx (struct.get $OutputStringPort $idx   (local.get $sp)))
           ;; 3. Extract the I8Array from the Bytes object
           (local.set $src (struct.get $Bytes $bs (local.get $bs)))
           ;; 4. Decode the optional slice bounds. The visible content is
           ;;    the written prefix [0, idx), not the backing capacity.
           (if (ref.eq (local.get $start) (global.get $missing))
               (then (local.set $from (i32.const 0)))
               (else
                (local.set $from
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $start)))
                (if (i32.lt_s (local.get $from) (i32.const 0))
                    (then (call $raise-get-output-bytes:start-expected
                                (local.get $start))))))
           (if (i32.or (ref.eq (local.get $end) (global.get $missing))
                       (ref.eq (local.get $end) (global.get $false)))
               (then (local.set $to (local.get $idx)))
               (else
                (local.set $to
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $end)))
                (if (i32.lt_s (local.get $to) (i32.const 0))
                    (then (call $raise-get-output-bytes:end-expected
                                (local.get $end))))))
           (if (i32.gt_u (local.get $from) (local.get $idx))
               (then (call $raise-get-output-bytes:range
                           (global.get $string:substring:starting-index-out-of-range)
                           (global.get $string:substring:starting-index)
                           (local.get $sp)
                           (local.get $from)
                           (i32.const 0)
                           (local.get $idx))))
           (if (i32.or (i32.gt_u (local.get $to) (local.get $idx))
                       (i32.lt_u (local.get $to) (local.get $from)))
               (then (call $raise-get-output-bytes:range
                           (global.get $string:substring:ending-index-out-of-range)
                           (global.get $string:substring:ending-index)
                           (local.get $sp)
                           (local.get $to)
                           (local.get $from)
                           (local.get $idx))))
           ;; 5. Allocate a new array for the requested slice.
           (local.set $dest (call $i8make-array
                                  (i32.sub (local.get $to) (local.get $from))
                                  (i32.const 0)))
           ;; 6. Copy contents into the new array
           (drop (call $i8array-copy!/error
                       (local.get $dest)            ;; dest
                       (i32.const 0)                ;; dest-start
                       (local.get $src)             ;; src
                       (local.get $from)             ;; src-start
                       (local.get $to)))             ;; src-end
           ;; 7. Return a mutable snapshot backed by the copied array.
           (local.set $res
                      (struct.new $Bytes
                                  (i32.const 0)              ;; hash
                                  (i32.const 0)              ;; mutable
                                  (local.get $dest)))        ;; backing array
           ;; 8. A true reset? clears the visible output but keeps capacity.
           (if (i32.and
                (i32.eqz (ref.eq (local.get $reset?) (global.get $false)))
                (i32.eqz (ref.eq (local.get $reset?) (global.get $missing))))
               (then (struct.set $OutputStringPort $idx (local.get $sp) (i32.const 0))
                     (struct.set $OutputStringPort $utf8-len (local.get $sp) (i32.const 0))
                     (struct.set $OutputStringPort $utf8-left (local.get $sp) (i32.const 0))
                     (struct.set $OutputStringPort $utf8-accum (local.get $sp) (i32.const 0))))
           ;; 9. Return the new Bytes
           (local.get $res)))))

;; port-output-string-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate output string extraction and convenience helpers.
(define port-output-string-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-output-string-runtime-only-helpers
   (list
    `(func $get-output-string (type $Prim1)
           (param $out (ref eq))
           (result     (ref eq))

           (local $bs (ref $Bytes))

           (local.set $bs
                      (ref.cast (ref $Bytes)
                                (call $get-output-bytes
                                      (local.get $out)
                                      (global.get $missing)
                                      (global.get $missing)
                                      (global.get $missing))))
           (call $bytes->string/utf-8
                 (local.get $bs)
                 ;; Replacement character #\uFFFD
                 (ref.i31 (i32.or (i32.shl (i32.const 65533) (i32.const ,char-shift))
                                  (i32.const ,char-tag)))
                 (global.get $missing)
                 (global.get $missing)))

    '(func $call-with-output-string (type $Prim1)
           (param $proc (ref eq)) ;; procedure?
           (result      (ref eq))

           (local $f    (ref $Procedure))
           (local $finv (ref $ProcedureInvoker))
           (local $port (ref $OutputStringPort))
           (local $args (ref $Args))

           ;; 1. Ensure the argument is a one-argument procedure
           (local.set $f
                      (call $check-procedure-arity/who
                            (global.get $symbol:call-with-output-string)
                            (global.get $string:call-with-output-string-procedure)
                            (local.get $proc)
                            (i32.const 1)))

           ;; 2. Open a fresh output string port
           (local.set $port
                      (ref.cast (ref $OutputStringPort)
                                (call $open-output-string (global.get $missing))))

           ;; 3. Prepare the procedure invocation with the port argument
           (local.set $finv (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $f))))
           (local.set $args (array.new_fixed $Args 1 (local.get $port)))

           ;; 4. Invoke the procedure and ignore its result
           (drop (call_ref $ProcedureInvoker
                           (local.get $f)
                           (local.get $args)
                           (local.get $finv)))

           ;; 5. Return the accumulated output as a string
           (call $get-output-string (local.get $port))))))

;; port-custom-constructor-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate custom input and output port constructors.
(define port-custom-constructor-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-custom-constructor-runtime-only-helpers
   '(
     (func $check-port-procedure-or-false/who
           (param $who      (ref eq))
           (param $expected (ref eq))
           (param $v        (ref eq))
           (param $arity    i32)

           (if (ref.eq (local.get $v) (global.get $false))
               (then)
               (else
                (drop (call $check-procedure-arity/who
                            (local.get $who)
                            (local.get $expected)
                            (local.get $v)
                            (local.get $arity))))))

     (func $check-port-init-position/who
           (param $who (ref eq))
           (param $v   (ref eq))

           (if (ref.eq (local.get $v) (global.get $false))
               (then (return)))
           (if (call $port-like?/i32 (local.get $v))
               (then (return)))
           (if (ref.eq (call $exact-positive-integer? (local.get $v))
                       (global.get $true))
               (then (return)))
           (if (ref.eq (call $procedure? (local.get $v))
                       (global.get $true))
               (then (drop (call $check-procedure-arity/who
                                  (local.get $who)
                                  (global.get $string:port-init-position-contract)
                                  (local.get $v)
                                  (i32.const 0)))
                     (return)))
           (call $raise-argument-error1
                 (local.get $who)
                 (global.get $string:port-init-position-contract)
                 (local.get $v))
           (unreachable))

     (func $check-port-buffer-mode/who
           (param $who (ref eq))
           (param $v   (ref eq))

           (if (ref.eq (local.get $v) (global.get $false))
               (then)
               (else
                (drop (call $check-procedure-arity/who
                            (local.get $who)
                            (global.get $string:port-buffer-mode-contract)
                            (local.get $v)
                            (i32.const 0)))
                (drop (call $check-procedure-arity/who
                            (local.get $who)
                            (global.get $string:port-buffer-mode-contract)
                            (local.get $v)
                            (i32.const 1))))))

     (func $check-output-write-special/who
           (param $who (ref eq))
           (param $v   (ref eq))

           (if (ref.eq (local.get $v) (global.get $false))
               (then (return)))
           (if (call $output-port-like?/i32 (local.get $v))
               (then (return)))
           (if (ref.eq (call $procedure? (local.get $v))
                       (global.get $true))
               (then (drop (call $check-procedure-arity/who
                                  (local.get $who)
                                  (global.get $string:output-port-write-special-contract)
                                  (local.get $v)
                                  (i32.const 3)))
                     (return)))
           (call $raise-argument-error1
                 (local.get $who)
                 (global.get $string:output-port-write-special-contract)
                 (local.get $v))
           (unreachable))

     ;; make-port-initial-location : init-position -> location
     ;;   Initialize custom-port locations from exact-positive integers and #f.
     (func $make-port-initial-location
           (param $init-position (ref eq))
           (result (ref $Location))

           (if (ref.eq (local.get $init-position) (global.get $false))
               (then (return
                      (struct.new $Location
                                  (i32.const 0)
                                  (global.get $false)
                                  (global.get $false)
                                  (global.get $false)))))
           (if (ref.eq (call $exact-positive-integer? (local.get $init-position))
                       (global.get $true))
               (then (return
                      (struct.new $Location
                                  (i32.const 0)
                                  (global.get $false)
                                  (global.get $false)
                                  (local.get $init-position)))))
           ;; Port and procedure init-position cases are accepted by the
           ;; constructor contract, but dynamic position tracking is not
           ;; modeled yet.
           (ref.cast (ref $Location) (call $make-initial-location)))

     ;; NOTE: Procedure-based custom ports currently support only immediate
     ;;       byte operations without events or special results.
     (func $make-input-port (type $Prim>=4)
           (param $name   (ref eq)) ;; any/c
           (param $read   (ref eq)) ;; input-port? or procedure?
           (param $peek   (ref eq)) ;; input-port? or #f
           (param $close  (ref eq)) ;; procedure?
           (param $rest   (ref eq)) ;; list of optional arguments (get-progress-evt commit get-location count-lines! init-position buffer-mode)
           (result        (ref eq))

           (local $args          (ref eq))
           (local $node          (ref $Pair))
           (local $arg           (ref eq))
           (local $count         i32)
           (local $progress-evt  (ref eq))
           (local $commit-proc   (ref eq))
           (local $get-location  (ref eq))
           (local $count-lines!  (ref eq))
           (local $init-position (ref eq))
           (local $buffer-mode   (ref eq))
           (local $loc           (ref $Location))
           (local $bytes         (ref $Bytes))

           ;; --- Initialize optional arguments with their defaults ---
           (local.set $progress-evt  (global.get $false))
           (local.set $commit-proc   (global.get $false))
           (local.set $get-location  (global.get $false))
           (local.set $count-lines!  (global.get $void))
           (local.set $init-position (ref.i31 (i32.shl (i32.const 1) (i32.const 1))))
           (local.set $buffer-mode   (global.get $false))

           ;; --- Decode optional rest arguments ---
           (local.set $args  (local.get $rest))
           (local.set $count (i32.const 0))
           (block $done
                  (loop $loop
                        (if (ref.eq (local.get $args) (global.get $null))
                            (then (br $done)))
                        (local.set $node  (ref.cast (ref $Pair) (local.get $args)))
                        (local.set $arg   (struct.get $Pair $a (local.get $node)))
                        (local.set $args  (struct.get $Pair $d (local.get $node)))
                        (local.set $count (i32.add (local.get $count) (i32.const 1)))
                        (if (i32.gt_u (local.get $count) (i32.const 6))
                            (then (call $primitive-invoke:raise-arity-error
                                        (ref.cast (ref $PrimitiveProcedure)
                                                  (global.get $prim:make-input-port))
                                        (local.get $count))
                                  (unreachable)))
                        (if (i32.eq (local.get $count) (i32.const 1))
                            (then (local.set $progress-evt (local.get $arg)))
                            (else
                             (if (i32.eq (local.get $count) (i32.const 2))
                                 (then (local.set $commit-proc (local.get $arg)))
                                 (else
                                  (if (i32.eq (local.get $count) (i32.const 3))
                                      (then (local.set $get-location (local.get $arg)))
                                      (else
                                       (if (i32.eq (local.get $count) (i32.const 4))
                                           (then (local.set $count-lines! (local.get $arg)))
                                           (else
                                            (if (i32.eq (local.get $count) (i32.const 5))
                                                (then (local.set $init-position (local.get $arg)))
                                                (else (local.set $buffer-mode (local.get $arg))))))))))))
                        (br $loop)))

           ;; --- Ensure read-in is either an input port or a one-argument procedure ---
           (if (i32.eqz (i32.or (call $input-port-like?/i32 (local.get $read))
                                (ref.eq (call $procedure? (local.get $read))
                                        (global.get $true))))
               (then (call $raise-argument-error1
                           (global.get $symbol:make-input-port)
                           (global.get $string:input-port-read-contract)
                           (local.get $read))
                     (unreachable)))
           (if (ref.eq (call $procedure? (local.get $read))
                       (global.get $true))
               (then (drop (call $check-procedure-arity/who
                                  (global.get $symbol:make-input-port)
                                  (global.get $string:input-port-read-contract)
                                  (local.get $read)
                                  (i32.const 1)))))

           ;; --- Ensure peek-in is #f, an input port, or a three-argument procedure ---
           (if (i32.eqz (ref.eq (local.get $peek) (global.get $false)))
               (then
                (if (i32.eqz (i32.or (call $input-port-like?/i32 (local.get $peek))
                                     (ref.eq (call $procedure? (local.get $peek))
                                             (global.get $true))))
                    (then (call $raise-argument-error1
                                (global.get $symbol:make-input-port)
                                (global.get $string:input-port-peek-contract)
                                (local.get $peek))
                          (unreachable)))
                (if (ref.eq (call $procedure? (local.get $peek))
                            (global.get $true))
                    (then (drop (call $check-procedure-arity/who
                                       (global.get $symbol:make-input-port)
                                       (global.get $string:input-port-peek-contract)
                                       (local.get $peek)
                                       (i32.const 3)))))))

           (drop (call $check-procedure-arity/who
                       (global.get $symbol:make-input-port)
                       (global.get $string:port-procedure-arity-0)
                       (local.get $close)
                       (i32.const 0)))
           (if (i32.ge_u (local.get $count) (i32.const 1))
               (then (call $check-port-procedure-or-false/who
                           (global.get $symbol:make-input-port)
                           (global.get $string:port-procedure-arity-0-or-false)
                           (local.get $progress-evt)
                           (i32.const 0))))
           (if (i32.ge_u (local.get $count) (i32.const 2))
               (then (call $check-port-procedure-or-false/who
                           (global.get $symbol:make-input-port)
                           (global.get $string:port-procedure-arity-3-or-false)
                           (local.get $commit-proc)
                           (i32.const 3))))
           (if (i32.or
                (i32.xor (ref.eq (local.get $progress-evt) (global.get $false))
                         (ref.eq (local.get $commit-proc) (global.get $false)))
                (i32.and (ref.eq (local.get $peek) (global.get $false))
                         (i32.eqz (ref.eq (local.get $progress-evt) (global.get $false)))))
               (then (call $raise
                           (call $exn:fail:contract/make
                                 (global.get $string:progress-evt:paired-callbacks)
                                 (call $current-continuation-marks (global.get $missing)))
                           (global.get $true))
                     (unreachable)))
           (if (i32.ge_u (local.get $count) (i32.const 3))
               (then (call $check-port-procedure-or-false/who
                           (global.get $symbol:make-input-port)
                           (global.get $string:port-procedure-arity-0-or-false)
                           (local.get $get-location)
                           (i32.const 0))))
           (if (i32.ge_u (local.get $count) (i32.const 4))
               (then (call $check-port-procedure-or-false/who
                           (global.get $symbol:make-input-port)
                           (global.get $string:port-procedure-arity-0-or-false)
                           (local.get $count-lines!)
                           (i32.const 0))))
           (if (i32.ge_u (local.get $count) (i32.const 5))
               (then (call $check-port-init-position/who
                           (global.get $symbol:make-input-port)
                           (local.get $init-position))))
           (if (i32.ge_u (local.get $count) (i32.const 6))
               (then (call $check-port-buffer-mode/who
                           (global.get $symbol:make-input-port)
                           (local.get $buffer-mode))))

           (local.set $bytes (ref.cast (ref $Bytes) (global.get $bytes:empty)))
           (local.set $loc   (call $make-port-initial-location (local.get $init-position)))

           (struct.new $CustomInputPort
                       (i32.const 0)              ;; $hash
                       (local.get $name)          ;; $name
                       (i32.const 0)              ;; $closed
                       (local.get $bytes)         ;; $bytes (scratch buffer)
                       (i32.const 0)              ;; $len placeholder
                       (i32.const 0)              ;; $idx placeholder
                       (local.get $loc)           ;; $loc
                       (global.get $false)        ;; $read-handler
                       (local.get $read)          ;; $read-proc
                       (local.get $peek)          ;; $peek-proc
                       (local.get $close)         ;; $close-proc
                       (local.get $progress-evt)  ;; $get-progress-evt
                       (local.get $commit-proc)   ;; $commit-proc
                       (local.get $get-location)  ;; $get-location-proc
                       (local.get $count-lines!)  ;; $count-lines-proc
                       (local.get $init-position) ;; $init-position-arg
                       (local.get $buffer-mode)   ;; $buffer-mode-arg
                       (ref.null $GrowableBytes)  ;; automatic peek buffer
                       (i32.const 0)              ;; lookahead start
                       (i32.const 0)))            ;; pending EOF

     ;; make-output-port : any/c evt? (or/c output-port? procedure?) procedure? ... -> output-port?
     ;;   First useful custom-output-port slice: support byte/string writes
     ;;   via either an output-port delegate or a five-argument write
     ;;   procedure. Events and special writes are stored but not modeled
     ;;   by the current single-threaded runtime.
     (func $make-output-port (type $Prim>=4)
           (param $name  (ref eq)) ;; any/c
           (param $evt   (ref eq)) ;; evt?; signals write readiness
           (param $write (ref eq)) ;; output-port? or procedure?
           (param $close (ref eq)) ;; procedure?
           (param $rest  (ref eq)) ;; optional arguments
           (result       (ref eq))

           (local $args              (ref eq))
           (local $node              (ref $Pair))
           (local $arg               (ref eq))
           (local $count             i32)
           (local $write-special     (ref eq))
           (local $get-write-evt     (ref eq))
           (local $get-write-special (ref eq))
           (local $get-location      (ref eq))
           (local $count-lines!      (ref eq))
           (local $init-position     (ref eq))
           (local $buffer-mode       (ref eq))
           (local $loc               (ref $Location))
           (local $bytes             (ref $Bytes))

           (local.set $write-special     (global.get $false))
           (local.set $get-write-evt     (global.get $false))
           (local.set $get-write-special (global.get $false))
           (local.set $get-location      (global.get $false))
           (local.set $count-lines!      (global.get $void))
           (local.set $init-position     (ref.i31 (i32.shl (i32.const 1) (i32.const 1))))
           (local.set $buffer-mode       (global.get $false))

           (local.set $args  (local.get $rest))
           (local.set $count (i32.const 0))
           (block $done
                  (loop $loop
                        (if (ref.eq (local.get $args) (global.get $null))
                            (then (br $done)))
                        (local.set $node  (ref.cast (ref $Pair) (local.get $args)))
                        (local.set $arg   (struct.get $Pair $a (local.get $node)))
                        (local.set $args  (struct.get $Pair $d (local.get $node)))
                        (local.set $count (i32.add (local.get $count) (i32.const 1)))
                        (if (i32.gt_u (local.get $count) (i32.const 7))
                            (then (call $primitive-invoke:raise-arity-error
                                        (ref.cast (ref $PrimitiveProcedure)
                                                  (global.get $prim:make-output-port))
                                        (local.get $count))
                                  (unreachable)))
                        (if (i32.eq (local.get $count) (i32.const 1))
                            (then (local.set $write-special (local.get $arg)))
                            (else
                             (if (i32.eq (local.get $count) (i32.const 2))
                                 (then (local.set $get-write-evt (local.get $arg)))
                                 (else
                                  (if (i32.eq (local.get $count) (i32.const 3))
                                      (then (local.set $get-write-special (local.get $arg)))
                                      (else
                                       (if (i32.eq (local.get $count) (i32.const 4))
                                           (then (local.set $get-location (local.get $arg)))
                                           (else
                                            (if (i32.eq (local.get $count) (i32.const 5))
                                                (then (local.set $count-lines! (local.get $arg)))
                                                (else
                                                 (if (i32.eq (local.get $count) (i32.const 6))
                                                     (then (local.set $init-position (local.get $arg)))
                                                     (else (local.set $buffer-mode (local.get $arg))))))))))))))
                        (br $loop)))

           (if (ref.eq (call $evt? (local.get $evt))
                       (global.get $false))
               (then (call $raise-argument-error1
                           (global.get $symbol:make-output-port)
                           (global.get $string:evt?)
                           (local.get $evt))
                     (unreachable)))
           (if (i32.eqz (i32.or (ref.test (ref $OutputPort) (local.get $write))
                                (ref.eq (call $procedure? (local.get $write))
                                        (global.get $true))))
               (then (call $raise-argument-error1
                           (global.get $symbol:make-output-port)
                           (global.get $string:output-port-write-contract)
                           (local.get $write))
                     (unreachable)))
           (if (ref.eq (call $procedure? (local.get $write))
                       (global.get $true))
               (then (drop (call $check-procedure-arity/who
                                  (global.get $symbol:make-output-port)
                                  (global.get $string:output-port-write-contract)
                                  (local.get $write)
                                  (i32.const 5)))))
           (drop (call $check-procedure-arity/who
                       (global.get $symbol:make-output-port)
                       (global.get $string:port-procedure-arity-0)
                       (local.get $close)
                       (i32.const 0)))
           (if (i32.ge_u (local.get $count) (i32.const 1))
               (then (call $check-output-write-special/who
                           (global.get $symbol:make-output-port)
                           (local.get $write-special))))
           (if (i32.ge_u (local.get $count) (i32.const 2))
               (then (call $check-port-procedure-or-false/who
                           (global.get $symbol:make-output-port)
                           (global.get $string:port-procedure-arity-3-or-false)
                           (local.get $get-write-evt)
                           (i32.const 3))))
           (if (i32.ge_u (local.get $count) (i32.const 3))
               (then (call $check-port-procedure-or-false/who
                           (global.get $symbol:make-output-port)
                           (global.get $string:port-procedure-arity-1-or-false)
                           (local.get $get-write-special)
                           (i32.const 1))))
           (if (i32.ge_u (local.get $count) (i32.const 4))
               (then (call $check-port-procedure-or-false/who
                           (global.get $symbol:make-output-port)
                           (global.get $string:port-procedure-arity-0-or-false)
                           (local.get $get-location)
                           (i32.const 0))))
           (if (i32.ge_u (local.get $count) (i32.const 5))
               (then (drop (call $check-procedure-arity/who
                                  (global.get $symbol:make-output-port)
                                  (global.get $string:port-procedure-arity-0)
                                  (local.get $count-lines!)
                                  (i32.const 0)))))
           (if (i32.ge_u (local.get $count) (i32.const 6))
               (then (call $check-port-init-position/who
                           (global.get $symbol:make-output-port)
                           (local.get $init-position))))
           (if (i32.ge_u (local.get $count) (i32.const 7))
               (then (call $check-port-buffer-mode/who
                           (global.get $symbol:make-output-port)
                           (local.get $buffer-mode))))

           (local.set $bytes (ref.cast (ref $Bytes) (global.get $bytes:empty)))
           (local.set $loc   (call $make-port-initial-location (local.get $init-position)))
           (struct.new $CustomOutputPort
                       (i32.const 0)                  ;; $hash
                       (local.get $name)              ;; $name
                       (i32.const 0)                  ;; $closed
                       (local.get $bytes)             ;; $bytes placeholder
                       (i32.const 0)                  ;; $len placeholder
                       (i32.const 0)                  ;; $idx known byte position
                       (local.get $loc)               ;; $loc
                       (local.get $write)             ;; $write-proc
                       (local.get $close)             ;; $close-proc
                       (local.get $write-special)     ;; $write-special-proc
                       (local.get $get-write-evt)     ;; $get-write-evt-proc
                       (local.get $get-write-special) ;; $get-write-special-proc
                       (local.get $get-location)      ;; $get-location-proc
                       (local.get $count-lines!)      ;; $count-lines-proc
                       (local.get $init-position)     ;; $init-position-arg
                       (local.get $buffer-mode)      ;; $buffer-mode-arg
                       (local.get $evt))))))         ;; $evt

;; port-capability-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate port progress, atomic-write, and special-write capability predicates.
(define port-capability-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-capability-runtime-only-helpers
   '(
     ;; advance-input-progress : input-string-port? -> void
     ;;   Mark pending progress events ready when input has logically advanced.
     (func $advance-input-progress
           (param $port (ref $InputStringPort)) ;; input port
           (struct.set $InputStringPort $progress (local.get $port)
                       (i64.add (struct.get $InputStringPort $progress (local.get $port)) (i64.const 1))))

     ;; port-progress-ready?/i32 : progress-evt? -> i32
     ;;   Poll progress without consuming the event supplied by a custom port.
     (func $port-progress-ready?/i32
           (param $event (ref $PortProgressEvt)) ;; progress event
           (result i32)
           (local $port (ref $InputPort))
           (local $evt (ref eq))
           (local $ready i32)
           (if (struct.get $PortProgressEvt $ready (local.get $event))
               (then (return (i32.const 1))))
           (local.set $port (struct.get $PortProgressEvt $port (local.get $event)))
           (local.set $evt (struct.get $PortProgressEvt $evt (local.get $event)))
           (local.set $ready
                      (if (result i32) (struct.get $InputPort $closed (local.get $port))
                          (then (i32.const 1))
                          (else
                           (if (result i32) (ref.eq (local.get $evt) (global.get $false))
                               (then (i64.ne (struct.get $InputStringPort $progress
                                                        (ref.cast (ref $InputStringPort) (local.get $port)))
                                             (struct.get $PortProgressEvt $progress (local.get $event))))
                               (else (i32.eqz (ref.is_null (call $sync-one (local.get $evt) (i32.const 0)))))))))
           (struct.set $PortProgressEvt $ready (local.get $event) (local.get $ready))
           (local.get $ready))

     ;; progress-evt? : any/c [any/c] -> boolean?
     ;;   Test event provenance against the optional original input-port argument.
     (func $progress-evt? (type $Prim12)
           (param $v  (ref eq)) ;; any/c
           (param $in (ref eq)) ;; optional owner, default = omitted
           (result    (ref eq))
           (if (ref.test (ref $PortProgressEvt) (local.get $v))
               (then
                (if (i32.or (ref.eq (local.get $in) (global.get $missing))
                            (ref.eq (local.get $in)
                                    (struct.get $PortProgressEvt $owner
                                                (ref.cast (ref $PortProgressEvt) (local.get $v)))))
                    (then (return (global.get $true))))))
           (global.get $false))

     ;; port-provides-progress-evts? : input-port? -> boolean?
     ;;   Recognize built-in inputs and custom inputs with a progress callback.
     (func $port-provides-progress-evts? (type $Prim1)
           (param $in (ref eq)) ;; input-port?
           (result    (ref eq))

           (local.set $in (call $resolve-input-port/who (global.get $symbol:port-provides-progress-evts?)
                                (local.get $in)))
           (if (ref.test (ref $CustomInputPort) (local.get $in))
               (then
                (if (ref.eq (struct.get $CustomInputPort $get-progress-evt
                                        (ref.cast (ref $CustomInputPort) (local.get $in)))
                            (global.get $false))
                    (then (return (global.get $false))))))
           (global.get $true))

     ;; port-progress-evt : [input-port?] -> progress-evt?
     ;;   Capture the built-in read count or the custom port's progress event.
     (func $port-progress-evt (type $Prim01)
           (param $in (ref eq)) ;; optional input-port?, default = (current-input-port)
           (result    (ref eq))
           (local $port (ref $InputPort))
           (local $evt (ref eq))
           (local $get (ref eq))
           (local $proc (ref $Procedure))
           (local $progress i64)

           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port (global.get $missing)))))
           (local.set $port (call $resolve-input-port/who (global.get $symbol:port-progress-evt) (local.get $in)))
           (local.set $evt (global.get $false))
           (if (ref.test (ref $InputStringPort) (local.get $port))
               (then (local.set $progress
                                (struct.get $InputStringPort $progress
                                            (ref.cast (ref $InputStringPort) (local.get $port)))))
               (else
                (local.set $get (struct.get $CustomInputPort $get-progress-evt
                                            (ref.cast (ref $CustomInputPort) (local.get $port))))
                (if (ref.eq (local.get $get) (global.get $false))
                    (then (call $raise-argument-error1 (global.get $symbol:port-progress-evt)
                                (global.get $string:progress-input-port?) (local.get $in))
                          (unreachable)))
                (local.set $proc (ref.cast (ref $Procedure) (local.get $get)))
                (local.set $evt
                           (call $expect-one-value
                                 (call_ref $ProcedureInvoker (local.get $proc) (array.new_fixed $Args 0)
                                           (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $proc))))))
                (if (ref.eq (call $evt? (local.get $evt)) (global.get $false))
                    (then (call $raise-result-error (global.get $symbol:port-progress-evt)
                                (global.get $string:evt?) (local.get $evt))
                          (unreachable)))))
           (struct.new $PortProgressEvt (i32.const 0) (local.get $in) (local.get $port)
                       (local.get $progress) (local.get $evt) (i32.const 0)))

     ;; port-commit-peeked : exact-nonnegative-integer? progress-evt? evt? [input-port?] -> boolean?
     ;;   Consume available input once the done event is selected, or call the custom committer.
     (func $port-commit-peeked (type $Prim34)
           (param $amount (ref eq)) ;; requested byte count
           (param $progress (ref eq)) ;; progress event for in
           (param $done (ref eq)) ;; event to select before committing
           (param $in (ref eq)) ;; optional input-port?, default = (current-input-port)
           (result    (ref eq))
           (local $count i32)
           (local $available i32)
           (local $event (ref $PortProgressEvt))
           (local $port (ref $InputPort))
           (local $proc (ref $Procedure))

           (local.set $count (call $exact-nonnegative-integer->i32/saturating (local.get $amount)))
           (if (i32.lt_s (local.get $count) (i32.const 0))
               (then (call $raise-port-bytes-index-expected
                           (global.get $symbol:port-commit-peeked) (local.get $amount))))
           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port (global.get $missing)))))
           (local.set $port (call $resolve-input-port/who (global.get $symbol:port-commit-peeked) (local.get $in)))
           (if (ref.eq (call $progress-evt? (local.get $progress) (local.get $in)) (global.get $false))
               (then (call $raise-argument-error1 (global.get $symbol:port-commit-peeked)
                           (global.get $string:port-progress-evt?) (local.get $progress))
                     (unreachable)))
           (if (i32.eqz
                (i32.or (i32.or (ref.test (ref $AlwaysEvt) (local.get $done))
                                (ref.test (ref $NeverEvt) (local.get $done)))
                        (i32.or (i32.or (ref.test (ref $Semaphore) (local.get $done))
                                        (ref.test (ref $SemaphorePeekEvt) (local.get $done)))
                                (i32.or (ref.test (ref $Channel) (local.get $done))
                                        (ref.test (ref $ChannelPutEvt) (local.get $done))))))
               (then (call $raise-argument-error1 (global.get $symbol:port-commit-peeked)
                           (global.get $string:commit-evt?) (local.get $done))
                     (unreachable)))
           (local.set $event (ref.cast (ref $PortProgressEvt) (local.get $progress)))
           (if (call $port-progress-ready?/i32 (local.get $event))
               (then (return (global.get $false))))
           (if (ref.test (ref $CustomInputPort) (local.get $port))
               (then
                (local.set $proc
                           (ref.cast (ref $Procedure)
                                     (struct.get $CustomInputPort $commit-proc
                                                 (ref.cast (ref $CustomInputPort) (local.get $port)))))
                (if (ref.eq (call $expect-one-value
                                  (call_ref $ProcedureInvoker
                                            (local.get $proc)
                                            (array.new_fixed $Args 3 (local.get $amount)
                                                             (struct.get $PortProgressEvt $evt (local.get $event))
                                                             (local.get $done))
                                            (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $proc)))))
                            (global.get $false))
                    (then (return (global.get $false))))
                (return (global.get $true))))
           (if (ref.is_null (call $sync-one (local.get $done) (i32.const 1)))
               (then (return (global.get $false))))
           (local.set $available (i32.sub (struct.get $InputPort $len (local.get $port))
                                          (struct.get $InputPort $idx (local.get $port))))
           (if (i32.gt_u (local.get $count) (local.get $available))
               (then (local.set $count (local.get $available))))
           (if (i32.eqz (local.get $count))
               (then (call $advance-input-progress (ref.cast (ref $InputStringPort) (local.get $port)))))
           (block $committed
                  (loop $read
                        (br_if $committed (i32.eqz (local.get $count)))
                        (drop (call $read-byte (local.get $port)))
                        (local.set $count (i32.sub (local.get $count) (i32.const 1)))
                        (br $read)))
           (global.get $true))

     ;; port-writes-atomic? : output-port? -> boolean?
     ;;   Recognize built-in outputs and custom outputs with a write-event callback.
     (func $port-writes-atomic? (type $Prim1)
           (param $out (ref eq)) ;; output-port?
           (result     (ref eq))

           (local.set $out (call $resolve-output-port/who (global.get $symbol:port-writes-atomic?)
                                 (local.get $out)))
           (if (ref.test (ref $CustomOutputPort) (local.get $out))
               (then
                (if (ref.eq (struct.get $CustomOutputPort $get-write-evt-proc
                                        (ref.cast (ref $CustomOutputPort) (local.get $out)))
                            (global.get $false))
                    (then (return (global.get $false))))))
           (global.get $true))

     ;; port-writes-special? : output-port? -> boolean?
     ;;   Racket's ordinary output ports reject special values. WebRacket
     ;;   does not yet model custom output ports with write-special hooks.
     (func $port-writes-special? (type $Prim1)
           (param $out (ref eq)) ;; output-port?
           (result     (ref eq))

           (if (i32.eqz (call $output-port-like?/i32 (local.get $out)))
               (then (call $raise-argument-error1
                           (global.get $symbol:port-writes-special?)
                           (global.get $string:output-port?)
                           (local.get $out))
                     (unreachable)))
           (global.get $false)))))

;; port-custom-input-byte-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate custom input port byte read and peek helpers.
(define port-custom-input-byte-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-custom-input-byte-runtime-only-helpers
   '(
     ;; read-byte/custom-source : custom-input-port? -> (or/c byte? eof-object? #f)
     ;;   Read a byte from the delegate or the callback's scratch buffer.
     (func $read-byte/custom-source
           (param $port (ref $CustomInputPort))
           (result      (ref eq))

           (local $delegate  (ref eq))
           (local $buffer    (ref $Bytes))
           (local $arr       (ref $I8Array))
           (local $buf-len   i32)
           (local $idx       i32)
           (local $len       i32)
           (local $proc      (ref $Procedure))
           (local $inv       (ref $ProcedureInvoker))
           (local $args      (ref $Args))
           (local $result    (ref eq))
           (local $count-raw i32)
           (local $count     i32)
           (local $byte      i32)

           (if (struct.get $CustomInputPort $closed (local.get $port))
               (then (call $raise-input-port-closed
                           (global.get $string:read-byte:input-port-closed))
                     (unreachable)))
           (local.set $delegate (struct.get $CustomInputPort $read-proc (local.get $port)))
           ;; Delegate to another input port when provided.
           (if (call $input-port-like?/i32 (local.get $delegate))
               (then (return (call $read-byte (local.get $delegate)))))

           ;; Procedure-based handler: maintain scratch buffer and cached bytes.
           ;;   - the delegate is passed a mutable byte string to return the read bytes
           (local.set $buffer  (struct.get $CustomInputPort $bytes (local.get $port)))
           (local.set $arr     (struct.get $Bytes $bs              (local.get $buffer)))
           (local.set $buf-len (call $i8array-length               (local.get $arr)))
           (local.set $idx     (struct.get $CustomInputPort $idx   (local.get $port)))
           (local.set $len     (struct.get $CustomInputPort $len   (local.get $port)))

           (if (i32.ge_u (local.get $idx) (local.get $len))
               (then
                ;; Ensure scratch buffer has capacity.
                (if (i32.eqz (local.get $buf-len))
                    (then (local.set $buffer
                                     (ref.cast (ref $Bytes)
                                               (call $make-bytes
                                                     ;; Progress-aware callbacks must advance
                                                     ;; by exactly the byte read by the caller.
                                                     (if (result (ref eq))
                                                         (ref.eq (struct.get $CustomInputPort $get-progress-evt
                                                                             (local.get $port))
                                                                 (global.get $false))
                                                         (then (ref.i31 (i32.const 8192)))
                                                         (else (ref.i31 (i32.const 2))))
                                                     (global.get $missing))))
                          (struct.set $CustomInputPort $bytes (local.get $port) (local.get $buffer))
                          (local.set $arr    (struct.get $Bytes $bs (local.get $buffer)))
                          (local.set $buf-len (call $i8array-length (local.get $arr)))))

                ;; Require a procedure to produce fresh bytes.
                (if (i32.eqz (ref.test (ref $Procedure) (local.get $delegate)))
                    (then (return (global.get $false))))

                (local.set $proc (ref.cast (ref $Procedure) (local.get $delegate)))
                (local.set $inv  (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $proc))))
                (local.set $args (array.new_fixed $Args 1 (local.get $buffer)))
                (local.set $result
                           (call_ref $ProcedureInvoker
                                     (local.get $proc)
                                     (local.get $args)
                                     (local.get $inv)))

                ;; Interpret procedure result.
                (if (ref.eq (local.get $result) (global.get $eof))
                    (then (struct.set $CustomInputPort $len (local.get $port) (i32.const 0))
                          (struct.set $CustomInputPort $idx (local.get $port) (i32.const 0))
                          (return (global.get $eof))))

                (if (i32.eqz (ref.test (ref i31) (local.get $result)))
                    (then (struct.set $CustomInputPort $len (local.get $port) (i32.const 0))
                          (struct.set $CustomInputPort $idx (local.get $port) (i32.const 0))
                          (return (global.get $false))))

                (local.set $count-raw (i31.get_s (ref.cast (ref i31) (local.get $result))))
                (if (i32.and (local.get $count-raw) (i32.const 1))
                    (then (struct.set $CustomInputPort $len (local.get $port) (i32.const 0))
                          (struct.set $CustomInputPort $idx (local.get $port) (i32.const 0))
                          (return (global.get $false))))

                (local.set $count (i32.shr_s (local.get $count-raw) (i32.const 1)))
                (if (i32.lt_s (local.get $count) (i32.const 0))
                    (then (struct.set $CustomInputPort $len (local.get $port) (i32.const 0))
                          (struct.set $CustomInputPort $idx (local.get $port) (i32.const 0))
                          (return (global.get $false))))
                (if (i32.gt_u (local.get $count) (local.get $buf-len))
                    (then (struct.set $CustomInputPort $len (local.get $port) (i32.const 0))
                          (struct.set $CustomInputPort $idx (local.get $port) (i32.const 0))
                          (return (global.get $false))))
                (struct.set $CustomInputPort $len (local.get $port) (local.get $count))
                (struct.set $CustomInputPort $idx (local.get $port) (i32.const 0))
                (local.set $idx (i32.const 0))
                (local.set $len (local.get $count))
                (if (i32.eqz (local.get $count))
                    (then (return (global.get $false))))))

           ;; Deliver next buffered byte.
           (if (i32.ge_u (local.get $idx) (local.get $len))
               (then (return (global.get $false))))

           (local.set $buffer (struct.get $CustomInputPort $bytes (local.get $port)))
           (local.set $arr    (struct.get $Bytes $bs              (local.get $buffer)))
           (local.set $byte   (array.get_u $I8Array (local.get $arr) (local.get $idx)))
           (struct.set $CustomInputPort $idx
                       (local.get $port)
                       (i32.add (local.get $idx) (i32.const 1)))

           (ref.i31 (i32.shl (local.get $byte) (i32.const 1))))

     ;; read-byte/custom : custom-input-port? -> (or/c byte? eof-object? #f)
     ;;   Consume automatic lookahead before reading from the underlying source.
     (func $read-byte/custom
           (param $port (ref $CustomInputPort)) ;; input port
           (result      (ref eq))
           (local $buffer (ref null $GrowableBytes))
           (local $start i32)
           (local $end i32)
           (local $byte i32)

           (local.set $buffer (struct.get $CustomInputPort $lookahead (local.get $port)))
           (if (ref.is_null (local.get $buffer))
               (then (return_call $read-byte/custom-source (local.get $port))))
           (call $check-input-port-open (local.get $port) (global.get $symbol:read-byte))
           (local.set $start (struct.get $CustomInputPort $lookahead-start (local.get $port)))
           (local.set $end (struct.get $GrowableBytes $i (local.get $buffer)))
           (if (i32.lt_u (local.get $start) (local.get $end))
               (then
                (local.set $byte (array.get_u $I8Array
                                             (struct.get $GrowableBytes $arr (local.get $buffer))
                                             (local.get $start)))
                (local.set $start (i32.add (local.get $start) (i32.const 1)))
                (if (i32.eq (local.get $start) (local.get $end))
                    (then (struct.set $GrowableBytes $i (local.get $buffer) (i32.const 0))
                          (local.set $start (i32.const 0))))
                (struct.set $CustomInputPort $lookahead-start (local.get $port) (local.get $start))
                (return (ref.i31 (i32.shl (local.get $byte) (i32.const 1))))))
           (if (struct.get $CustomInputPort $lookahead-eof? (local.get $port))
               (then (struct.set $CustomInputPort $lookahead-eof? (local.get $port) (i32.const 0))
                     (return (global.get $eof))))
           (return_call $read-byte/custom-source (local.get $port)))

     ;; peek-byte/automatic : custom-input-port? i32 -> (or/c byte? eof-object? #f)
     ;;   Extend a private lookahead buffer without advancing the logical read position.
     (func $peek-byte/automatic
           (param $port (ref $CustomInputPort)) ;; input port
           (param $skip i32)                    ;; byte offset
           (result      (ref eq))
           (local $buffer (ref null $GrowableBytes))
           (local $array  (ref $I8Array))
           (local $start i32)
           (local $end i32)
           (local $cap i32)
           (local $available i32)
           (local $next (ref eq))

           (local.set $buffer (struct.get $CustomInputPort $lookahead (local.get $port)))
           (if (ref.is_null (local.get $buffer))
               (then (local.set $buffer (call $make-growable-bytes (i32.const 32)))
                     (struct.set $CustomInputPort $lookahead (local.get $port) (local.get $buffer))))
           (local.set $start (struct.get $CustomInputPort $lookahead-start (local.get $port)))
           (local.set $end (struct.get $GrowableBytes $i (local.get $buffer)))
           (local.set $available (i32.sub (local.get $end) (local.get $start)))
           (block $filled
                  (loop $fill
                        (br_if $filled (i32.lt_u (local.get $skip) (local.get $available)))
                        (if (struct.get $CustomInputPort $lookahead-eof? (local.get $port))
                            (then (return (global.get $eof))))
                        (local.set $next (call $read-byte/custom-source (local.get $port)))
                        (if (ref.eq (local.get $next) (global.get $eof))
                            (then (struct.set $CustomInputPort $lookahead-eof? (local.get $port) (i32.const 1))
                                  (return (global.get $eof))))
                        (if (ref.eq (local.get $next) (global.get $false))
                            (then (return (global.get $false))))
                        ;; Reclaim consumed space once it occupies at least half the array.
                        (local.set $cap (struct.get $GrowableBytes $cap (local.get $buffer)))
                        (if (i32.and (i32.eq (local.get $end) (local.get $cap))
                                     (i32.ge_u (local.get $start) (i32.shr_u (local.get $cap) (i32.const 1))))
                            (then (local.set $array (struct.get $GrowableBytes $arr (local.get $buffer)))
                                  (array.copy $I8Array $I8Array
                                              (local.get $array) (i32.const 0)
                                              (local.get $array) (local.get $start)
                                              (local.get $available))
                                  (struct.set $GrowableBytes $i (local.get $buffer) (local.get $available))
                                  (local.set $start (i32.const 0))
                                  (struct.set $CustomInputPort $lookahead-start (local.get $port) (i32.const 0))))
                        (call $growable-bytes-add!
                              (ref.as_non_null (local.get $buffer))
                              (i32.shr_u (i31.get_u (ref.cast (ref i31) (local.get $next))) (i32.const 1)))
                        (local.set $end (struct.get $GrowableBytes $i (local.get $buffer)))
                        (local.set $available (i32.add (local.get $available) (i32.const 1)))
                        (br $fill)))
           (ref.i31
            (i32.shl (array.get_u $I8Array
                                  (struct.get $GrowableBytes $arr (local.get $buffer))
                                  (i32.add (local.get $start) (local.get $skip)))
                     (i32.const 1))))

     ;; peek-byte/custom : custom-input-port? i32 -> (or/c byte? eof-object? #f)
     ;;   Peek through a delegate, an explicit callback, or automatic lookahead.
     (func $peek-byte/custom
           (param $port (ref $CustomInputPort)) ;; input port
           (param $skip i32)                    ;; byte offset
           (result      (ref eq))
           (local $delegate (ref eq))
           (local $buffer (ref $Bytes))
           (local $idx i32)
           (local $buffered i32)
           (local $proc (ref $Procedure))
           (local $result (ref eq))

           (local.set $delegate (struct.get $CustomInputPort $peek-proc (local.get $port)))
           (if (ref.eq (local.get $delegate) (global.get $false))
               (then (return_call $peek-byte/automatic (local.get $port) (local.get $skip))))
           (if (call $input-port-like?/i32 (local.get $delegate))
               (then (return_call $peek-byte
                                  (local.get $delegate)
                                  (call $integer-from-i64 (i64.extend_i32_u (local.get $skip))))))

           ;; Read-in can already have supplied bytes ahead of the logical position.
           (local.set $idx (struct.get $CustomInputPort $idx (local.get $port)))
           (local.set $buffered (i32.sub (struct.get $CustomInputPort $len (local.get $port))
                                         (local.get $idx)))
           (if (i32.lt_u (local.get $skip) (local.get $buffered))
               (then (return
                      (ref.i31
                       (i32.shl
                        (array.get_u $I8Array
                                     (struct.get $Bytes $bs
                                                 (struct.get $CustomInputPort $bytes (local.get $port)))
                                     (i32.add (local.get $idx) (local.get $skip)))
                        (i32.const 1))))))
           (local.set $buffer
                      (struct.new $Bytes (i32.const 0) (i32.const 0)
                                  (array.new_fixed $I8Array 1 (i32.const 0))))
           (local.set $proc (ref.cast (ref $Procedure) (local.get $delegate)))
           (local.set $result
                      (call $expect-one-value
                            (call_ref $ProcedureInvoker
                                      (local.get $proc)
                                      (array.new_fixed $Args 3
                                                       (local.get $buffer)
                                                       (call $integer-from-i64
                                                             (i64.extend_i32_u
                                                              (i32.sub (local.get $skip) (local.get $buffered))))
                                                       (global.get $false))
                                      (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $proc))))))
           (if (ref.eq (local.get $result) (ref.i31 (i32.const 2)))
               (then (return (ref.i31
                              (i32.shl (array.get_u $I8Array
                                                     (struct.get $Bytes $bs (local.get $buffer))
                                                     (i32.const 0))
                                       (i32.const 1))))))
           (if (ref.eq (local.get $result) (global.get $eof))
               (then (return (global.get $eof))))
           (global.get $false)))))

;; ascii-character-input : boolean? -> (listof datum?)
;;   Emit an inline character read or peek on an explicit, open string port.
;;   Branch to the general operation before changing any state on a miss.
(define (ascii-character-input peek?)
  (define peek-guard
    '((br_if $slow (i32.eqz (i32.or (ref.eq (local.get $skip) (global.get $missing))
                                    (ref.eq (local.get $skip) (ref.i31 (i32.const 0))))))))
  (define peek-byte
    '((br_if $slow (i32.ge_u (local.get $ascii) (i32.const 128)))))
  (define consume-byte
    ;; Bytes 32..127 each advance position and column by one. Leave tabs,
    ;; line breaks, pending CR and partial UTF-8 sequences to read-byte.
    '((br_if $slow (i32.ge_u (i32.sub (local.get $ascii) (i32.const 32)) (i32.const 96)))
      (br_if $slow (struct.get $InputStringPort $utf8-len (local.get $sp)))
      (local.set $location (struct.get $InputStringPort $loc (local.get $sp)))
      (struct.set $Location $pos (local.get $location)
                  (call $integer-add/2 (struct.get $Location $pos (local.get $location))
                        (ref.i31 (i32.const 2))))
      (struct.set $Location $col (local.get $location)
                  (call $integer-add/2 (struct.get $Location $col (local.get $location))
                        (ref.i31 (i32.const 2))))
      (struct.set $InputStringPort $idx (local.get $sp) (i32.add (local.get $idx) (i32.const 1)))
      (call $advance-input-progress (local.get $sp))))
  `((local $sp (ref $InputStringPort))
    (local $idx i32)
    (local $ascii i32)
    ,@(if peek? '() '((local $location (ref $Location))))
    (block $slow
      ,@(if peek? peek-guard '())
      (br_if $slow (i32.eqz (ref.test (ref $InputStringPort) (local.get $in))))
      (local.set $sp (ref.cast (ref $InputStringPort) (local.get $in)))
      (br_if $slow (struct.get $InputStringPort $closed (local.get $sp)))
      (local.set $idx (struct.get $InputStringPort $idx (local.get $sp)))
      (br_if $slow (i32.ge_u (local.get $idx) (struct.get $InputStringPort $len (local.get $sp))))
      (local.set $ascii
                 (array.get_u $I8Array
                              (struct.get $Bytes $bs (struct.get $InputStringPort $bytes (local.get $sp)))
                              (local.get $idx)))
      ,@(if peek? peek-byte consume-byte)
      (return (ref.i31 (i32.or (i32.shl (local.get $ascii) (i32.const ,char-shift))
                              (i32.const ,char-tag)))))))

;; port-byte-char-input-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate primitive byte and character input helpers.
(define port-byte-char-input-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-byte-char-input-runtime-only-helpers
   (list
    `(func $read-byte (type $Prim01)
           (param $in (ref eq)) ;; optional input-port?, default = (current-input-port)
           (result    (ref eq))
           (local $width i32)
           (local $left i32)
           (local $accum i32)

           (local $sp        (ref null $InputStringPort))
           (local $bs        (ref eq))
           (local $arr       (ref $I8Array))
           (local $idx       i32)
           (local $limit     i32)
           (local $byte      i32)




           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           ;; Ensure the input is an input port.
           (local.set $in (call $resolve-input-port/who (global.get $symbol:read-byte) (local.get $in)))
           ;; Dispatch supported input-port implementations.
           (if (ref.test (ref $InputStringPort) (local.get $in))
               (then (local.set $sp (ref.cast (ref $InputStringPort) (local.get $in))))
               (else
                (if (ref.test (ref $CustomInputPort) (local.get $in))
                    (then (return (call $read-byte/custom
                                         (ref.cast (ref $CustomInputPort) (local.get $in)))))
                    (else (return (global.get $false))))))
           (if (struct.get $InputStringPort $closed (local.get $sp))
               (then (call $raise-input-port-closed
                           (global.get $string:read-byte:input-port-closed))
                     (unreachable)))

           (local.set $idx   (struct.get $InputStringPort $idx (local.get $sp)))
           (local.set $limit (struct.get $InputStringPort $len (local.get $sp)))
           ;; Return the EOF object when no more bytes remain.
           (if (i32.ge_u (local.get $idx) (local.get $limit))
               (then (return (ref.i31 (i32.const ,eof-value)))))

           (local.set $bs  (struct.get $InputStringPort $bytes (local.get $sp)))
           (local.set $arr (struct.get $Bytes $bs (ref.cast (ref $Bytes) (local.get $bs))))
           (local.set $byte (array.get_u $I8Array (local.get $arr) (local.get $idx)))

           (struct.set $InputStringPort $idx (local.get $sp)
                       (i32.add (local.get $idx) (i32.const 1)))
           (call $advance-input-progress (ref.as_non_null (local.get $sp)))
           (call $advance-port-location
                 (struct.get $InputStringPort $loc (local.get $sp))
                 (local.get $byte)
                 (struct.get $InputStringPort $utf8-len (local.get $sp))
                 (struct.get $InputStringPort $utf8-left (local.get $sp))
                 (struct.get $InputStringPort $utf8-accum (local.get $sp)))
           (local.set $accum)
           (local.set $left)
           (local.set $width)
           (struct.set $InputStringPort $utf8-len (local.get $sp) (local.get $width))
           (struct.set $InputStringPort $utf8-left (local.get $sp) (local.get $left))
           (struct.set $InputStringPort $utf8-accum (local.get $sp) (local.get $accum))
           ;; Return the read byte as a fixnum.
           (ref.i31 (i32.shl (local.get $byte) (i32.const 1))))

    ;; webify-try-short-decimal : input-port? -> (or/c flonum? #f)
    ;;   Probe a bounded ASCII token without moving the port on a miss.
    ;;   The reader provider checks the readtable and numeric mode first.
    ;;   Keep the grammar in sync with expander/read/webracket-fast.rkt.
    '(func $webify-try-short-decimal (type $Prim1)
           (param $in (ref eq)) ;; input port
           (result (ref eq))
           (local $port (ref $InputStringPort))
           (local $bytes (ref $I8Array))
           (local $start i32)
           (local $pos i32)
           (local $end i32)
           (local $ch i32)
           (local $negative i32)
           (local $width i32)
           (local $digit i32)
           (local $number i32)
           (local $scale i32)
           (local $value f64)
           (block $miss
             (br_if $miss (i32.eqz (ref.test (ref $InputStringPort) (local.get $in))))
             (local.set $port (ref.cast (ref $InputStringPort) (local.get $in)))
             (br_if $miss (struct.get $InputStringPort $closed (local.get $port)))
             (br_if $miss (struct.get $InputStringPort $utf8-len (local.get $port)))
             (br_if $miss (i32.eqz (ref.eq (struct.get $InputStringPort $read-handler (local.get $port))
                                          (global.get $false))))
             (local.set $bytes (struct.get $Bytes $bs (struct.get $InputStringPort $bytes (local.get $port))))
             (local.set $end (struct.get $InputStringPort $len (local.get $port)))
             (local.set $start (struct.get $InputStringPort $idx (local.get $port)))
             (local.set $pos (local.get $start))
             ;; Bound speculative whitespace work, including at EOF.
             (loop $spaces
               (br_if $miss (i32.ge_u (local.get $pos) (local.get $end)))
               (br_if $miss (i32.ge_u (i32.sub (local.get $pos) (local.get $start)) (i32.const 32)))
               (local.set $ch (array.get_u $I8Array (local.get $bytes) (local.get $pos)))
               (if (i32.or (i32.eq (local.get $ch) (i32.const 32))
                           (i32.le_u (i32.sub (local.get $ch) (i32.const 9)) (i32.const 4)))
                   (then (local.set $pos (i32.add (local.get $pos) (i32.const 1)))
                         (br $spaces))))
             (local.set $negative (i32.eq (local.get $ch) (i32.const 45)))
             (if (i32.or (local.get $negative) (i32.eq (local.get $ch) (i32.const 43)))
                 (then (local.set $pos (i32.add (local.get $pos) (i32.const 1)))))
             ;; Scale is zero before the point and one until the first fraction digit.
             (block $done
               (loop $digits
                 (br_if $done (i32.ge_u (local.get $pos) (local.get $end)))
                 (local.set $ch (array.get_u $I8Array (local.get $bytes) (local.get $pos)))
                 (br_if $done (i32.or (i32.eq (local.get $ch) (i32.const 32))
                                      (i32.le_u (i32.sub (local.get $ch) (i32.const 9)) (i32.const 4))))
                 (br_if $miss (i32.ge_u (local.get $width) (i32.const 8)))
                 (local.set $digit (i32.sub (local.get $ch) (i32.const 48)))
                 (if (i32.lt_u (local.get $digit) (i32.const 10))
                     (then (local.set $number (i32.add (i32.mul (local.get $number) (i32.const 10))
                                                       (local.get $digit)))
                           (local.set $scale (i32.mul (local.get $scale) (i32.const 10))))
                     (else (br_if $miss (i32.ne (local.get $ch) (i32.const 46)))
                           (br_if $miss (i32.or (local.get $scale) (i32.eqz (local.get $width))))
                           (local.set $scale (i32.const 1))))
                 (local.set $width (i32.add (local.get $width) (i32.const 1)))
                 (local.set $pos (i32.add (local.get $pos) (i32.const 1)))
                 (br $digits)))
             (br_if $miss (i32.le_u (local.get $scale) (i32.const 1)))
             ;; At most seven digits. Both operands convert exactly. Negate after
             ;; division to preserve -0.0 even for a zero significand.
             (local.set $value (f64.div (f64.convert_i32_u (local.get $number))
                                        (f64.convert_i32_u (local.get $scale))))
             (if (local.get $negative) (then (local.set $value (f64.neg (local.get $value)))))
             ;; Commit through the existing location, CRLF and progress machinery.
             ;; Leave the delimiter untouched for the next operation.
             (loop $commit
               (drop (call $read-char (local.get $in)))
               (local.set $start (i32.add (local.get $start) (i32.const 1)))
               (br_if $commit (i32.lt_u (local.get $start) (local.get $pos))))
             (return (struct.new $Flonum (i32.const 0) (local.get $value))))
           (global.get $false))

    `(func $read-char (type $Prim01)
           (param $in (ref eq)) ;; optional input-port?, default = (current-input-port)
           (result    (ref eq))

           (local $first        (ref eq))
           (local $next         (ref eq))
           (local $byte         i32)
           (local $need         i32)
           (local $initial-need i32)
           (local $acc          i32)
           (local $cp           i32)
           (local $cont         i32)

           ,@(ascii-character-input #f)

           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           ;; Ensure the input is an input port.
           (local.set $in (call $resolve-input-port/who (global.get $symbol:read-char) (local.get $in)))

           (local.set $first (call $read-byte (local.get $in)))
           (if (ref.eq (local.get $first) (global.get $eof))
               (then (return (global.get $eof))))

           (if (i32.eqz (ref.test (ref i31) (local.get $first)))
               (then (return (global.get $false))))

           (local.set $byte
                      (i32.shr_u (i31.get_u (ref.cast (ref i31) (local.get $first)))
                                 (i32.const 1)))

           ;; ASCII fast path.
           (if (i32.lt_u (local.get $byte) (i32.const 128))
               (then (return (ref.i31 (i32.or (i32.shl (local.get $byte) (i32.const ,char-shift))
                                             (i32.const ,char-tag))))))

           ;; Determine continuation byte count and initial accumulator bits.
           (call $bytes->string/utf-8:determine-utf-8-sequence (local.get $byte))
           (local.set $acc)
           (local.set $need)
           (local.set $initial-need (local.get $need))

           ;; Reject invalid lead bytes.
           (if (i32.lt_s (local.get $need) (i32.const 0))
               (then (return (global.get $false))))

           (local.set $cp (local.get $acc))

           ;; Consume required continuation bytes.
           (block $done
                  (loop $loop
                        (br_if $done (i32.eqz (local.get $need)))
                        (local.set $next (call $read-byte (local.get $in)))
                        (if (ref.eq (local.get $next) (global.get $eof))
                            (then (return (global.get $eof))))
                        (if (i32.eqz (ref.test (ref i31) (local.get $next)))
                            (then (return (global.get $false))))
                        (local.set $cont
                                   (i32.shr_u (i31.get_u (ref.cast (ref i31) (local.get $next)))
                                              (i32.const 1)))
                        ;; Continuation bytes must have the form #b10xxxxxx.
                        (if (i32.or (i32.lt_u (local.get $cont) (i32.const 128))
                                    (i32.ge_u (local.get $cont) (i32.const 192)))
                            (then (return (global.get $false))))
                        (local.set $cp
                                   (i32.or (i32.shl (local.get $cp) (i32.const 6))
                                           (i32.and (local.get $cont) (i32.const 63))))
                        (local.set $need (i32.sub (local.get $need) (i32.const 1)))
                        (br $loop)))

           ;; Validate resulting code point: reject surrogates, overlong encodings, and out-of-range values.
           (if (i32.gt_u (local.get $cp) (i32.const #x10FFFF))
               (then (return (global.get $false))))
           (if (i32.and (i32.ge_u (local.get $cp) (i32.const #xD800))
                        (i32.le_u (local.get $cp) (i32.const #xDFFF)))
               (then (return (global.get $false))))
           (if (i32.eq (local.get $initial-need) (i32.const 1))
               (then (if (i32.lt_u (local.get $cp) (i32.const #x80))
                         (then (return (global.get $false))))))
           (if (i32.eq (local.get $initial-need) (i32.const 2))
               (then (if (i32.lt_u (local.get $cp) (i32.const #x800))
                         (then (return (global.get $false))))))
           (if (i32.eq (local.get $initial-need) (i32.const 3))
               (then (if (i32.lt_u (local.get $cp) (i32.const #x10000))
                         (then (return (global.get $false))))))

           ;; Construct and return the character immediate.
           (ref.i31 (i32.or (i32.shl (local.get $cp) (i32.const ,char-shift))
                            (i32.const ,char-tag)))))))

;; port-read-special-wrapper-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate read-byte-or-special and read-char-or-special wrappers.
(define port-read-special-wrapper-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-read-special-wrapper-runtime-only-helpers
   '(
     (func $check-read-special-wrap/who
           (param $who          (ref eq))
           (param $special-wrap (ref eq))

           (if (ref.eq (local.get $special-wrap) (global.get $missing))
               (then)
               (else
                (if (ref.eq (local.get $special-wrap) (global.get $false))
                    (then)
                    (else
                     (drop (call $check-procedure-arity/who
                                 (local.get $who)
                                 (global.get $string:read-special-wrap-contract)
                                 (local.get $special-wrap)
                                 (i32.const 1))))))))

     ;; read-byte-or-special : [input-port?] [special-wrap/c] [any/c] -> (or/c byte? eof-object? any/c)
     ;;   Bootstrap implementation: WebRacket ports do not yet produce special values.
     (func $read-byte-or-special (type $Prim03)
           (param $in           (ref eq)) ;; optional input-port?, default = (current-input-port)
           (param $special-wrap (ref eq)) ;; optional procedure-or-false?, validated but ignored until special values exist
           (param $source-name  (ref eq)) ;; optional any/c, passed to special producers in full Racket
           (result              (ref eq))

           (if (i32.and (i32.eqz (ref.eq (local.get $in) (global.get $missing)))
                        (i32.eqz (call $input-port-like?/i32 (local.get $in))))
               (then (call $raise-argument-error1
                           (global.get $symbol:read-byte-or-special)
                           (global.get $string:input-port?)
                           (local.get $in))
                     (unreachable)))
           (call $check-read-special-wrap/who
                 (global.get $symbol:read-byte-or-special)
                 (local.get $special-wrap))
           (call $read-byte (local.get $in)))

     ;; read-char-or-special : [input-port?] [special-wrap/c] [any/c] -> (or/c char? eof-object? any/c)
     ;;   Bootstrap implementation: WebRacket ports do not yet produce special values.
     (func $read-char-or-special (type $Prim03)
           (param $in           (ref eq)) ;; optional input-port?, default = (current-input-port)
           (param $special-wrap (ref eq)) ;; optional procedure-or-false?, validated but ignored until special values exist
           (param $source-name  (ref eq)) ;; optional any/c, passed to special producers in full Racket
           (result              (ref eq))

           ;; String ports cannot produce specials. A closure's immutable arity
           ;; field can prove the unary contract without resolving a delegate.
           ;; Other procedure representations still need the general check.
           (if (i32.and (ref.test (ref $InputStringPort) (local.get $in))
                        (ref.test (ref $Closure) (local.get $special-wrap)))
               (then
                (if (ref.eq (struct.get $ProcedureInfo $arity
                                        (struct.get $Procedure $info
                                                    (ref.cast (ref $Closure) (local.get $special-wrap))))
                            (ref.i31 (i32.const 2))) ;; tagged arity 1
                    (then (return_call $read-char (local.get $in))))))

           (if (i32.and (i32.eqz (ref.eq (local.get $in) (global.get $missing)))
                        (i32.eqz (call $input-port-like?/i32 (local.get $in))))
               (then (call $raise-argument-error1
                           (global.get $symbol:read-char-or-special)
                           (global.get $string:input-port?)
                           (local.get $in))
                     (unreachable)))
           (call $check-read-special-wrap/who
                 (global.get $symbol:read-char-or-special)
                 (local.get $special-wrap))
           (call $read-char (local.get $in))))))

;; port-read-bytes-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate byte-vector input helpers.
(define port-read-bytes-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-read-bytes-runtime-only-helpers
   '(
     (func $raise-port-bytes-index-expected
           (param $who (ref eq))
           (param $x   (ref eq))
           (call $raise-argument-error1
                 (local.get $who)
                 (global.get $string:exact-nonnegative-integer?)
                 (local.get $x))
           (unreachable))

     (func $raise-bad-port-bytes-range
           (param $who  (ref eq))
           (param $x    (ref eq))
           (param $from i32)
           (param $to   i32)

           (local $bs      (ref $Bytes))
           (local $len     i32)
           (local $out     (ref $GrowableArray))
           (local $message (ref $String))

           (local.set $bs  (ref.cast (ref $Bytes) (local.get $x)))
           (local.set $len (call $i8array-length
                                 (struct.get $Bytes $bs (local.get $bs))))

           (if (i32.gt_u (local.get $from) (local.get $len))
               (then
                (local.set $out
                           (call $make-growable-array (i32.const 9)))
                (call $growable-array-add! (local.get $out)
                      (call $format/display (local.get $who)))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:substring:starting-index-out-of-range))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:substring:starting-index))
                (call $growable-array-add! (local.get $out)
                      (call $format/display
                            (call $integer-from-i64
                                  (i64.extend_i32_u (local.get $from)))))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-ref:valid-range))
                (call $growable-array-add! (local.get $out)
                      (call $format/display
                            (call $integer-from-i64
                                  (i64.extend_i32_u (local.get $len)))))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-ref:valid-range-close))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-utf8:byte-string))
                (call $growable-array-add! (local.get $out)
                      (call $format/error-value->string (local.get $x)))
                (local.set $message
                           (call $growable-array-of-strings->string (local.get $out)))
                (call $raise
                      (call $exn:fail:contract/make
                            (local.get $message)
                            (call $current-continuation-marks (global.get $missing)))
                      (global.get $true))
                (unreachable)))

           (if (i32.gt_u (local.get $to) (local.get $len))
               (then
                (local.set $out
                           (call $make-growable-array (i32.const 9)))
                (call $growable-array-add! (local.get $out)
                      (call $format/display (local.get $who)))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:substring:ending-index-out-of-range))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:substring:ending-index))
                (call $growable-array-add! (local.get $out)
                      (call $format/display
                            (call $integer-from-i64
                                  (i64.extend_i32_u (local.get $to)))))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-ref:valid-range))
                (call $growable-array-add! (local.get $out)
                      (call $format/display
                            (call $integer-from-i64
                                  (i64.extend_i32_u (local.get $len)))))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-ref:valid-range-close))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-utf8:byte-string))
                (call $growable-array-add! (local.get $out)
                      (call $format/error-value->string (local.get $x)))
                (local.set $message
                           (call $growable-array-of-strings->string (local.get $out)))
                (call $raise
                      (call $exn:fail:contract/make
                            (local.get $message)
                            (call $current-continuation-marks (global.get $missing)))
                      (global.get $true))
                (unreachable)))

           (local.set $out
                      (call $make-growable-array (i32.const 11)))
           (call $growable-array-add! (local.get $out)
                 (call $format/display (local.get $who)))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:substring:ending-index-before-start))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:substring:ending-index))
           (call $growable-array-add! (local.get $out)
                 (call $format/display
                       (call $integer-from-i64
                             (i64.extend_i32_u (local.get $to)))))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:substring:starting-index))
           (call $growable-array-add! (local.get $out)
                 (call $format/display
                       (call $integer-from-i64
                             (i64.extend_i32_u (local.get $from)))))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:string-ref:valid-range))
           (call $growable-array-add! (local.get $out)
                 (call $format/display
                       (call $integer-from-i64
                             (i64.extend_i32_u (local.get $len)))))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:string-ref:valid-range-close))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:string-utf8:byte-string))
           (call $growable-array-add! (local.get $out)
                 (call $format/error-value->string (local.get $x)))
           (local.set $message
                      (call $growable-array-of-strings->string (local.get $out)))
           (call $raise
                 (call $exn:fail:contract/make
                       (local.get $message)
                       (call $current-continuation-marks (global.get $missing)))
                 (global.get $true))
           (unreachable))

     (func $read-bytes!/who
           (param $who   (ref eq))
           (param $bstr  (ref eq)) ;; bytes?
           (param $in    (ref eq)) ;; input-port?               (optional, default = (current-input-port))
           (param $start (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $end   (ref eq)) ;; exact-nonnegative-integer? (optional, default = (bytes-length bstr))
           (result       (ref eq))

           (local $bs        (ref $Bytes))
           (local $arr       (ref $I8Array))
           (local $len       i32)
           (local $from      i32)
           (local $to        i32)
           (local $count     i32)
           (local $i         i32)
           (local $res       (ref eq))
           (local $byte      i32)
           (local $dest-idx  i32)

           ;; --- Validate byte string argument ---
           (if (i32.eqz (ref.test (ref $Bytes) (local.get $bstr)))
               (then (call $raise-argument-error1
                           (local.get $who)
                           (global.get $string:bytes?)
                           (local.get $bstr))
                     (unreachable)))
           (local.set $bs (ref.cast (ref $Bytes) (local.get $bstr)))
           (local.set $arr (struct.get $Bytes $bs (local.get $bs)))
           (local.set $len (call $i8array-length (local.get $arr)))
           ;; --- Determine input port ---
           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           (local.set $in (call $resolve-input-port/who (local.get $who) (local.get $in)))
           ;; --- Decode optional start index ---
           (if (ref.eq (local.get $start) (global.get $missing))
               (then (local.set $from (i32.const 0)))
               (else
                (local.set $from
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $start)))
                (if (i32.lt_s (local.get $from) (i32.const 0))
                    (then (call $raise-port-bytes-index-expected
                                (local.get $who)
                                (local.get $start))))))
           ;; --- Decode optional end index ---
           (if (ref.eq (local.get $end) (global.get $missing))
               (then (local.set $to (local.get $len)))
               (else
                (local.set $to
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $end)))
                (if (i32.lt_s (local.get $to) (i32.const 0))
                    (then (call $raise-port-bytes-index-expected
                                (local.get $who)
                                (local.get $end))))))
           ;; --- Bounds checks ---
           (if (i32.gt_u (local.get $from) (local.get $to))
               (then (call $raise-bad-port-bytes-range
                           (local.get $who)
                           (local.get $bstr)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))
           (if (i32.gt_u (local.get $to) (local.get $len))
               (then (call $raise-bad-port-bytes-range
                           (local.get $who)
                           (local.get $bstr)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))

           (local.set $count (i32.sub (local.get $to) (local.get $from)))
           (local.set $i (i32.const 0))
           ;; --- Read bytes into destination ---
           (block $done
                  (loop $loop
                        (br_if $done (i32.ge_u (local.get $i) (local.get $count)))
                        (local.set $res (call $read-byte (local.get $in)))
                        (if (ref.eq (local.get $res) (global.get $false))
                            (then (return (global.get $false))))
                        (if (ref.eq (local.get $res) (global.get $eof))
                            (then (if (i32.eqz (local.get $i))
                                      (then (return (global.get $eof))))
                                  (br $done)))
                        (if (i32.eqz (ref.test (ref i31) (local.get $res)))
                            (then (return (global.get $false))))
                        (local.set $byte (i32.shr_u (i31.get_u (ref.cast (ref i31) (local.get $res)))
                                                    (i32.const 1)))
                        (local.set $dest-idx (i32.add (local.get $from) (local.get $i)))
                        (call $i8array-set! (local.get $arr) (local.get $dest-idx) (local.get $byte))
                        (local.set $i (i32.add (local.get $i) (i32.const 1)))
                        (br $loop)))
           ;; --- Report number of bytes read ---
           (ref.i31 (i32.shl (local.get $i) (i32.const 1))))

     (func $read-bytes! (type $Prim14)
           (param $bstr  (ref eq)) ;; bytes?
           (param $in    (ref eq)) ;; input-port?               (optional, default = (current-input-port))
           (param $start (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $end   (ref eq)) ;; exact-nonnegative-integer? (optional, default = (bytes-length bstr))
           (result       (ref eq))
           (call $read-bytes!/who
                 (global.get $symbol:read-bytes!)
                 (local.get $bstr)
                 (local.get $in)
                 (local.get $start)
                 (local.get $end)))

     ;; NOTE: Like Racket's read-bytes-avail!, but currently only string ports are supported
     ;;       and the runtime does not yet produce special results.
     (func $read-bytes-avail! (type $Prim14)
           (param $bstr  (ref eq)) ;; bytes?
           (param $in    (ref eq)) ;; input-port?                (optional, default = (current-input-port))
           (param $start (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $end   (ref eq)) ;; exact-nonnegative-integer? (optional, default = (bytes-length bstr))
           (result       (ref eq))

           (call $read-bytes!/who
                 (global.get $symbol:read-bytes-avail!)
                 (local.get $bstr)
                 (local.get $in)
                 (local.get $start)
                 (local.get $end)))


     ;; NOTE: Like Racket's read-bytes-avail!*, but currently only string ports are supported
     ;;       and the runtime does not yet produce special results.
     (func $read-bytes-avail!* (type $Prim14)
           (param $bstr  (ref eq)) ;; bytes?
           (param $in    (ref eq)) ;; input-port?                (optional, default = (current-input-port))
           (param $start (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $end   (ref eq)) ;; exact-nonnegative-integer? (optional, default = (bytes-length bstr))
           (result       (ref eq))

           (call $read-bytes!/who
                 (global.get $symbol:read-bytes-avail!*)
                 (local.get $bstr)
                 (local.get $in)
                 (local.get $start)
                 (local.get $end))))))

;; port-read-string-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate string input helpers.
(define port-read-string-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-read-string-runtime-only-helpers
   (list
    '(func $raise-port-range-index-expected
           (param $who (ref eq))
           (param $x   (ref eq))
           (call $raise-argument-error1
                 (local.get $who)
                 (global.get $string:exact-nonnegative-integer?)
                 (local.get $x))
           (unreachable))
    `(func $read-string! (type $Prim14)
           (param $str   (ref eq)) ;; string?
           (param $in    (ref eq)) ;; input-port?                (optional, default = (current-input-port))
           (param $start (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $end   (ref eq)) ;; exact-nonnegative-integer? (optional, default = (string-length str))
           (result       (ref eq))

           (local $s        (ref $String))
           (local $arr      (ref $I32Array))
           (local $len      i32)
           (local $from     i32)
           (local $to       i32)
           (local $count    i32)
           (local $i        i32)
           (local $res      (ref eq))
           (local $tagged   i32)
           (local $cp       i32)
           (local $dest-idx i32)

           ;; --- Validate string argument ---
           (if (i32.eqz (ref.test (ref $String) (local.get $str)))
               (then (call $raise-argument-error1
                           (global.get $symbol:read-string!)
                           (global.get $string:string?)
                           (local.get $str))
                     (unreachable)))
           (local.set $s (ref.cast (ref $String) (local.get $str)))
           (local.set $arr (struct.get $String $codepoints (local.get $s)))
           (local.set $len (call $i32array-length (local.get $arr)))
           ;; --- Determine input port ---
           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           (local.set $in (call $resolve-input-port/who (global.get $symbol:read-string!) (local.get $in)))
           ;; --- Decode optional start index ---
           (if (ref.eq (local.get $start) (global.get $missing))
               (then (local.set $from (i32.const 0)))
               (else
                (local.set $from
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $start)))
                (if (i32.lt_s (local.get $from) (i32.const 0))
                    (then (call $raise-port-range-index-expected
                                (global.get $symbol:read-string!)
                                (local.get $start))))))
           ;; --- Decode optional end index ---
           (if (ref.eq (local.get $end) (global.get $missing))
               (then (local.set $to (local.get $len)))
               (else
                (local.set $to
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $end)))
                (if (i32.lt_s (local.get $to) (i32.const 0))
                    (then (call $raise-port-range-index-expected
                                (global.get $symbol:read-string!)
                                (local.get $end))))))
           ;; --- Bounds checks ---
           (if (i32.gt_u (local.get $from) (local.get $to))
               (then (call $raise-bad-string-range
                           (global.get $symbol:read-string!)
                           (local.get $str)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))
           (if (i32.gt_u (local.get $to) (local.get $len))
               (then (call $raise-bad-string-range
                           (global.get $symbol:read-string!)
                           (local.get $str)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))

           (local.set $count (i32.sub (local.get $to) (local.get $from)))
           (local.set $i (i32.const 0))
           ;; --- Read characters into destination ---
           (block $done
                  (loop $loop
                        (br_if $done (i32.ge_u (local.get $i) (local.get $count)))
                        (local.set $res (call $read-char (local.get $in)))
                        (if (ref.eq (local.get $res) (global.get $false))
                            (then (return (global.get $false))))
                        (if (ref.eq (local.get $res) (global.get $eof))
                            (then (if (i32.eqz (local.get $i))
                                      (then (return (global.get $eof))))
                                  (br $done)))
                        (if (i32.eqz (ref.test (ref i31) (local.get $res)))
                            (then (return (global.get $false))))
                        (local.set $tagged (i31.get_u (ref.cast (ref i31) (local.get $res))))
                        (if (i32.ne (i32.and (local.get $tagged) (i32.const ,char-mask)) (i32.const ,char-tag))
                            (then (return (global.get $false))))
                        (local.set $cp (i32.shr_u (local.get $tagged) (i32.const ,char-shift)))
                        (local.set $dest-idx (i32.add (local.get $from) (local.get $i)))
                        (call $i32array-set! (local.get $arr) (local.get $dest-idx) (local.get $cp))
                        (local.set $i (i32.add (local.get $i) (i32.const 1)))
                        (br $loop)))
           ;; --- Report number of characters read ---
           (ref.i31 (i32.shl (local.get $i) (i32.const 1))))

    ;; Like Racket's read-bytes, but currently only string ports are supported
    '(func $read-bytes (type $Prim12)
           (param $amt (ref eq)) ;; exact-nonnegative-integer?
           (param $in  (ref eq)) ;; input-port? (optional, default = (current-input-port))
           (result     (ref eq))

           (local $count     i32)
           (local $buf       (ref $Bytes))
           (local $res       (ref eq))
           (local $read      i32)
           (local $arr       (ref $I8Array))
           (local $new-arr   (ref $I8Array))

           ;; --- Decode amount ---
           (local.set $count
                      (call $bytes-length/i32/who
                            (global.get $symbol:read-bytes)
                            (local.get $amt)))

           ;; --- Handle zero-length read ---
           (if (i32.eqz (local.get $count))
               (then (return (global.get $bytes:empty))))

           ;; --- Determine input port ---
           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           (local.set $in (call $resolve-input-port/who (global.get $symbol:read-bytes) (local.get $in)))

           ;; --- Allocate destination buffer ---
           (local.set $buf
                      (ref.cast (ref $Bytes)
                                (call $make-bytes
                                      (ref.i31 (i32.shl (local.get $count) (i32.const 1)))
                                      (global.get $missing))))

           ;; --- Fill buffer using read-bytes! ---
           (local.set $res
                      (call $read-bytes!
                            (local.get $buf)
                            (local.get $in)
                            (global.get $missing)
                            (global.get $missing)))

           ;; Propagate failure conditions
           (if (ref.eq (local.get $res) (global.get $false))
               (then (return (global.get $false))))
           (if (ref.eq (local.get $res) (global.get $eof))
               (then (return (global.get $eof))))

           (if (i32.eqz (ref.test (ref i31) (local.get $res)))
               (then (return (global.get $false))))
           (local.set $read (i31.get_u (ref.cast (ref i31) (local.get $res))))
           (if (i32.ne (i32.and (local.get $read) (i32.const 1)) (i32.const 0))
               (then (return (global.get $false))))
           (local.set $read (i32.shr_u (local.get $read) (i32.const 1)))

           ;; Shrink buffer on partial read
           (if (i32.lt_u (local.get $read) (local.get $count))
               (then (local.set $arr (struct.get $Bytes $bs (local.get $buf)))
                     (local.set $new-arr
                                (call $i8array-copy
                                      (local.get $arr)
                                      (i32.const 0)
                                      (local.get $read)))
                     (struct.set $Bytes $bs (local.get $buf) (local.get $new-arr))))

           ;; Freeze buffer to make result immutable
           #;(struct.set $Bytes $immutable (local.get $buf) (i32.const 1))

           (local.get $buf))

    ;; Like Racket's read-string, but currently only string ports are supported
    '(func $read-string (type $Prim12)
           (param $amt (ref eq)) ;; exact-nonnegative-integer?
           (param $in  (ref eq)) ;; input-port?               (optional, default = (current-input-port))
           (result     (ref eq))

           (local $count     i32)
           (local $buf       (ref $String))
           (local $res       (ref eq))
           (local $read      i32)
           (local $arr       (ref $I32Array))
           (local $new-arr   (ref $I32Array))

           ;; --- Decode amount ---
           (local.set $count
                      (call $string-length/i32/who
                            (global.get $symbol:read-string)
                            (local.get $amt)
                            (global.get $string:exact-nonnegative-integer?)))

           ;; --- Handle zero-length read ---
           (if (i32.eqz (local.get $count))
               (then (return (global.get $string:empty))))

           ;; --- Determine input port ---
           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           (local.set $in (call $resolve-input-port/who (global.get $symbol:read-string) (local.get $in)))

           ;; --- Allocate destination string ---
           (local.set $buf (call $make-string/checked (local.get $count) (i32.const 0)))

           ;; --- Fill buffer using read-string! ---
           (local.set $res
                      (call $read-string!
                            (local.get $buf)
                            (local.get $in)
                            (global.get $missing)
                            (global.get $missing)))

           ;; Propagate failure conditions
           (if (ref.eq (local.get $res) (global.get $false))
               (then (return (global.get $false))))
           (if (ref.eq (local.get $res) (global.get $eof))
               (then (return (global.get $eof))))

           (if (i32.eqz (ref.test (ref i31) (local.get $res)))
               (then (return (global.get $false))))
           (local.set $read (i31.get_u (ref.cast (ref i31) (local.get $res))))
           (if (i32.ne (i32.and (local.get $read) (i32.const 1)) (i32.const 0))
               (then (return (global.get $false))))
           (local.set $read (i32.shr_u (local.get $read) (i32.const 1)))

           (local.set $arr (struct.get $String $codepoints (local.get $buf)))

           ;; Shrink buffer on partial read
           (if (i32.lt_u (local.get $read) (local.get $count))
               (then (local.set $new-arr
                                (call $i32array-copy
                                      (local.get $arr)
                                      (i32.const 0)
                                      (local.get $read)))
                     (struct.set $String $codepoints (local.get $buf) (local.get $new-arr))))

           (struct.set $String $hash (local.get $buf) (i32.const 0))

           (local.get $buf)))))

;; port-readiness-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate input readiness predicates.
(define port-readiness-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-readiness-runtime-only-helpers
   '(
     ;; check-ready-input-port : any/c symbol? string? -> input-port?
     ;;   Resolve the default port and reject invalid or closed input ports.
     (func $check-ready-input-port
           (param $in             (ref eq)) ;; input port or the omitted-argument marker
           (param $who            (ref eq)) ;; symbol?
           (param $closed-message (ref eq)) ;; string?
           (result                (ref eq))

           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           (local.set $in (call $resolve-input-port/who (local.get $who) (local.get $in)))
           (if (struct.get $InputPort $closed (ref.cast (ref $InputPort) (local.get $in)))
               (then (call $raise-input-port-closed (local.get $closed-message))
                     (unreachable)))
           (local.get $in))

     (func $byte-ready? (type $Prim01)
           (param $in (ref eq)) ;; input-port? (optional, default = (current-input-port))
           (result    (ref eq))

           ;; In-memory ports can return either a byte or EOF immediately.
           (if (result (ref eq))
               (ref.test (ref $InputStringPort)
                         (call $check-ready-input-port
                               (local.get $in)
                               (global.get $symbol:byte-ready?)
                               (global.get $string:byte-ready?:input-port-closed)))
               (then (global.get $true))
               (else (global.get $false))))

     (func $char-ready? (type $Prim01)
           (param $in (ref eq)) ;; input-port? (optional, default = (current-input-port))
           (result    (ref eq))

           (local $sp        (ref null $InputStringPort))
           (local $bs        (ref eq))
           (local $arr       (ref $I8Array))
           (local $idx       i32)
           (local $len       i32)
           (local $byte      i32)
           (local $need      i32)
           (local $acc       i32)
           (local $initial   i32)
           (local $available i32)
           (local $cp        i32)
           (local $i         i32)
           (local $scan      i32)
           (local $cont      i32)

           (local.set $in (call $check-ready-input-port
                               (local.get $in)
                               (global.get $symbol:char-ready?)
                               (global.get $string:char-ready?:input-port-closed)))
           (if (ref.test (ref $InputStringPort) (local.get $in))
               (then (local.set $sp (ref.cast (ref $InputStringPort) (local.get $in))))
               (else (return (global.get $false))))

           (local.set $idx (struct.get $InputStringPort $idx (local.get $sp)))
           (local.set $len (struct.get $InputStringPort $len (local.get $sp)))

           ;; Reading EOF completes immediately.
           (if (i32.ge_u (local.get $idx) (local.get $len))
               (then (return (global.get $true))))

           (local.set $bs   (struct.get $InputStringPort $bytes (local.get $sp)))
           (local.set $arr  (struct.get $Bytes $bs (ref.cast (ref $Bytes) (local.get $bs))))
           (local.set $byte (array.get_u $I8Array (local.get $arr) (local.get $idx)))

           ;; ASCII characters are always ready when a byte is available.
           (if (i32.lt_u (local.get $byte) (i32.const 128))
               (then (return (global.get $true))))

           ;; Determine continuation requirements for the UTF-8 sequence.
           (call $bytes->string/utf-8:determine-utf-8-sequence (local.get $byte))
           (local.set $acc)
           (local.set $need)
           (local.set $initial (local.get $need))

           ;; Reject invalid lead bytes.
           (if (i32.lt_s (local.get $need) (i32.const 0))
               (then (return (global.get $false))))

           ;; Ensure enough bytes remain to finish the character.
           (local.set $available (i32.sub (local.get $len) (local.get $idx)))
           (if (i32.lt_u (local.get $available)
                         (i32.add (local.get $need) (i32.const 1)))
               (then (return (global.get $false))))

           (local.set $cp (local.get $acc))
           (local.set $i (i32.const 0))
           (local.set $scan (local.get $idx))

           ;; Validate continuation bytes and build the code point.
           (block $done
                  (loop $loop
                        (br_if $done (i32.ge_u (local.get $i) (local.get $need)))
                        (local.set $scan (i32.add (local.get $scan) (i32.const 1)))
                        (local.set $cont (array.get_u $I8Array (local.get $arr)
                                                          (local.get $scan)))
                        (if (i32.or (i32.lt_u (local.get $cont) (i32.const 128))
                                    (i32.ge_u (local.get $cont) (i32.const 192)))
                            (then (return (global.get $false))))
                        (local.set $cp
                                   (i32.or (i32.shl (local.get $cp) (i32.const 6))
                                           (i32.and (local.get $cont) (i32.const 63))))
                        (local.set $i (i32.add (local.get $i) (i32.const 1)))
                        (br $loop)))

           ;; Reject invalid Unicode scalars and overlong encodings.
           (if (i32.gt_u (local.get $cp) (i32.const #x10FFFF))
               (then (return (global.get $false))))
           (if (i32.and (i32.ge_u (local.get $cp) (i32.const #xD800))
                        (i32.le_u (local.get $cp) (i32.const #xDFFF)))
               (then (return (global.get $false))))
           (if (i32.eq (local.get $initial) (i32.const 1))
               (then (if (i32.lt_u (local.get $cp) (i32.const #x80))
                         (then (return (global.get $false))))))
           (if (i32.eq (local.get $initial) (i32.const 2))
               (then (if (i32.lt_u (local.get $cp) (i32.const #x800))
                         (then (return (global.get $false))))))
           (if (i32.eq (local.get $initial) (i32.const 3))
               (then (if (i32.lt_u (local.get $cp) (i32.const #x10000))
                         (then (return (global.get $false))))))

           (global.get $true)))))

;; port-read-line-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate line-reading helpers.
(define port-read-line-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-read-line-runtime-only-helpers
   (list
    '(func $raise-read-line:bad-mode
           (param $who  (ref eq))
           (param $mode (ref eq))
           (call $raise-argument-error1
                 (local.get $who)
                 (global.get $string:read-line-mode-contract)
                 (local.get $mode))
           (unreachable))

    '(func $read-line-mode-code
           (param $who      (ref eq))
           (param $mode-val (ref eq))
           (result          i32)

           (block
            (if (ref.eq (local.get $mode-val) (global.get $symbol:linefeed))
                (then (return (i32.const 0))))
            (if (ref.eq (local.get $mode-val) (global.get $symbol:return))
                (then (return (i32.const 1))))
            (if (ref.eq (local.get $mode-val) (global.get $symbol:return-linefeed))
                (then (return (i32.const 2))))
            (if (ref.eq (local.get $mode-val) (global.get $symbol:any))
                (then (return (i32.const 3))))
            (if (ref.eq (local.get $mode-val) (global.get $symbol:any-one))
                (then (return (i32.const 4)))))
           (call $raise-read-line:bad-mode (local.get $who) (local.get $mode-val))
           (unreachable))

    `(func $read-line/custom
           (param $port        (ref $CustomInputPort))
           (param $mode-code   i32)
           (result             (ref eq))

           (local $buf         (ref $I32GrowableArray))
           (local $count       i32)
           (local $res         (ref eq))
           (local $tagged      i32)
           (local $cp          i32)
           (local $append      i32)
           (local $stop        i32)
           (local $consume     i32)
           (local $skip        (ref eq))
           (local $peek        (ref eq))
           (local $peek-tagged i32)
           (local $peek-byte   i32)

           (local.set $buf   (call $make-i32growable-array (i32.const 32)))
           (local.set $count (i32.const 0))

           (block $done
                  (loop $loop
                        (local.set $res (call $read-char (local.get $port)))
                        (if (ref.eq (local.get $res) (global.get $false))
                            (then (return (global.get $false))))
                        (if (ref.eq (local.get $res) (global.get $eof))
                            (then (if (i32.eqz (local.get $count))
                                      (then (return (global.get $eof)))
                                      (else (br $done)))))
                        (if (i32.eqz (ref.test (ref i31) (local.get $res)))
                            (then (return (global.get $false))))
                        (local.set $tagged (i31.get_u (ref.cast (ref i31) (local.get $res))))
                        (if (i32.ne (i32.and (local.get $tagged) (i32.const ,char-mask))
                                    (i32.const ,char-tag))
                            (then (return (global.get $false))))

                        (local.set $cp      (i32.shr_u (local.get $tagged) (i32.const ,char-shift)))
                        (local.set $append  (i32.const 1))
                        (local.set $stop    (i32.const 0))
                        (local.set $consume (i32.const 0))

                        (if (i32.eq (local.get $mode-code) (i32.const 0))
                            (then (if (i32.eq (local.get $cp) (i32.const 10))
                                      (then (local.set $append (i32.const 0))
                                            (local.set $stop   (i32.const 1))))))

                        (if (i32.eq (local.get $mode-code) (i32.const 1))
                            (then (if (i32.eq (local.get $cp) (i32.const 13))
                                      (then (local.set $append (i32.const 0))
                                            (local.set $stop   (i32.const 1))))))

                        (if (i32.eq (local.get $mode-code) (i32.const 3))
                            (then (if (i32.eq (local.get $cp) (i32.const 10))
                                      (then (local.set $append (i32.const 0))
                                            (local.set $stop   (i32.const 1))))))

                        (if (i32.eq (local.get $mode-code) (i32.const 4))
                            (then (if (i32.or (i32.eq (local.get $cp) (i32.const 10))
                                              (i32.eq (local.get $cp) (i32.const 13)))
                                      (then (local.set $append (i32.const 0))
                                            (local.set $stop   (i32.const 1))))))

                        (if (i32.or (i32.eq (local.get $mode-code) (i32.const 2))
                                    (i32.eq (local.get $mode-code) (i32.const 3)))
                            (then (if (i32.eq (local.get $cp) (i32.const 13))
                                      (then (local.set $append (i32.const 0))
                                            (local.set $stop   (i32.const 1))
                                            (local.set $peek (call $peek-byte (local.get $port)
                                                                    (global.get $missing)))
                                            (if (ref.eq (local.get $peek) (global.get $false))
                                                (then (return (global.get $false))))
                                            (if (ref.eq (local.get $peek) (global.get $eof))
                                                (then)
                                                (else (if (i32.eqz (ref.test (ref i31) (local.get $peek)))
                                                          (then (return (global.get $false))))
                                                      (local.set $peek-tagged
                                                                 (i31.get_u (ref.cast (ref i31) (local.get $peek))))
                                                      (if (i32.ne (i32.and (local.get $peek-tagged) (i32.const 1))
                                                                 (i32.const 0))
                                                          (then (return (global.get $false))))
                                                      (local.set $peek-byte
                                                                 (i32.shr_u (local.get $peek-tagged)
                                                                            (i32.const 1)))
                                                      (if (i32.eq (local.get $peek-byte) (i32.const 10))
                                                          (then (local.set $consume (i32.const 1))))))))))

                        (if (i32.eq (local.get $append) (i32.const 1))
                            (then (call $i32growable-array-add! (local.get $buf) (local.get $cp))
                                  (local.set $count (i32.add (local.get $count) (i32.const 1)))))

                        (if (i32.eq (local.get $stop) (i32.const 1))
                            (then (if (i32.eq (local.get $consume) (i32.const 1))
                                      (then (local.set $skip (call $read-char (local.get $port)))
                                            (if (ref.eq (local.get $skip) (global.get $false))
                                                (then (return (global.get $false))))
                                            (if (ref.eq (local.get $skip) (global.get $eof))
                                                (then (return (global.get $false))))))
                                  (br $done)))

                        (br $loop)))

           (local.set $res (call $i32growable-array->immutable-string (local.get $buf)))
           (local.get $res))

    `(func $read-line (type $Prim02)
           (param $in   (ref eq)) ;; optional input-port?, default = (current-input-port)
           (param $mode (ref eq)) ;; optional read-line-mode?, default = 'linefeed
           (result      (ref eq))

           (local $sp        (ref null $InputStringPort))
           (local $bytes     (ref null $Bytes))
           (local $arr       (ref null $I8Array))
           (local $mode-val  (ref eq))
           (local $mode-code i32)
           (local $buf       (ref $I32GrowableArray))
           (local $res       (ref eq))
           (local $skip      (ref eq))
           (local $tagged    i32)
           (local $cp        i32)
           (local $count     i32)
           (local $append    i32)
           (local $break     i32)
           (local $consume   i32)
           (local $idx       i32)
           (local $len       i32)
           (local $next-byte i32)

           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))

           ;; Determine the mode symbol, defaulting to 'linefeed.
           (local.set $mode-val
                      (if (result (ref eq))
                          (ref.eq (local.get $mode) (global.get $missing))
                          (then (global.get $symbol:linefeed))
                          (else (local.get $mode))))
           ;; Decode the mode into an internal tag.
           (local.set $mode-code
                      (call $read-line-mode-code
                            (global.get $symbol:read-line)
                            (local.get $mode-val)))

           (local.set $in (call $resolve-input-port/who (global.get $symbol:read-line) (local.get $in)))
           ;; Dispatch based on the input port type.
           (if (ref.test (ref $InputStringPort) (local.get $in))
               (then (local.set $sp (ref.cast (ref $InputStringPort) (local.get $in)))
                     (local.set $bytes
                                (ref.cast (ref $Bytes)
                                          (struct.get $InputStringPort $bytes (local.get $sp))))
                     (local.set $arr (struct.get $Bytes $bs (local.get $bytes))))
               (else (if (ref.test (ref $CustomInputPort) (local.get $in))
                         (then (return (call $read-line/custom
                                             (ref.cast (ref $CustomInputPort) (local.get $in))
                                             (local.get $mode-code))))
                         (else (call $raise-check-string-port
                                     (global.get $symbol:read-line)
                                     (local.get $in))
                               (unreachable)))))

           (local.set $buf   (call $make-i32growable-array (i32.const 32)))
           (local.set $count (i32.const 0))

           (block $done
                  (loop $loop
                        (local.set $res (call $read-char (local.get $in)))
                        (if (ref.eq (local.get $res) (global.get $false))
                            (then (return (global.get $false))))
                        (if (ref.eq (local.get $res) (global.get $eof))
                            (then (if (i32.eqz (local.get $count))
                                      (then (return (global.get $eof)))
                                      (else (br $done)))))
                        (if (i32.eqz (ref.test (ref i31) (local.get $res)))
                            (then (return (global.get $false))))
                        (local.set $tagged (i31.get_u (ref.cast (ref i31) (local.get $res))))
                        (if (i32.ne (i32.and (local.get $tagged) (i32.const ,char-mask))
                                    (i32.const ,char-tag))
                            (then (return (global.get $false))))
                        (local.set $cp (i32.shr_u (local.get $tagged) (i32.const ,char-shift)))

                        (local.set $append (i32.const 1))
                        (local.set $break  (i32.const 0))
                        (local.set $consume (i32.const 0))

                        (if (i32.eq (local.get $mode-code) (i32.const 0))
                            (then (if (i32.eq (local.get $cp) (i32.const 10))
                                      (then (local.set $append (i32.const 0)))
                                      (else (local.set $break (i32.const 1))))))

                        (if (i32.eq (local.get $mode-code) (i32.const 1))
                            (then (if (i32.eq (local.get $cp) (i32.const 13))
                                      (then (local.set $append (i32.const 0)))
                                      (else (local.set $break (i32.const 1))))))

                        (if (i32.eq (local.get $mode-code) (i32.const 2))
                            (then (if (i32.eq (local.get $cp) (i32.const 13))
                                      (then (local.set $idx (struct.get $InputStringPort $idx (local.get $sp)))
                                            (local.set $len (struct.get $InputStringPort $len (local.get $sp)))
                                            (if (i32.lt_u (local.get $idx) (local.get $len))
                                                (then (local.set $next-byte (array.get_u $I8Array (local.get $arr) (local.get $idx)))
                                                      (if (i32.eq (local.get $next-byte) (i32.const 10))
                                                          (then (local.set $append (i32.const 0))
                                                                (local.set $break (i32.const 1))
                                                                (local.set $consume (i32.const 1))))))))))

                        (if (i32.eq (local.get $mode-code) (i32.const 3))
                            (then (if (i32.eq (local.get $cp) (i32.const 10))
                                      (then (local.set $append (i32.const 0))
                                            (local.set $break (i32.const 1)))
                                      (else (if (i32.eq (local.get $cp) (i32.const 13))
                                                (then (local.set $append (i32.const 0))
                                                      (local.set $break (i32.const 1))
                                                      (local.set $idx (struct.get $InputStringPort $idx (local.get $sp)))
                                                      (local.set $len (struct.get $InputStringPort $len (local.get $sp)))
                                                      (if (i32.lt_u (local.get $idx) (local.get $len))
                                                          (then (local.set $next-byte (array.get_u $I8Array (local.get $arr) (local.get $idx)))
                                                                (if (i32.eq (local.get $next-byte) (i32.const 10))
                                                                    (then (local.set $consume (i32.const 1))))))))))))

                        (if (i32.eq (local.get $mode-code) (i32.const 4))
                            (then (if (i32.or (i32.eq (local.get $cp) (i32.const 10))
                                              (i32.eq (local.get $cp) (i32.const 13)))
                                      (then (local.set $append (i32.const 0)))
                                      (else (local.set $break (i32.const 1))))))

                        (if (i32.eq (local.get $append) (i32.const 1))
                            (then (call $i32growable-array-add! (local.get $buf) (local.get $cp))
                                  (local.set $count (i32.add (local.get $count) (i32.const 1)))))

                        (if (i32.eq (local.get $break) (i32.const 1))
                            (then (if (i32.eq (local.get $consume) (i32.const 1))
                                      (then (local.set $skip (call $read-char (local.get $in)))
                                            (if (ref.eq (local.get $skip) (global.get $false))
                                                (then (return (global.get $false))))
                                            (if (ref.eq (local.get $skip) (global.get $eof))
                                                (then (return (global.get $false)))))))
                            (else (br $done)))

                        (br $loop)))

           (local.set $res (call $i32growable-array->immutable-string (local.get $buf)))
           (local.get $res))

    ;; read-bytes-line : [input-port?] [read-line-mode?] -> (or/c bytes? eof-object? #f)
    ;;   Read a line of raw bytes, using the requested line separator.
    ;;   Optional in defaults to current-input-port; mode defaults to 'linefeed.
    '(func $read-bytes-line (type $Prim02)
           (param $in   (ref eq)) ;; optional input-port?, default = (current-input-port)
           (param $mode (ref eq)) ;; optional read-line-mode?, default = 'linefeed
           (result      (ref eq))

           (local $line      (ref $GrowableBytes))
           (local $mode-val  (ref eq))
           (local $mode-code i32)
           (local $value     (ref eq))
           (local $byte      i32)

           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           (local.set $mode-val
                      (if (result (ref eq))
                          (ref.eq (local.get $mode) (global.get $missing))
                          (then (global.get $symbol:linefeed))
                          (else (local.get $mode))))
           (local.set $mode-code
                      (call $read-line-mode-code
                            (global.get $symbol:read-bytes-line)
                            (local.get $mode-val)))
           (local.set $in (call $resolve-input-port/who (global.get $symbol:read-bytes-line) (local.get $in)))
           (call $check-input-port-open
                 (ref.cast (ref $InputPort) (local.get $in))
                 (global.get $symbol:read-bytes-line))
           (local.set $line (call $make-growable-bytes (i32.const 32)))

           (block $done
                  (loop $read
                        (local.set $value (call $read-byte (local.get $in)))
                        (if (ref.eq (local.get $value) (global.get $eof))
                            (then (if (i32.eqz (struct.get $GrowableBytes $i (local.get $line)))
                                      (then (return (global.get $eof))))
                                  (br $done)))
                        (if (i32.eqz (ref.test (ref i31) (local.get $value)))
                            (then (return (global.get $false))))
                        (if (ref.eq (local.get $value) (global.get $false))
                            (then (return (global.get $false))))
                        (local.set $byte (i32.shr_u (i31.get_u (ref.cast (ref i31) (local.get $value)))
                                                    (i32.const 1)))

                        ;; LF alone ends a line in linefeed, any and any-one modes.
                        (br_if $done
                               (i32.and (i32.eq (local.get $byte) (i32.const 10))
                                        (i32.or (i32.eqz (local.get $mode-code))
                                                (i32.ge_u (local.get $mode-code) (i32.const 3)))))
                        (if (i32.eq (local.get $byte) (i32.const 13))
                            (then
                             (br_if $done
                                    (i32.or (i32.eq (local.get $mode-code) (i32.const 1))
                                            (i32.eq (local.get $mode-code) (i32.const 4))))
                             (if (i32.or (i32.eq (local.get $mode-code) (i32.const 2))
                                         (i32.eq (local.get $mode-code) (i32.const 3)))
                                 (then
                                  (local.set $value (call $peek-byte (local.get $in) (global.get $missing)))
                                  (if (ref.eq (local.get $value) (global.get $false))
                                      (then (return (global.get $false))))
                                  (if (ref.eq (local.get $value) (ref.i31 (i32.const 20))) ;; LF
                                      (then
                                       (if (i32.eqz (ref.eq (call $read-byte (local.get $in)) (local.get $value)))
                                           (then (return (global.get $false))))
                                       (br $done)))
                                  ;; A lone CR is also a separator in any mode.
                                  (br_if $done (i32.eq (local.get $mode-code) (i32.const 3)))))))

                        (call $growable-bytes-add! (local.get $line) (local.get $byte))
                        (br $read)))
           (struct.new $Bytes
                       (i32.const 0) ;; hash
                       (i32.const 0) ;; mutable
                       (call $i8array-copy
                             (struct.get $GrowableBytes $arr (local.get $line))
                             (i32.const 0)
                             (struct.get $GrowableBytes $i (local.get $line))))))))

;; port-peek-bytes-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate byte-vector peek helpers.
(define port-peek-bytes-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-peek-bytes-runtime-only-helpers
   '(
     ;; peek-bytes!/custom : symbol? bytes? exact-nonnegative-integer? custom-input-port? i32 i32 (or/c #f progress-evt?) -> (or/c exact-nonnegative-integer? eof-object? #f)
     ;;   Peek through a custom input port's synchronous peek procedure.
     (func $peek-bytes!/custom
           (param $who   (ref eq))
           (param $bstr  (ref eq)) ;; bytes?
           (param $skip  (ref eq)) ;; exact-nonnegative-integer?
           (param $port  (ref $CustomInputPort))
           (param $from  i32)
           (param $to    i32)
           (param $progress (ref eq)) ;; optional event, #f for an ordinary peek
           (result       (ref eq))

           (local $delegate  (ref eq))
           (local $proc      (ref $Procedure))
           (local $inv       (ref $ProcedureInvoker))
           (local $args      (ref $Args))
           (local $scratch   (ref eq))
           (local $result    (ref eq))
           (local $raw-count i32)
           (local $count     i32)
           (local $capacity  i32)
           (local $lookahead (ref $GrowableBytes))
           (local $offset i32)
           (local $limit i32)
           (local $callback-progress (ref eq))

           (local.set $delegate
                      (struct.get $CustomInputPort $peek-proc (local.get $port)))
           ;; A port delegate preserves the destination range directly.
           (if (call $input-port-like?/i32 (local.get $delegate))
               (then (return
                      (call $peek-bytes!/who
                            (local.get $who)
                            (local.get $bstr)
                            (local.get $skip)
                            (local.get $delegate)
                            (ref.i31 (i32.shl (local.get $from) (i32.const 1)))
                            (ref.i31 (i32.shl (local.get $to) (i32.const 1)))
                            (global.get $false)))))
           (local.set $capacity (i32.sub (local.get $to) (local.get $from)))
           (if (ref.eq (local.get $delegate) (global.get $false))
               (then
                (local.set $offset (call $exact-nonnegative-integer->i32/saturating (local.get $skip)))
                (local.set $result
                           (call $peek-byte/automatic
                                 (local.get $port)
                                 (i32.add (local.get $offset)
                                          (i32.sub (local.get $capacity) (i32.const 1)))))
                (if (ref.eq (local.get $result) (global.get $false))
                    (then (return (global.get $false))))
                (local.set $lookahead
                           (ref.as_non_null (struct.get $CustomInputPort $lookahead (local.get $port))))
                (local.set $offset (i32.add (local.get $offset)
                                            (struct.get $CustomInputPort $lookahead-start (local.get $port))))
                (local.set $limit (struct.get $GrowableBytes $i (local.get $lookahead)))
                (if (i32.ge_u (local.get $offset) (local.get $limit))
                    (then (return (global.get $eof))))
                (local.set $count (i32.sub (local.get $limit) (local.get $offset)))
                (if (i32.gt_u (local.get $count) (local.get $capacity))
                    (then (local.set $count (local.get $capacity))))
                (array.copy $I8Array $I8Array
                            (struct.get $Bytes $bs (ref.cast (ref $Bytes) (local.get $bstr)))
                            (local.get $from)
                            (struct.get $GrowableBytes $arr (local.get $lookahead))
                            (local.get $offset)
                            (local.get $count))
                (return (ref.i31 (i32.shl (local.get $count) (i32.const 1))))))
           (if (i32.eqz (ref.test (ref $Procedure) (local.get $delegate)))
               (then (return (global.get $false))))

           ;; The callback receives a buffer for exactly the selected range.
           ;; Copy a successful result back into the caller's byte string.
           (local.set $scratch
                      (call $make-bytes
                            (ref.i31 (i32.shl (local.get $capacity) (i32.const 1)))
                            (global.get $missing)))
           (local.set $proc (ref.cast (ref $Procedure) (local.get $delegate)))
           (local.set $inv  (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $proc))))
           (local.set $callback-progress (global.get $false))
           (if (ref.test (ref $PortProgressEvt) (local.get $progress))
               (then (local.set $callback-progress
                                (struct.get $PortProgressEvt $evt
                                            (ref.cast (ref $PortProgressEvt) (local.get $progress))))))
           (local.set $args (array.new_fixed $Args 3
                                              (local.get $scratch)
                                              (local.get $skip)
                                              (local.get $callback-progress)))
           (local.set $result
                      (call_ref $ProcedureInvoker
                                (local.get $proc)
                                (local.get $args)
                                (local.get $inv)))
           (if (ref.test (ref $PortProgressEvt) (local.get $progress))
               (then (if (call $port-progress-ready?/i32
                               (ref.cast (ref $PortProgressEvt) (local.get $progress)))
                         (then (return (ref.i31 (i32.const 0)))))))
           (if (ref.eq (local.get $result) (global.get $false))
               (then (return (global.get $false))))
           (if (ref.eq (local.get $result) (global.get $eof))
               (then (return (global.get $eof))))
           (if (i32.eqz (ref.test (ref i31) (local.get $result)))
               (then (return (global.get $false))))
           (local.set $raw-count (i31.get_s (ref.cast (ref i31) (local.get $result))))
           (if (i32.and (local.get $raw-count) (i32.const 1))
               (then (return (global.get $false))))
           (local.set $count (i32.shr_s (local.get $raw-count) (i32.const 1)))
           (if (i32.or (i32.lt_s (local.get $count) (i32.const 0))
                       (i32.gt_u (local.get $count) (local.get $capacity)))
               (then (return (global.get $false))))
           (drop (call $bytes-copy!
                       (local.get $bstr)
                       (ref.i31 (i32.shl (local.get $from) (i32.const 1)))
                       (local.get $scratch)
                       (ref.i31 (i32.const 0))
                       (ref.i31 (i32.shl (local.get $count) (i32.const 1)))))
           (local.get $result))

     ;; peek-bytes!/who : symbol? bytes? exact-nonnegative-integer? input-port? exact-nonnegative-integer? exact-nonnegative-integer? (or/c #f progress-evt?) -> (or/c exact-nonnegative-integer? eof-object?)
     ;;   Peek bytes without consuming a supported input port.
     (func $peek-bytes!/who
           (param $who   (ref eq))
           (param $bstr  (ref eq)) ;; bytes?
           (param $skip  (ref eq)) ;; exact-nonnegative-integer?
           (param $in    (ref eq)) ;; input-port?               (optional, default = (current-input-port))
           (param $start (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $end   (ref eq)) ;; exact-nonnegative-integer? (optional, default = (bytes-length bstr))
           (param $progress (ref eq)) ;; optional event, #f for an ordinary peek
           (result       (ref eq))

           (local $bs          (ref $Bytes))
           (local $arr         (ref $I8Array))
           (local $len         i32)
           (local $from        i32)
           (local $to          i32)
           (local $count       i32)
           (local $skip-count  i32)
           (local $sp          (ref null $InputStringPort))
           (local $port-bytes  (ref $Bytes))
           (local $port-arr    (ref $I8Array))
           (local $idx         i32)
           (local $limit       i32)
           (local $remaining   i32)
           (local $peek-start  i32)
           (local $copy-count  i32)
           (local $i           i32)
           (local $dest-idx    i32)
           (local $byte        i32)

           ;; --- Validate byte string argument ---
           (if (i32.eqz (ref.test (ref $Bytes) (local.get $bstr)))
               (then (call $raise-argument-error1
                           (local.get $who)
                           (global.get $string:bytes?)
                           (local.get $bstr))
                     (unreachable)))
           (local.set $bs (ref.cast (ref $Bytes) (local.get $bstr)))
           (local.set $arr (struct.get $Bytes $bs (local.get $bs)))
           (local.set $len (call $i8array-length (local.get $arr)))

           ;; --- Decode skip amount ---
           (local.set $skip-count
                      (call $exact-nonnegative-integer->i32/saturating
                            (local.get $skip)))
           (if (i32.lt_s (local.get $skip-count) (i32.const 0))
               (then (call $raise-port-bytes-index-expected
                           (local.get $who)
                           (local.get $skip))))

           ;; --- Determine input port ---
           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           (if (i32.eqz (ref.eq (local.get $progress) (global.get $false)))
               (then
                (if (i32.eqz (ref.test (ref $PortProgressEvt) (local.get $progress)))
                    (then (call $raise-argument-error1 (local.get $who)
                                (global.get $string:progress-or-false-contract) (local.get $progress))
                          (unreachable)))
                (if (ref.eq (call $progress-evt? (local.get $progress) (local.get $in)) (global.get $false))
                    (then (call $raise-argument-error1 (local.get $who)
                                (global.get $string:port-progress-evt?) (local.get $progress))
                          (unreachable)))))
           (local.set $in (call $resolve-input-port/who (local.get $who) (local.get $in)))
           ;; --- Decode optional start index ---
           (if (ref.eq (local.get $start) (global.get $missing))
               (then (local.set $from (i32.const 0)))
               (else
                (local.set $from
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $start)))
                (if (i32.lt_s (local.get $from) (i32.const 0))
                    (then (call $raise-port-bytes-index-expected
                                (local.get $who)
                                (local.get $start))))))
           ;; --- Decode optional end index ---
           (if (ref.eq (local.get $end) (global.get $missing))
               (then (local.set $to (local.get $len)))
               (else
                (local.set $to
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $end)))
                (if (i32.lt_s (local.get $to) (i32.const 0))
                    (then (call $raise-port-bytes-index-expected
                                (local.get $who)
                                (local.get $end))))))
           ;; --- Bounds checks ---
           (if (i32.gt_u (local.get $from) (local.get $to))
               (then (call $raise-bad-port-bytes-range
                           (local.get $who)
                           (local.get $bstr)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))
           (if (i32.gt_u (local.get $to) (local.get $len))
               (then (call $raise-bad-port-bytes-range
                           (local.get $who)
                           (local.get $bstr)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))

           (local.set $count (i32.sub (local.get $to) (local.get $from)))
           (if (i32.eqz (local.get $count))
               (then (return (ref.i31 (i32.const 0)))))

           (if (ref.test (ref $PortProgressEvt) (local.get $progress))
               (then (if (call $port-progress-ready?/i32
                               (ref.cast (ref $PortProgressEvt) (local.get $progress)))
                         (then (return (ref.i31 (i32.const 0)))))))
           (call $check-input-port-open
                 (ref.cast (ref $InputPort) (local.get $in)) (local.get $who))
           (if (ref.test (ref $CustomInputPort) (local.get $in))
               (then (return
                      (call $peek-bytes!/custom
                            (local.get $who)
                            (local.get $bstr)
                            (local.get $skip)
                            (ref.cast (ref $CustomInputPort) (local.get $in))
                            (local.get $from)
                            (local.get $to)
                            (local.get $progress)))))
           (if (i32.eqz (ref.test (ref $InputStringPort) (local.get $in)))
               (then (call $raise-check-string-port
                           (local.get $who)
                           (local.get $in))
                     (unreachable)))
           (local.set $sp (ref.cast (ref $InputStringPort) (local.get $in)))

           ;; --- Determine peek window ---
           (local.set $idx       (struct.get $InputStringPort $idx (local.get $sp)))
           (local.set $limit     (struct.get $InputStringPort $len (local.get $sp)))
           (local.set $remaining (i32.sub (local.get $limit) (local.get $idx)))
           (if (i32.le_u (local.get $remaining) (local.get $skip-count))
               (then (return (global.get $eof))))
           (local.set $peek-start (i32.add (local.get $idx)   (local.get $skip-count)))
           (local.set $remaining  (i32.sub (local.get $limit) (local.get $peek-start)))

           ;; --- Determine number of bytes to copy ---
           (local.set $copy-count (local.get $count))
           (if (i32.lt_u (local.get $remaining) (local.get $copy-count))
               (then (local.set $copy-count (local.get $remaining))))

           (local.set $port-bytes (struct.get $InputStringPort $bytes (local.get $sp)))
           (local.set $port-arr (struct.get $Bytes $bs (local.get $port-bytes)))
           (local.set $i (i32.const 0))
           ;; --- Copy bytes without consuming the port ---
           (block $done
                  (loop $loop
                        (br_if $done (i32.ge_u (local.get $i) (local.get $copy-count)))
                        (local.set $dest-idx (i32.add (local.get $from) (local.get $i)))
                        (local.set $byte
                                   (array.get_u $I8Array
                                                (local.get $port-arr)
                                                (i32.add (local.get $peek-start) (local.get $i))))
                        (call $i8array-set! (local.get $arr) (local.get $dest-idx) (local.get $byte))
                        (local.set $i (i32.add (local.get $i) (i32.const 1)))
                        (br $loop)))

           ;; --- Report number of bytes peeked ---
           (ref.i31 (i32.shl (local.get $copy-count) (i32.const 1))))

     (func $peek-bytes! (type $Prim25)
           (param $bstr  (ref eq)) ;; bytes?
           (param $skip  (ref eq)) ;; exact-nonnegative-integer?
           (param $in    (ref eq)) ;; input-port?               (optional, default = (current-input-port))
           (param $start (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $end   (ref eq)) ;; exact-nonnegative-integer? (optional, default = (bytes-length bstr))
           (result       (ref eq))
           (call $peek-bytes!/who
                 (global.get $symbol:peek-bytes!)
                 (local.get $bstr)
                 (local.get $skip)
                 (local.get $in)
                 (local.get $start)
                 (local.get $end)
                 (global.get $false)))

     (func $peek-bytes-avail!/who
           (param $who  (ref eq))
           (param $prim (ref $PrimitiveProcedure))
           (param $bstr (ref eq)) ;; bytes?
           (param $rest (ref eq)) ;; remaining arguments as a list
           (result      (ref eq))

           (local $args     (ref eq))
           (local $node     (ref $Pair))
           (local $arg      (ref eq))
           (local $count    i32)
           (local $skip     (ref eq))
           (local $progress (ref eq))
           (local $in       (ref eq))
           (local $start    (ref eq))
           (local $end      (ref eq))

           ;; Initialize optional arguments to "missing"
           (local.set $skip     (global.get $missing))
           (local.set $progress (global.get $missing))
           (local.set $in       (global.get $missing))
           (local.set $start    (global.get $missing))
           (local.set $end      (global.get $missing))

           ;; Decode rest arguments (skip, progress, in, start, end)
           (local.set $args  (local.get $rest))
           (local.set $count (i32.const 0))
           (block $done
                  (loop $loop
                        (if (ref.eq (local.get $args) (global.get $null))
                            (then (br $done)))
                        (local.set $node (ref.cast (ref $Pair) (local.get $args)))
                        (local.set $arg  (struct.get $Pair $a (local.get $node)))
                        (local.set $args (struct.get $Pair $d (local.get $node)))
                        (local.set $count (i32.add (local.get $count) (i32.const 1)))
                        (if (i32.gt_u (local.get $count) (i32.const 5))
                            (then (call $primitive-invoke:raise-arity-error
                                        (local.get $prim)
                                        (local.get $count))
                                  (unreachable)))
                        (if (i32.eq (local.get $count) (i32.const 1))
                            (then (local.set $skip (local.get $arg)))
                            (else
                             (if (i32.eq (local.get $count) (i32.const 2))
                                 (then (local.set $progress (local.get $arg)))
                                 (else
                                  (if (i32.eq (local.get $count) (i32.const 3))
                                      (then (local.set $in (local.get $arg)))
                                      (else
                                       (if (i32.eq (local.get $count) (i32.const 4))
                                           (then (local.set $start (local.get $arg)))
                                           (else (local.set $end (local.get $arg))))))))))
                        (br $loop)))

           ;; Require the skip argument
           (if (ref.eq (local.get $skip) (global.get $missing))
               (then (call $primitive-invoke:raise-arity-error
                           (local.get $prim)
                           (local.get $count))
                     (unreachable)))

           (if (ref.eq (local.get $progress) (global.get $missing))
               (then (local.set $progress (global.get $false))))

           (call $peek-bytes!/who
                 (local.get $who)
                 (local.get $bstr)
                 (local.get $skip)
                 (local.get $in)
                 (local.get $start)
                 (local.get $end)
                 (local.get $progress)))

     (func $peek-bytes-avail! (type $Prim>=1)
           (param $bstr (ref eq))
           (param $rest (ref eq))
           (result      (ref eq))

           (call $peek-bytes-avail!/who
                 (global.get $symbol:peek-bytes-avail!)
                 (ref.cast (ref $PrimitiveProcedure)
                           (global.get $prim:peek-bytes-avail!))
                 (local.get $bstr)
                 (local.get $rest)))

     (func $peek-bytes-avail!* (type $Prim>=1)
           (param $bstr (ref eq))
           (param $rest (ref eq))
           (result      (ref eq))

           (call $peek-bytes-avail!/who
                 (global.get $symbol:peek-bytes-avail!*)
                 (ref.cast (ref $PrimitiveProcedure)
                           (global.get $prim:peek-bytes-avail!*))
                 (local.get $bstr)
                 (local.get $rest))))))

;; port-peek-string-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate string peek helpers.
(define port-peek-string-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-peek-string-runtime-only-helpers
   (list
    ;; peek-string!/who : symbol? string? exact-nonnegative-integer? input-port? exact-nonnegative-integer? exact-nonnegative-integer? -> (or/c exact-nonnegative-integer? eof-object?)
    ;;   Decode from a byte offset into the requested destination range without consuming input.
    '(func $peek-string!/who
           (param $who   (ref eq)) ;; symbol?
           (param $str   (ref eq)) ;; string?
           (param $skip  (ref eq)) ;; exact-nonnegative-integer?
           (param $in    (ref eq)) ;; input-port?                (optional, default = (current-input-port))
           (param $start (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $end   (ref eq)) ;; exact-nonnegative-integer? (optional, default = (string-length str))
           (result       (ref eq))

           (local $s            (ref $String))
           (local $arr          (ref $I32Array))
           (local $len          i32)
           (local $from         i32)
           (local $to           i32)
           (local $count        i32)
           (local $skip-count   i32)
           (local $port (ref $InputPort))
           (local $written i32)
           (local $cp i32)
           (local $width i32)

           ;; --- Validate string argument ---
           (if (i32.eqz (ref.test (ref $String) (local.get $str)))
               (then (call $raise-argument-error1
                           (local.get $who)
                           (global.get $string:string?)
                           (local.get $str))
                     (unreachable)))
           (local.set $s (ref.cast (ref $String) (local.get $str)))
           (local.set $arr (struct.get $String $codepoints (local.get $s)))
           (local.set $len (call $i32array-length (local.get $arr)))

           ;; --- Decode skip amount ---
           (local.set $skip-count
                      (call $exact-nonnegative-integer->i32/saturating
                            (local.get $skip)))
           (if (i32.lt_s (local.get $skip-count) (i32.const 0))
               (then (call $raise-port-range-index-expected
                           (local.get $who)
                           (local.get $skip))))

           ;; --- Determine input port ---
           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           (local.set $port (call $resolve-input-port/who (local.get $who) (local.get $in)))

           ;; --- Decode optional start index ---
           (if (ref.eq (local.get $start) (global.get $missing))
               (then (local.set $from (i32.const 0)))
               (else
                (local.set $from
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $start)))
                (if (i32.lt_s (local.get $from) (i32.const 0))
                    (then (call $raise-port-range-index-expected
                                (local.get $who)
                                (local.get $start))))))
           ;; --- Decode optional end index ---
           (if (ref.eq (local.get $end) (global.get $missing))
               (then (local.set $to (local.get $len)))
               (else
                (local.set $to
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $end)))
                (if (i32.lt_s (local.get $to) (i32.const 0))
                    (then (call $raise-port-range-index-expected
                                (local.get $who)
                                (local.get $end))))))
           ;; --- Bounds checks ---
           (if (i32.gt_u (local.get $from) (local.get $to))
               (then (call $raise-bad-string-range
                           (local.get $who)
                           (local.get $str)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))
           (if (i32.gt_u (local.get $to) (local.get $len))
               (then (call $raise-bad-string-range
                           (local.get $who)
                           (local.get $str)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))

           (local.set $count (i32.sub (local.get $to) (local.get $from)))
           (if (i32.eqz (local.get $count))
               (then (return (ref.i31 (i32.const 0)))))

           (call $check-input-port-open (local.get $port) (local.get $who))
           (block $done
                  (loop $loop
                        (br_if $done (i32.ge_u (local.get $written) (local.get $count)))
                        (call $peek-next-codepoint (local.get $port) (local.get $skip-count))
                        (local.set $width)
                        (local.set $cp)
                        (br_if $done (i32.eq (local.get $cp) (i32.const -1)))
                        (if (i32.eq (local.get $cp) (i32.const -2))
                            (then (return (global.get $false))))
                        (call $i32array-set! (local.get $arr)
                              (i32.add (local.get $from) (local.get $written))
                              (local.get $cp))
                        (local.set $skip-count (i32.add (local.get $skip-count) (local.get $width)))
                        (local.set $written (i32.add (local.get $written) (i32.const 1)))
                        (br $loop)))
           (if (i32.eqz (local.get $written))
               (then (return (global.get $eof))))
           (ref.i31 (i32.shl (local.get $written) (i32.const 1))))

    '(func $peek-string! (type $Prim25)
           (param $str   (ref eq)) ;; string?
           (param $skip  (ref eq)) ;; exact-nonnegative-integer?
           (param $in    (ref eq)) ;; input-port?                (optional, default = (current-input-port))
           (param $start (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $end   (ref eq)) ;; exact-nonnegative-integer? (optional, default = (string-length str))
           (result       (ref eq))
           (call $peek-string!/who
                 (global.get $symbol:peek-string!)
                 (local.get $str)
                 (local.get $skip)
                 (local.get $in)
                 (local.get $start)
                 (local.get $end))))))

;; port-peek-single-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate single byte/character peek helpers.
(define port-peek-single-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-peek-single-runtime-only-helpers
   (list
    ;; peek-byte/offset : input-port? i32 -> (or/c byte? eof-object? #f)
    ;;   Peek a validated byte offset on an open concrete input port.
    '(func $peek-byte/offset
           (param $port (ref $InputPort)) ;; input port
           (param $skip i32)              ;; byte offset
           (result      (ref eq))
           (local $offset i32)
           (local $idx i32)

           (if (ref.test (ref $CustomInputPort) (local.get $port))
               (then (return_call $peek-byte/custom
                                  (ref.cast (ref $CustomInputPort) (local.get $port))
                                  (local.get $skip))))
           (local.set $idx (struct.get $InputPort $idx (local.get $port)))
           (if (i32.ge_u (local.get $skip)
                         (i32.sub (struct.get $InputPort $len (local.get $port)) (local.get $idx)))
               (then (return (global.get $eof))))
           (local.set $offset (i32.add (local.get $idx) (local.get $skip)))
           (ref.i31
            (i32.shl (array.get_u $I8Array
                                  (struct.get $Bytes $bs (struct.get $InputPort $bytes (local.get $port)))
                                  (local.get $offset))
                     (i32.const 1))))

    ;; peek-next-codepoint : input-port? i32 -> (values i32 i32)
    ;;   Decode one scalar and its byte width without reading from the port.
    ;;   Report -1 for EOF and -2 when the source has no immediate result.
    '(func $peek-next-codepoint
           (param $port (ref $InputPort)) ;; input port
           (param $skip i32)              ;; byte offset
           (result i32 i32)
           (local $value (ref eq))
           (local $byte i32)
           (local $need i32)
           (local $width i32)
           (local $cp i32)
           (local $i i32)

           (local.set $value (call $peek-byte/offset (local.get $port) (local.get $skip)))
           (if (ref.eq (local.get $value) (global.get $eof))
               (then (return (i32.const -1) (i32.const 0))))
           (if (ref.eq (local.get $value) (global.get $false))
               (then (return (i32.const -2) (i32.const 0))))
           (local.set $byte (i32.shr_u (i31.get_u (ref.cast (ref i31) (local.get $value))) (i32.const 1)))
           (if (i32.lt_u (local.get $byte) (i32.const #x80))
               (then (return (local.get $byte) (i32.const 1))))

           (call $bytes->string/utf-8:determine-utf-8-sequence (local.get $byte))
           (local.set $cp)
           (local.set $need)
           (block $invalid
                  (br_if $invalid (i32.lt_s (local.get $need) (i32.const 0)))
                  (local.set $width (i32.add (local.get $need) (i32.const 1)))
                  (local.set $i (i32.const 1))
                  (block $complete
                         (loop $continuations
                               (br_if $complete (i32.eq (local.get $i) (local.get $width)))
                               (local.set $value
                                          (call $peek-byte/offset
                                                (local.get $port)
                                                (i32.add (local.get $skip) (local.get $i))))
                               (br_if $invalid (ref.eq (local.get $value) (global.get $eof)))
                               (if (ref.eq (local.get $value) (global.get $false))
                                   (then (return (i32.const -2) (i32.const 0))))
                               (local.set $byte
                                          (i32.shr_u (i31.get_u (ref.cast (ref i31) (local.get $value)))
                                                     (i32.const 1)))
                               (br_if $invalid (i32.ne (i32.and (local.get $byte) (i32.const #xC0))
                                                       (i32.const #x80)))
                               (local.set $cp (i32.or (i32.shl (local.get $cp) (i32.const 6))
                                                      (i32.and (local.get $byte) (i32.const #x3F))))
                               (local.set $i (i32.add (local.get $i) (i32.const 1)))
                               (br $continuations)))
                  (br_if $invalid (i32.eqz (call $valid-utf8-scalar?/i32 (local.get $cp) (local.get $need))))
                  (return (local.get $cp) (local.get $width)))
           (i32.const #xFFFD)
           (i32.const 1))

    '(func $peek-byte (type $Prim02)
           (param $in   (ref eq)) ;; optional input-port?, default = (current-input-port)
           (param $skip (ref eq)) ;; optional exact-nonnegative-integer?, default = 0
           (result      (ref eq))
           (local $port (ref $InputPort))
           (local $offset i32)

           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port (global.get $missing)))))
           (if (i32.eqz (ref.eq (local.get $skip) (global.get $missing)))
               (then (local.set $offset (call $exact-nonnegative-integer->i32/saturating (local.get $skip)))
                     (if (i32.lt_s (local.get $offset) (i32.const 0))
                         (then (call $raise-port-bytes-index-expected
                                     (global.get $symbol:peek-byte) (local.get $skip))))))
           (local.set $port (call $resolve-input-port/who (global.get $symbol:peek-byte) (local.get $in)))
           (call $check-input-port-open (local.get $port) (global.get $symbol:peek-byte))
           (return_call $peek-byte/offset (local.get $port) (local.get $offset)))

    `(func $peek-char (type $Prim02)
           (param $in   (ref eq)) ;; optional input-port?, default = (current-input-port)
           (param $skip (ref eq)) ;; optional exact-nonnegative-integer?, default = 0
           (result      (ref eq))
           (local $port (ref $InputPort))
           (local $offset i32)
           (local $cp i32)

           ,@(ascii-character-input #t)

           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port (global.get $missing)))))
           (local.set $port (call $resolve-input-port/who (global.get $symbol:peek-char) (local.get $in)))
           (if (i32.eqz (ref.eq (local.get $skip) (global.get $missing)))
               (then (local.set $offset (call $exact-nonnegative-integer->i32/saturating (local.get $skip)))
                     (if (i32.lt_s (local.get $offset) (i32.const 0))
                         (then (call $raise-port-range-index-expected
                                     (global.get $symbol:peek-char) (local.get $skip))))))
           (call $check-input-port-open (local.get $port) (global.get $symbol:peek-char))
           (call $peek-next-codepoint (local.get $port) (local.get $offset))
           (drop)
           (local.set $cp)
           (if (i32.eq (local.get $cp) (i32.const -1))
               (then (return (global.get $eof))))
           (if (i32.eq (local.get $cp) (i32.const -2))
               (then (return (global.get $false))))
           (ref.i31 (i32.or (i32.shl (local.get $cp) (i32.const ,char-shift))
                            (i32.const ,char-tag))))

    '(func $check-peek-progress-evt/who
           (param $who          (ref eq))
           (param $progress-evt (ref eq))

           (if (ref.eq (local.get $progress-evt) (global.get $missing))
               (then)
               (else
                (if (i32.and (i32.eqz (ref.eq (local.get $progress-evt) (global.get $false)))
                             (ref.eq (call $evt? (local.get $progress-evt)) (global.get $false)))
                    (then (call $raise-argument-error1
                                (local.get $who)
                                (global.get $string:evt-or-false-contract)
                                (local.get $progress-evt))
                          (unreachable))))))

    '(func $check-peek-special-wrap/who
           (param $who          (ref eq))
           (param $special-wrap (ref eq))

           (if (ref.eq (local.get $special-wrap) (global.get $missing))
               (then)
               (else
                (if (ref.eq (local.get $special-wrap) (global.get $false))
                    (then)
                    (else
                     (if (ref.eq (local.get $special-wrap) (global.get $symbol:special))
                         (then)
                         (else
                          (drop (call $check-procedure-arity/who
                                      (local.get $who)
                                      (global.get $string:peek-special-wrap-contract)
                                      (local.get $special-wrap)
                                      (i32.const 1))))))))))

    ;; peek-byte-or-special : [input-port?] [exact-nonnegative-integer?] [evt-or-false?] [special-wrap/c] [any/c] -> (or/c byte? eof-object? any/c)
    ;;   Peek a byte and honor a progress event, returning zero if it cancels the peek.
    '(func $peek-byte-or-special (type $Prim5)
           (param $in           (ref eq)) ;; optional input-port?, default = (current-input-port)
           (param $skip         (ref eq)) ;; optional exact-nonnegative-integer?, default = 0
           (param $progress-evt (ref eq)) ;; optional evt-or-false?, default = #f
           (param $special-wrap (ref eq)) ;; optional procedure-or-false-or-special?, validated but ignored until special values exist
           (param $source-name  (ref eq)) ;; optional any/c, passed to special producers in full Racket
           (result              (ref eq))
           (local $buffer (ref $Bytes))
           (local $count (ref eq))

           (if (i32.and (i32.eqz (ref.eq (local.get $in) (global.get $missing)))
                        (i32.eqz (call $input-port-like?/i32 (local.get $in))))
               (then (call $raise-argument-error1
                           (global.get $symbol:peek-byte-or-special)
                           (global.get $string:input-port?)
                           (local.get $in))
                     (unreachable)))
           (if (i32.and (i32.eqz (ref.eq (local.get $skip) (global.get $missing)))
                        (ref.eq (call $exact-nonnegative-integer? (local.get $skip))
                                (global.get $false)))
               (then (call $raise-port-bytes-index-expected
                           (global.get $symbol:peek-byte-or-special)
                           (local.get $skip))))
           (call $check-peek-progress-evt/who
                 (global.get $symbol:peek-byte-or-special)
                 (local.get $progress-evt))
           (call $check-peek-special-wrap/who
                 (global.get $symbol:peek-byte-or-special)
                 (local.get $special-wrap))
           (if (i32.or (ref.eq (local.get $progress-evt) (global.get $false))
                       (ref.eq (local.get $progress-evt) (global.get $missing)))
               (then (return_call $peek-byte (local.get $in) (local.get $skip))))
           (if (ref.eq (local.get $skip) (global.get $missing))
               (then (local.set $skip (ref.i31 (i32.const 0)))))
           (local.set $buffer
                      (struct.new $Bytes (i32.const 0) (i32.const 0)
                                  (array.new_fixed $I8Array 1 (i32.const 0))))
           (local.set $count
                      (call $peek-bytes!/who
                            (global.get $symbol:peek-byte-or-special)
                            (local.get $buffer) (local.get $skip) (local.get $in)
                            (global.get $missing) (global.get $missing) (local.get $progress-evt)))
           (if (ref.eq (local.get $count) (ref.i31 (i32.const 2)))
               (then (return (ref.i31
                              (i32.shl (array.get_u $I8Array
                                                     (struct.get $Bytes $bs (local.get $buffer))
                                                     (i32.const 0))
                                       (i32.const 1))))))
           (local.get $count))

    ;; peek-char-or-special : [input-port?] [exact-nonnegative-integer?] [special-wrap/c] [any/c] -> (or/c char? eof-object? any/c)
    ;;   Bootstrap implementation: special values are not modeled yet.
    '(func $peek-char-or-special (type $Prim4)
           (param $in           (ref eq)) ;; optional input-port?, default = (current-input-port)
           (param $skip         (ref eq)) ;; optional exact-nonnegative-integer?, default = 0
           (param $special-wrap (ref eq)) ;; optional procedure-or-false-or-special?, validated but ignored until special values exist
           (param $source-name  (ref eq)) ;; optional any/c, passed to special producers in full Racket
           (result              (ref eq))

           ;; The reader peeks at offset zero with the 'special sentinel.
           ;; These tests establish all three contracts. peek-char checks closed ports.
           (if (i32.and (ref.test (ref $InputStringPort) (local.get $in))
                        (i32.and (ref.eq (local.get $skip) (ref.i31 (i32.const 0)))
                                 (ref.eq (local.get $special-wrap) (global.get $symbol:special))))
               (then (return_call $peek-char (local.get $in) (local.get $skip))))

           (if (i32.and (i32.eqz (ref.eq (local.get $in) (global.get $missing)))
                        (i32.eqz (call $input-port-like?/i32 (local.get $in))))
               (then (call $raise-argument-error1
                           (global.get $symbol:peek-char-or-special)
                           (global.get $string:input-port?)
                           (local.get $in))
                     (unreachable)))
           (if (i32.and (i32.eqz (ref.eq (local.get $skip) (global.get $missing)))
                        (ref.eq (call $exact-nonnegative-integer? (local.get $skip))
                                (global.get $false)))
               (then (call $raise-port-range-index-expected
                           (global.get $symbol:peek-char-or-special)
                           (local.get $skip))))
           (call $check-peek-special-wrap/who
                 (global.get $symbol:peek-char-or-special)
                 (local.get $special-wrap))
           (call $peek-char (local.get $in) (local.get $skip))))))

;; port-peek-wrapper-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate high-level byte/string peek allocation wrappers.
(define port-peek-wrapper-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-peek-wrapper-runtime-only-helpers
   '(
     ;; Like Racket's peek-bytes, but currently only string ports are supported.
     ;; The optional skip argument defaults to 0.
     (func $peek-bytes (type $Prim23)
           (param $amt  (ref eq)) ;; exact-nonnegative-integer?
           (param $skip (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $in   (ref eq)) ;; input-port?                (optional, default = (current-input-port))
           (result      (ref eq))

           (local $count     i32)
           (local $skip-arg  (ref eq))
           (local $skip-val  i32)
           (local $buf       (ref $Bytes))
           (local $res       (ref eq))
           (local $peeked    i32)
           (local $arr       (ref $I8Array))
           (local $new-arr   (ref $I8Array))

           ;; --- Decode amount ---
           (local.set $count
                      (call $bytes-length/i32/who
                            (global.get $symbol:peek-bytes)
                            (local.get $amt)))

           ;; --- Decode optional skip amount ---
           (local.set $skip-arg (ref.i31 (i32.const 0)))
           (local.set $skip-val (i32.const 0))
           (if (ref.eq (local.get $skip) (global.get $missing))
               (then)
               (else
                (local.set $skip-val
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $skip)))
                (if (i32.lt_s (local.get $skip-val) (i32.const 0))
                    (then (call $raise-port-bytes-index-expected
                                (global.get $symbol:peek-bytes)
                                (local.get $skip))))
                (local.set $skip-arg (local.get $skip))))

           ;; --- Determine input port ---
           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           (local.set $in (call $resolve-input-port/who (global.get $symbol:peek-bytes) (local.get $in)))

           ;; --- Handle zero-length peek ---
           (if (i32.eqz (local.get $count))
               (then (return (global.get $bytes:empty))))

           ;; --- Allocate destination buffer ---
           (local.set $buf
                      (ref.cast (ref $Bytes)
                                (call $make-bytes
                                      (ref.i31 (i32.shl (local.get $count) (i32.const 1)))
                                      (global.get $missing))))

           ;; --- Fill buffer using peek-bytes! ---
           (local.set $res
                      (call $peek-bytes!/who
                            (global.get $symbol:peek-bytes)
                            (local.get $buf)
                            (local.get $skip-arg)
                            (local.get $in)
                            (global.get $missing)
                            (global.get $missing)
                            (global.get $false)))

           ;; Propagate failure conditions
           (if (ref.eq (local.get $res) (global.get $false))
               (then (return (global.get $false))))
           (if (ref.eq (local.get $res) (global.get $eof))
               (then (return (global.get $eof))))

           (if (i32.eqz (ref.test (ref i31) (local.get $res)))
               (then (return (global.get $false))))
           (local.set $peeked (i31.get_u (ref.cast (ref i31) (local.get $res))))
           (if (i32.ne (i32.and (local.get $peeked) (i32.const 1)) (i32.const 0))
               (then (return (global.get $false))))
           (local.set $peeked (i32.shr_u (local.get $peeked) (i32.const 1)))
           ;; When no characters were peeked, signal EOF
           (if (i32.eqz (local.get $peeked))
               (then (return (global.get $eof))))

           ;; Shrink buffer on partial peek
           (if (i32.lt_u (local.get $peeked) (local.get $count))
               (then (local.set $arr (struct.get $Bytes $bs (local.get $buf)))
                     (local.set $new-arr
                                (call $i8array-copy
                                      (local.get $arr)
                                      (i32.const 0)
                                      (local.get $peeked)))
                     (struct.set $Bytes $bs (local.get $buf) (local.get $new-arr))))

           (local.get $buf))

     ;; Decode characters from a byte offset without consuming the port.
     ;; The optional skip argument defaults to 0.
     (func $peek-string (type $Prim23)
           (param $amt  (ref eq)) ;; exact-nonnegative-integer?
           (param $skip (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $in   (ref eq)) ;; input-port?                (optional, default = (current-input-port))
           (result      (ref eq))

           (local $count     i32)
           (local $skip-arg  (ref eq))
           (local $skip-val  i32)
           (local $buf       (ref $String))
           (local $res       (ref eq))
           (local $peeked    i32)
           (local $arr       (ref $I32Array))
           (local $new-arr   (ref $I32Array))

           ;; --- Decode amount ---
           (local.set $count
                      (call $string-length/i32/who
                            (global.get $symbol:peek-string)
                            (local.get $amt)
                            (global.get $string:exact-nonnegative-integer?)))

           ;; --- Decode optional skip amount ---
           (local.set $skip-arg (ref.i31 (i32.const 0)))
           (local.set $skip-val (i32.const 0))
           (if (ref.eq (local.get $skip) (global.get $missing))
               (then)
               (else
                (local.set $skip-val
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $skip)))
                (if (i32.lt_s (local.get $skip-val) (i32.const 0))
                    (then (call $raise-port-range-index-expected
                                (global.get $symbol:peek-string)
                                (local.get $skip))))
                (local.set $skip-arg (local.get $skip))))

           ;; --- Determine input port ---
           (if (ref.eq (local.get $in) (global.get $missing))
               (then (local.set $in (call $current-input-port
                                          (global.get $missing)))))
           (local.set $in (call $resolve-input-port/who (global.get $symbol:peek-string) (local.get $in)))

           ;; --- Handle zero-length peek ---
           (if (i32.eqz (local.get $count))
               (then (return (global.get $string:empty))))

           ;; --- Allocate destination string ---
           (local.set $buf (call $make-string/checked (local.get $count) (i32.const 0)))

           ;; --- Fill buffer using peek-string! ---
           (local.set $res
                      (call $peek-string!/who
                            (global.get $symbol:peek-string)
                            (local.get $buf)
                            (local.get $skip-arg)
                            (local.get $in)
                            (global.get $missing)
                            (global.get $missing)))

           ;; Propagate failure conditions
           (if (ref.eq (local.get $res) (global.get $false))
               (then (return (global.get $false))))
           (if (ref.eq (local.get $res) (global.get $eof))
               (then (return (global.get $eof))))

           (if (i32.eqz (ref.test (ref i31) (local.get $res)))
               (then (return (global.get $false))))
           (local.set $peeked (i31.get_u (ref.cast (ref i31) (local.get $res))))
           (if (i32.ne (i32.and (local.get $peeked) (i32.const 1)) (i32.const 0))
               (then (return (global.get $false))))
           (local.set $peeked (i32.shr_u (local.get $peeked) (i32.const 1)))

           ;; Return EOF when no characters were peeked.
           (if (i32.eqz (local.get $peeked))
               (then (return (global.get $eof))))

           (local.set $arr (struct.get $String $codepoints (local.get $buf)))


           ;; Shrink buffer on partial peek
           (if (i32.lt_u (local.get $peeked) (local.get $count))
               (then (local.set $new-arr
                                (call $i32array-copy
                                      (local.get $arr)
                                      (i32.const 0)
                                      (local.get $peeked)))
                     (struct.set $String $codepoints (local.get $buf) (local.get $new-arr))))

           (struct.set $String $hash (local.get $buf) (i32.const 0))

           (local.get $buf)))))

;; port-byte-char-output-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate byte/character display output helpers.
(define port-byte-char-output-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-byte-char-output-runtime-only-helpers
   (list
    ;; write-byte/custom : custom-output-port? byte-as-i32 -> void? or #f
    ;;   Complete one byte write through a custom output port.
    `(func $write-byte/custom
           (param $port (ref $CustomOutputPort)) ;; custom-output-port?
           (param $byte i32)                     ;; unboxed byte
           (result (ref eq))

           (local $writer (ref eq))
           (local $result (ref eq))

           (local.set $writer (call $custom-output-port-writer (local.get $port)))
           (if (ref.test (ref $OutputPort) (local.get $writer))
               (then
                (local.set $result
                           (call $write-byte
                                 (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                                 (local.get $writer)))
                (if (i32.eqz (ref.eq (local.get $result) (global.get $void)))
                    (then (return (local.get $result)))))
               (else
                (local.set $result
                           (call $invoke-custom-output-port-writer
                                 (ref.cast (ref $Procedure) (local.get $writer))
                                 (struct.new $Bytes
                                             (i32.const 0) ;; hash
                                             (i32.const 1) ;; immutable
                                             (array.new_fixed $I8Array 1 (local.get $byte)))
                                 (i32.const 0)
                                 (i32.const 1)))
                (if (i32.eqz (ref.eq (local.get $result) ,(Imm 1)))
                    (then
                     (call $raise-custom-output-write-result
                           (global.get $symbol:write-byte)
                           (global.get $string:write-byte:custom-write-count)
                           (local.get $result))
                     (unreachable)))))
           (struct.set $CustomOutputPort $idx
                       (local.get $port)
                       (i32.add (struct.get $CustomOutputPort $idx (local.get $port))
                                (i32.const 1)))
           (global.get $void))

    '(func $write-byte (type $Prim12)
           (param $byte (ref eq))
           (param $out  (ref eq)) ;; optional output-port?, default = current-output-port
           (result      (ref eq))
           (local $width i32)
           (local $left i32)
           (local $accum i32)

           (local $b         i32)
           (local $sp        (ref null $OutputStringPort))
           (local $bs        (ref eq))
           (local $idx       i32)
           (local $loc       (ref $Location))



           (local $old-len   i32)
           (local $new-len   i32)
           (local $new-bytes (ref $I8Array))
           ;; 1. Cast byte to i31 and extract i32
           (if (ref.eq (call $byte? (local.get $byte)) (global.get $false))
               (then (call $raise-argument-error1
                           (global.get $symbol:write-byte)
                           (global.get $string:byte?)
                           (local.get $byte))))
           (local.set $b (i32.shr_u (i31.get_u (ref.cast (ref i31) (local.get $byte)))
                                     (i32.const 1)))
           ;; 2. Resolve and dispatch to the output port.
           (if (ref.eq (local.get $out) (global.get $missing))
               (then (local.set $out (call $current-output-port
                                           (global.get $missing)))))
           (local.set $out (call $resolve-output-port/who (global.get $symbol:write-byte) (local.get $out)))
           (if (ref.test (ref $CustomOutputPort) (local.get $out))
               (then (return_call $write-byte/custom
                                  (ref.cast (ref $CustomOutputPort) (local.get $out))
                                  (local.get $b))))
           (if (ref.test (ref $OutputStringPort) (local.get $out))
               (then (local.set $sp (ref.cast (ref $OutputStringPort) (local.get $out))))
               (else (return (global.get $false))))
           (if (struct.get $OutputStringPort $closed (local.get $sp))
               (then (call $raise-output-port-closed
                           (global.get $string:write-byte:output-port-closed))
                     (unreachable)))
           (local.set $loc (struct.get $OutputStringPort $loc (local.get $sp)))
           (local.set $idx (struct.get $OutputStringPort $idx   (local.get $sp)))
           (if (ref.eq (local.get $sp) (global.get $discard-output-port-value))
               (then
                (if (ref.eq (struct.get $Location $line (local.get $loc)) (global.get $false))
                    (then (call $advance-discard-output-port
                                (ref.as_non_null (local.get $sp))
                                (i32.const 1)
                                (global.get $string:write-byte:output-port-closed))
                          (return (global.get $void)))))
               (else
                (local.set $bs (struct.get $OutputStringPort $bytes (local.get $sp)))
                (local.set $old-len (struct.get $OutputStringPort $len (local.get $sp)))
                (if (i32.eq (local.get $idx) (local.get $old-len))
                    (then (local.set $new-len (i32.shl (local.get $old-len) (i32.const 1)))
                          (local.set $new-bytes
                                     (call $i8array-extend
                                           (struct.get $Bytes $bs (ref.cast (ref $Bytes) (local.get $bs)))
                                           (local.get $new-len)
                                           (i32.const 0)))
                          (struct.set $OutputStringPort $bytes (local.get $sp)
                                      (struct.new $Bytes (i32.const 0) (i32.const 0) (local.get $new-bytes)))
                          (struct.set $OutputStringPort $len (local.get $sp) (local.get $new-len))
                          (local.set $bs (struct.get $OutputStringPort $bytes (local.get $sp)))))
                (call $i8array-set!
                      (struct.get $Bytes $bs (ref.cast (ref $Bytes) (local.get $bs)))
                      (local.get $idx)
                      (local.get $b))))
           (struct.set $OutputStringPort $idx (local.get $sp)
                       (i32.add (local.get $idx) (i32.const 1)))
           (call $advance-port-location
                 (struct.get $OutputStringPort $loc (local.get $sp))
                 (local.get $b)
                 (struct.get $OutputStringPort $utf8-len (local.get $sp))
                 (struct.get $OutputStringPort $utf8-left (local.get $sp))
                 (struct.get $OutputStringPort $utf8-accum (local.get $sp)))
           (local.set $accum)
           (local.set $left)
           (local.set $width)
           (struct.set $OutputStringPort $utf8-len (local.get $sp) (local.get $width))
           (struct.set $OutputStringPort $utf8-left (local.get $sp) (local.get $left))
           (struct.set $OutputStringPort $utf8-accum (local.get $sp) (local.get $accum))
           ;; 10. Return void
           (global.get $void))

    '(func $write-char (type $Prim12)
           (param $char (ref eq)) ;; character?
           (param $out  (ref eq)) ;; optional output-port?, default = (current-output-port)
           (result      (ref eq))

           (local $cp   i32)
           (local $byte i32)
           (local $res  (ref eq))

           (if (ref.eq (local.get $out) (global.get $missing))
               (then (local.set $out (call $current-output-port
                                           (global.get $missing)))))
           ;; Decode the character argument to a Unicode scalar value.
           (if (ref.eq (call $char? (local.get $char)) (global.get $false))
               (then (call $raise-argument-error1
                           (global.get $symbol:write-char)
                           (global.get $string:char?)
                           (local.get $char))))
           (if (i32.eqz (call $output-port-like?/i32 (local.get $out)))
               (then (call $raise-argument-error1
                           (global.get $symbol:write-char)
                           (global.get $string:output-port?)
                           (local.get $out))))
           (local.set $cp (call $char->integer/i32 (local.get $char)))

           ;; Fast path for ASCII characters (1-byte UTF-8 sequence).
           (if (i32.le_u (local.get $cp) (i32.const 0x7f))
               (then
                (local.set $byte (local.get $cp))
                (local.set $res
                           (call $write-byte
                                 (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                                 (local.get $out)))
                (if (ref.eq (local.get $res) (global.get $false))
                    (then (return (global.get $false))))
                (return (global.get $void))))

           ;; Two-byte UTF-8 sequence for U+0080 .. U+07FF.
           (if (i32.le_u (local.get $cp) (i32.const 0x7ff))
               (then
                (local.set $byte
                           (i32.or (i32.shr_u (local.get $cp) (i32.const 6))
                                   (i32.const 0xc0)))
                (local.set $res
                           (call $write-byte
                                 (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                                 (local.get $out)))
                (if (ref.eq (local.get $res) (global.get $false))
                    (then (return (global.get $false))))
                (local.set $byte
                           (i32.or (i32.and (local.get $cp) (i32.const 0x3f))
                                   (i32.const 0x80)))
                (local.set $res
                           (call $write-byte
                                 (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                                 (local.get $out)))
                (if (ref.eq (local.get $res) (global.get $false))
                    (then (return (global.get $false))))
                (return (global.get $void))))

           ;; Three-byte UTF-8 sequence for U+0800 .. U+FFFF.
           (if (i32.le_u (local.get $cp) (i32.const 0xffff))
               (then
                (local.set $byte
                           (i32.or (i32.shr_u (local.get $cp) (i32.const 12))
                                   (i32.const 0xe0)))
                (local.set $res
                           (call $write-byte
                                 (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                                 (local.get $out)))
                (if (ref.eq (local.get $res) (global.get $false))
                    (then (return (global.get $false))))
                (local.set $byte
                           (i32.or (i32.and (i32.shr_u (local.get $cp) (i32.const 6))
                                            (i32.const 0x3f))
                                   (i32.const 0x80)))
                (local.set $res
                           (call $write-byte
                                 (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                                 (local.get $out)))
                (if (ref.eq (local.get $res) (global.get $false))
                    (then (return (global.get $false))))
                (local.set $byte
                           (i32.or (i32.and (local.get $cp) (i32.const 0x3f))
                                   (i32.const 0x80)))
                (local.set $res
                           (call $write-byte
                                 (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                                 (local.get $out)))
                (if (ref.eq (local.get $res) (global.get $false))
                    (then (return (global.get $false))))
                (return (global.get $void))))

           ;; Four-byte UTF-8 sequence for U+10000 .. U+10FFFF.
           (local.set $byte
                      (i32.or (i32.shr_u (local.get $cp) (i32.const 18))
                              (i32.const 0xf0)))
           (local.set $res
                      (call $write-byte
                            (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                            (local.get $out)))
           (if (ref.eq (local.get $res) (global.get $false))
               (then (return (global.get $false))))
           (local.set $byte
                      (i32.or (i32.and (i32.shr_u (local.get $cp) (i32.const 12))
                                       (i32.const 0x3f))
                              (i32.const 0x80)))
           (local.set $res
                      (call $write-byte
                            (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                            (local.get $out)))
           (if (ref.eq (local.get $res) (global.get $false))
               (then (return (global.get $false))))
           (local.set $byte
                      (i32.or (i32.and (i32.shr_u (local.get $cp) (i32.const 6))
                                       (i32.const 0x3f))
                              (i32.const 0x80)))
           (local.set $res
                      (call $write-byte
                            (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                            (local.get $out)))
           (if (ref.eq (local.get $res) (global.get $false))
               (then (return (global.get $false))))
           (local.set $byte
                      (i32.or (i32.and (local.get $cp) (i32.const 0x3f))
                              (i32.const 0x80)))
           (local.set $res
                      (call $write-byte
                            (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                            (local.get $out)))
           (if (ref.eq (local.get $res) (global.get $false))
               (then (return (global.get $false))))
           (return (global.get $void))

           ;; Should be unreachable because all cases return above.
           (global.get $void))

    `(func $newline (type $Prim01)
           (param $out (ref eq)) ;; optional output-port?, default = (current-output-port)
           (result     (ref eq))

           (local $res (ref eq))

           (if (ref.eq (local.get $out) (global.get $missing))
               (then (local.set $out (call $current-output-port
                                           (global.get $missing)))))
           (if (i32.eqz (call $output-port-like?/i32 (local.get $out)))
               (then (call $raise-argument-error1
                           (global.get $symbol:newline)
                           (global.get $string:output-port?)
                           (local.get $out))))

           ;; Delegate to write-char with the newline character.
           (call $write-char ,(Imm #\newline) (local.get $out)))

    ;; display : any/c [output-port?] -> void?
    ;;   Display a value using WebRacket's current display formatter.
    ;;   Optional output port defaults to (current-output-port).
    '(func $display (type $Prim12)
           (param $v   (ref eq)) ;; any/c
           (param $out (ref eq)) ;; output-port? (optional, default = (current-output-port))
           (result     (ref eq))

           (local $port (ref $OutputStringPort))
           (local $buf  (ref $I8Array))
           (local $idx  i32)

           (if (ref.eq (local.get $out) (global.get $missing))
               (then (local.set $out (call $current-output-port
                                           (global.get $missing)))))
           (if (i32.eqz (call $output-port-like?/i32 (local.get $out)))
               (then (call $raise-argument-error1
                           (global.get $symbol:display)
                           (global.get $string:output-port?)
                           (local.get $out))))
           ;; format/display decodes bytes as Latin-1 and write-string
           ;; encodes the result as UTF-8. Only ASCII survives unchanged.
           ;; Finish checking before writing, and retain snapshot semantics
           ;; for aliased buffers and ports that can invoke user code.
           (block $format
             (br_if $format (i32.eqz (ref.test (ref $Bytes) (local.get $v))))
             (br_if $format (i32.eqz (ref.test (ref $OutputStringPort) (local.get $out))))
             (br_if $format (ref.eq (local.get $out) (global.get $discard-output-port-value)))
             (local.set $port (ref.cast (ref $OutputStringPort) (local.get $out)))
             (br_if $format (struct.get $OutputStringPort $closed (local.get $port)))
             (local.set $buf (struct.get $Bytes $bs (ref.cast (ref $Bytes) (local.get $v))))
             (br_if $format
                    (ref.eq (local.get $buf)
                            (struct.get $Bytes $bs
                                        (struct.get $OutputStringPort $bytes (local.get $port)))))
             (block $ascii
               (loop $scan
                 (br_if $ascii (i32.ge_u (local.get $idx) (array.len (local.get $buf))))
                 (br_if $format (i32.ge_u (array.get_u $I8Array (local.get $buf) (local.get $idx))
                                           (i32.const 128)))
                 (local.set $idx (i32.add (local.get $idx) (i32.const 1)))
                 (br $scan)))
             (drop (call $write-bytes (local.get $v) (local.get $out)
                         (global.get $missing) (global.get $missing)))
             (return (global.get $void)))
           (drop (call $write-string
                       (call $format/display (local.get $v))
                       (local.get $out)
                       (global.get $missing)
                       (global.get $missing)))
           (global.get $void))

    ;; displayln : any/c [output-port?] -> void?
    ;;   Display a value followed by a newline.
    ;;   Optional output port defaults to (current-output-port).
    '(func $displayln (type $Prim12)
           (param $v   (ref eq)) ;; any/c
           (param $out (ref eq)) ;; output-port? (optional, default = (current-output-port))
           (result     (ref eq))

           (if (ref.eq (local.get $out) (global.get $missing))
               (then (local.set $out (call $current-output-port
                                           (global.get $missing)))))
           (if (i32.eqz (call $output-port-like?/i32 (local.get $out)))
               (then (call $raise-argument-error1
                           (global.get $symbol:displayln)
                           (global.get $string:output-port?)
                           (local.get $out))))
           (drop (call $display (local.get $v) (local.get $out)))
           (drop (call $newline (local.get $out)))
           (global.get $void)))))

;; port-byte-string-output-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate byte/string output delegation helpers.
(define port-byte-string-output-runtime-only-helpers
  (function-forms->runtime-helpers
   'port-byte-string-output-runtime-only-helpers
   '(
     ;; custom-output-port-writer : custom-output-port? -> (or/c output-port? procedure?)
     ;;   Check that the port is open and retrieve its writer.
     (func $custom-output-port-writer
           (param $port (ref $CustomOutputPort)) ;; custom-output-port?
           (result (ref eq))

           (if (struct.get $CustomOutputPort $closed (local.get $port))
               (then (call $raise-output-port-closed
                           (global.get $string:write-byte:output-port-closed))
                     (unreachable)))
           (struct.get $CustomOutputPort $write-proc (local.get $port)))

     ;; custom-output-write-slice : bytes? i32 i32 -> (values bytes? i32 i32)
     ;;   Supply an immutable slice with offsets into the returned byte string.
     (func $custom-output-write-slice
           (param $bstr (ref $Bytes))     ;; bytes?
           (param $from i32)              ;; start byte
           (param $to   i32)              ;; end byte
           (result (ref $Bytes) i32 i32)

           (if (i32.ne (struct.get $Bytes $immutable (local.get $bstr)) (i32.const 1))
               (then (local.set $bstr
                                (struct.new $Bytes
                                            (i32.const 0) ;; hash
                                            (i32.const 1) ;; immutable
                                            (call $i8array-copy
                                                  (struct.get $Bytes $bs (local.get $bstr))
                                                  (local.get $from)
                                                  (local.get $to))))
                     (local.set $to (i32.sub (local.get $to) (local.get $from)))
                     (local.set $from (i32.const 0))))
           (local.get $bstr)
           (local.get $from)
           (local.get $to))

     ;; invoke-custom-output-port-writer : procedure? bytes? i32 i32 -> any/c
     ;;   Complete a write callback and its chain of ready result events.
     (func $invoke-custom-output-port-writer
           (param $proc (ref $Procedure)) ;; five-argument write procedure
           (param $bstr (ref $Bytes))     ;; bytes?
           (param $from i32)              ;; start byte
           (param $to   i32)              ;; end byte
           (result (ref eq))
           (local $args (ref $Args))
           (local $result (ref eq))
           (local $next (ref null eq))

           (call $custom-output-write-slice (local.get $bstr) (local.get $from) (local.get $to))
           (local.set $to)
           (local.set $from)
           (local.set $bstr)
           (local.set $args (array.new_fixed $Args 5
                                             (local.get $bstr)
                                             (ref.i31 (i32.shl (local.get $from) (i32.const 1)))
                                             (ref.i31 (i32.shl (local.get $to)   (i32.const 1)))
                                             (global.get $false)
                                             (global.get $true)))
           (loop $retry
                 (local.set $result
                            (call $expect-one-value
                                  (call_ref $ProcedureInvoker
                                            (local.get $proc) (local.get $args)
                                            (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $proc))))))
                 (loop $events
                       (if (ref.eq (call $evt? (local.get $result)) (global.get $false))
                           (then (return (local.get $result))))
                       (local.set $next (call $sync-one (local.get $result) (i32.const 1)))
                       (if (ref.is_null (local.get $next))
                           (then (return (local.get $result))))
                       ;; A plain event that always yields itself cannot supply a byte count.
                       (if (i32.and (ref.eq (local.get $next) (local.get $result))
                                    (i32.eqz (ref.test (ref $HandleEvt) (local.get $result))))
                           (then (return (local.get $result))))
                       (local.set $result (call $expect-one-value (ref.as_non_null (local.get $next))))
                       (br_if $retry (ref.eq (local.get $result) (global.get $false)))
                       (br $events)))
           (unreachable))

     ;; raise-custom-output-write-result : symbol? string? any/c -> none
     ;;   Report a deferred write or an invalid byte count from a custom writer.
     (func $raise-custom-output-write-result
           (param $who      (ref eq)) ;; symbol?
           (param $expected (ref eq)) ;; string?
           (param $result   (ref eq)) ;; any/c

           ;; The custom port implementation only supports immediate writes.
           (if (i32.or (ref.eq (local.get $result) (global.get $false))
                       (ref.eq (call $evt? (local.get $result)) (global.get $true)))
               (then (call $raise
                           (call $exn:fail:unsupported/make
                                 (call $string-append/2
                                       (call $format/display (local.get $who))
                                       (global.get $string:custom-output-write:deferred-suffix))
                                 (call $current-continuation-marks (global.get $missing)))
                           (global.get $true))
                     (unreachable)))
           (call $raise-result-error (local.get $who) (local.get $expected) (local.get $result))
           (unreachable))

     ;; write-bytes/custom-once : custom-output-port? bytes? i32 i32 -> i32
     ;;   Offer a nonempty slice once and record the accepted count along the delegate chain.
     (func $write-bytes/custom-once
           (param $port (ref $CustomOutputPort)) ;; custom-output-port?
           (param $bstr (ref $Bytes))            ;; bytes?
           (param $from i32)                     ;; start byte
           (param $to   i32)                     ;; end byte
           (result i32)                         ;; positive byte count

           (local $writer (ref eq))
           (local $result (ref eq))
           (local $count  i32)

           (local.set $writer (call $custom-output-port-writer (local.get $port)))
           (if (ref.test (ref $CustomOutputPort) (local.get $writer))
               (then (local.set $count
                                (call $write-bytes/custom-once
                                      (ref.cast (ref $CustomOutputPort) (local.get $writer))
                                      (local.get $bstr)
                                      (local.get $from)
                                      (local.get $to))))
               (else
                (local.set $result
                           (if (result (ref eq)) (ref.test (ref $OutputPort) (local.get $writer))
                               (then (call $write-bytes
                                           (local.get $bstr)
                                           (local.get $writer)
                                           (ref.i31 (i32.shl (local.get $from) (i32.const 1)))
                                           (ref.i31 (i32.shl (local.get $to)   (i32.const 1)))))
                               (else (call $invoke-custom-output-port-writer
                                           (ref.cast (ref $Procedure) (local.get $writer))
                                           (local.get $bstr)
                                           (local.get $from)
                                           (local.get $to)))))
                (local.set $count (call $exact-nonnegative-integer->i32/saturating (local.get $result)))
                (if (i32.or (i32.le_s (local.get $count) (i32.const 0))
                            (i32.gt_u (local.get $count) (i32.sub (local.get $to) (local.get $from))))
                    (then (call $raise-custom-output-write-result
                                (global.get $symbol:write-bytes)
                                (global.get $string:write-bytes:custom-write-count)
                                (local.get $result))
                          (unreachable)))))
           (struct.set $CustomOutputPort $idx
                       (local.get $port)
                       (i32.add (struct.get $CustomOutputPort $idx (local.get $port))
                                (local.get $count)))
           (local.get $count))

     ;; write-bytes/custom : custom-output-port? bytes? i32 i32 -> exact-nonnegative-integer?
     ;;   Write the complete slice, retrying after partial progress.
     (func $write-bytes/custom
           (param $port (ref $CustomOutputPort)) ;; custom-output-port?
           (param $bstr (ref $Bytes))            ;; bytes?
           (param $from i32)                     ;; start byte
           (param $to   i32)                     ;; end byte
           (result (ref eq))                    ;; tagged byte count

           (local $start i32)

           (local.set $start (local.get $from))
           (block $done
                  (loop $write
                        (br_if $done (i32.eq (local.get $start) (local.get $to)))
                        (local.set $start
                                   (i32.add (local.get $start)
                                            (call $write-bytes/custom-once
                                                  (local.get $port)
                                                  (local.get $bstr)
                                                  (local.get $start)
                                                  (local.get $to))))
                        (br $write)))
           (ref.i31 (i32.shl (i32.sub (local.get $to) (local.get $from)) (i32.const 1))))

     ;; output-byte-range/who : symbol? bytes? any/c any/c any/c -> (values output-port? bytes? i32 i32)
     ;;   Check a write request and return the resolved port, buffer, and byte offsets.
     (func $output-byte-range/who
           (param $who   (ref eq)) ;; operation name
           (param $bstr  (ref eq)) ;; bytes?
           (param $out   (ref eq)) ;; optional output-port?, default = (current-output-port)
           (param $start (ref eq)) ;; optional first offset, default = 0
           (param $end   (ref eq)) ;; optional final offset, default = (bytes-length bstr)
           (result (ref $OutputPort) (ref $Bytes) i32 i32)
           (local $port (ref $OutputPort))
           (local $bs (ref $Bytes))
           (local $from i32)
           (local $to i32)
           (local $len i32)

           ;; --- Validate byte string argument ---
           (if (i32.eqz (ref.test (ref $Bytes) (local.get $bstr)))
               (then (call $raise-argument-error1
                           (local.get $who)
                           (global.get $string:bytes?)
                           (local.get $bstr))
                     (unreachable)))
           (local.set $bs  (ref.cast (ref $Bytes) (local.get $bstr)))
           (local.set $len (array.len (struct.get $Bytes $bs (local.get $bs))))
           ;; --- Determine output port ---
           (if (ref.eq (local.get $out) (global.get $missing))
               (then (local.set $out (call $current-output-port
                                           (global.get $missing)))))
           (local.set $port (ref.cast (ref $OutputPort)
                                      (call $resolve-output-port/who (local.get $who) (local.get $out))))
           ;; --- Decode optional start index ---
           (if (ref.eq (local.get $start) (global.get $missing))
               (then (local.set $from (i32.const 0)))
               (else
                (local.set $from
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $start)))
                (if (i32.lt_s (local.get $from) (i32.const 0))
                    (then (call $raise-port-bytes-index-expected
                                (local.get $who)
                                (local.get $start))))))
           ;; --- Decode optional end index ---
           (if (ref.eq (local.get $end) (global.get $missing))
               (then (local.set $to (local.get $len)))
               (else
                (local.set $to
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $end)))
                (if (i32.lt_s (local.get $to) (i32.const 0))
                    (then (call $raise-port-bytes-index-expected
                                (local.get $who)
                                (local.get $end))))))
           ;; --- Bounds checks ---
           (if (i32.gt_u (local.get $from) (local.get $to))
               (then (call $raise-bad-port-bytes-range
                           (local.get $who)
                           (local.get $bstr)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))
           (if (i32.gt_u (local.get $to) (local.get $len))
               (then (call $raise-bad-port-bytes-range
                           (local.get $who)
                           (local.get $bstr)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))

           (local.get $port)
           (local.get $bs)
           (local.get $from)
           (local.get $to))

     ;; make-port-write-evt : output-port? bytes? i32 i32 -> evt?
     ;;   Prepare a write event, asking a custom port for the event that will commit its write.
     (func $make-port-write-evt
           (param $out  (ref $OutputPort)) ;; concrete output port
           (param $bstr (ref $Bytes))      ;; immutable or mutable source
           (param $from i32)               ;; first offset
           (param $to i32)                 ;; final offset
           (result (ref $PortWriteEvt))
           (local $get (ref eq))
           (local $proc (ref $Procedure))
           (local $evt (ref eq))

           (if (struct.get $OutputPort $closed (local.get $out))
               (then (call $raise-output-port-closed (global.get $string:write-event:output-port-closed))
                     (unreachable)))
           (local.set $evt (global.get $false))
           (if (ref.test (ref $CustomOutputPort) (local.get $out))
               (then
                (local.set $get
                           (struct.get $CustomOutputPort $get-write-evt-proc
                                       (ref.cast (ref $CustomOutputPort) (local.get $out))))
                (if (ref.eq (local.get $get) (global.get $false))
                    (then (call $raise-argument-error1 (global.get $symbol:write-bytes-avail-evt)
                                (global.get $string:atomic-output-port?) (local.get $out))
                          (unreachable)))
                (local.set $proc (ref.cast (ref $Procedure) (local.get $get)))
                (call $custom-output-write-slice (local.get $bstr) (local.get $from) (local.get $to))
                (local.set $to)
                (local.set $from)
                (local.set $bstr)
                (local.set $evt
                           (call $expect-one-value
                                 (call_ref $ProcedureInvoker
                                           (local.get $proc)
                                           (array.new_fixed $Args 3
                                                            (local.get $bstr)
                                                            (ref.i31 (i32.shl (local.get $from) (i32.const 1)))
                                                            (ref.i31 (i32.shl (local.get $to) (i32.const 1))))
                                           (struct.get $ProcedureInfo $invoke (struct.get $Procedure $info (local.get $proc))))))
                (if (ref.eq (call $evt? (local.get $evt)) (global.get $false))
                    (then (call $raise-result-error (global.get $symbol:write-bytes-avail-evt)
                                (global.get $string:evt?) (local.get $evt))
                          (unreachable)))))
           (struct.new $PortWriteEvt (i32.const 0) (local.get $out) (local.get $bstr)
                       (local.get $from) (local.get $to) (local.get $evt)))

     ;; sync-port-write-evt : evt? i32 -> (ref null eq)
     ;;   Probe a write event or perform the write selected by synchronization.
     (func $sync-port-write-evt
           (param $event (ref $PortWriteEvt)) ;; pending write
           (param $consume? i32)              ;; nonzero commits the write
           (result (ref null eq))
           (local $out (ref $OutputPort))
           (local $from i32)
           (local $to i32)
           (local $evt (ref eq))
           (local $result (ref null eq))
           (local $count i32)
           (local $capacity i32)
           (local $custom (ref $CustomOutputPort))

           (local.set $out (struct.get $PortWriteEvt $port (local.get $event)))
           (if (struct.get $OutputPort $closed (local.get $out))
               (then
                (if (local.get $consume?)
                    (then (call $raise-output-port-closed (global.get $string:write-event:output-port-closed))
                          (unreachable)))
                (return (local.get $event))))
           (local.set $from (struct.get $PortWriteEvt $from (local.get $event)))
           (local.set $to (struct.get $PortWriteEvt $to (local.get $event)))
           (local.set $evt (struct.get $PortWriteEvt $evt (local.get $event)))
           (if (ref.eq (local.get $evt) (global.get $false))
               (then
                (if (i32.eqz (local.get $consume?))
                    (then (return (local.get $event))))
                (local.set $result
                           (call $write-bytes
                                 (struct.get $PortWriteEvt $bytes (local.get $event))
                                 (local.get $out)
                                 (ref.i31 (i32.shl (local.get $from) (i32.const 1)))
                                 (ref.i31 (i32.shl (local.get $to) (i32.const 1)))))
                (drop (call $flush-output (local.get $out)))
                (return (local.get $result))))
           (local.set $result (call $sync-one (local.get $evt) (local.get $consume?)))
           (if (i32.or (ref.is_null (local.get $result)) (i32.eqz (local.get $consume?)))
               (then (return (local.get $result))))
           (local.set $result (call $expect-one-value (ref.as_non_null (local.get $result))))
           (local.set $count (call $exact-nonnegative-integer->i32/saturating (ref.as_non_null (local.get $result))))
           (local.set $capacity (i32.sub (local.get $to) (local.get $from)))
           (if (i32.or (i32.lt_s (local.get $count) (i32.const 0))
                       (i32.or (i32.gt_u (local.get $count) (local.get $capacity))
                               (i32.and (i32.eqz (local.get $count)) (i32.ne (local.get $capacity) (i32.const 0)))))
               (then (call $raise-result-error (global.get $symbol:write-bytes-avail-evt)
                           (if (result (ref eq)) (local.get $capacity)
                               (then (global.get $string:write-bytes:custom-write-count))
                               (else (global.get $string:flush-output:custom-write-count)))
                           (ref.as_non_null (local.get $result)))
                     (unreachable)))
           (local.set $custom (ref.cast (ref $CustomOutputPort) (local.get $out)))
           (struct.set $CustomOutputPort $idx (local.get $custom)
                       (i32.add (struct.get $CustomOutputPort $idx (local.get $custom)) (local.get $count)))
           (local.get $result))

     ;; write-bytes-avail-evt : bytes? [output-port? exact-nonnegative-integer? exact-nonnegative-integer?] -> evt?
     ;;   Create an event whose selection writes the requested byte range.
     (func $write-bytes-avail-evt (type $Prim14)
           (param $bstr  (ref eq)) ;; bytes?
           (param $out   (ref eq)) ;; optional output-port?, default = (current-output-port)
           (param $start (ref eq)) ;; optional first offset, default = 0
           (param $end   (ref eq)) ;; optional final offset, default = (bytes-length bstr)
           (result (ref eq))
           (call $output-byte-range/who (global.get $symbol:write-bytes-avail-evt)
                 (local.get $bstr) (local.get $out) (local.get $start) (local.get $end))
           (call $make-port-write-evt))

     ;; write-bytes-avail/enable-break : bytes? [output-port? exact-nonnegative-integer? exact-nonnegative-integer?] -> exact-nonnegative-integer?
     ;;   Complete one write or flush through the port's ordinary writer.
     (func $write-bytes-avail/enable-break (type $Prim14)
           (param $bstr  (ref eq)) ;; bytes?
           (param $out   (ref eq)) ;; optional output-port?, default = (current-output-port)
           (param $start (ref eq)) ;; optional first offset, default = 0
           (param $end   (ref eq)) ;; optional final offset, default = (bytes-length bstr)
           (result (ref eq))
           (local $port (ref $OutputPort))
           (local $bs (ref $Bytes))
           (local $from i32)
           (local $to i32)
           (local $value (ref eq))

           (call $output-byte-range/who (global.get $symbol:write-bytes-avail/enable-break)
                 (local.get $bstr) (local.get $out) (local.get $start) (local.get $end))
           (local.set $to)
           (local.set $from)
           (local.set $bs)
           (local.set $port)
           (if (i32.eq (local.get $from) (local.get $to))
               (then (drop (call $flush-output (local.get $port)))
                     (return (ref.i31 (i32.const 0)))))
           (if (ref.test (ref $CustomOutputPort) (local.get $port))
               (then
                (return (ref.i31
                         (i32.shl (call $write-bytes/custom-once
                                        (ref.cast (ref $CustomOutputPort) (local.get $port))
                                        (local.get $bs) (local.get $from) (local.get $to))
                                  (i32.const 1))))))
           (local.set $value
                      (call $write-bytes (local.get $bs) (local.get $port)
                            (ref.i31 (i32.shl (local.get $from) (i32.const 1)))
                            (ref.i31 (i32.shl (local.get $to) (i32.const 1)))))
           (drop (call $flush-output (local.get $port)))
           (local.get $value))

     ;; Like Racket's write-bytes.
     (func $write-bytes (type $Prim14)
           (param $bstr  (ref eq)) ;; bytes?
           (param $out   (ref eq)) ;; output-port?               (optional, default = (current-output-port))
           (param $start (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $end   (ref eq)) ;; exact-nonnegative-integer? (optional, default = (bytes-length bstr))
           (result       (ref eq))

           (local $bs    (ref $Bytes))
           (local $arr   (ref $I8Array))
           (local $from  i32)
           (local $to    i32)
           (local $count i32)
           (local $idx   i32)
           (local $byte  i32)
           (local $i     i32)
           (local $res   (ref eq))
           (local $discard (ref $OutputStringPort))

           (call $output-byte-range/who (global.get $symbol:write-bytes)
                 (local.get $bstr) (local.get $out) (local.get $start) (local.get $end))
           (local.set $to)
           (local.set $from)
           (local.set $bs)
           (local.set $out)
           (local.set $arr (struct.get $Bytes $bs (local.get $bs)))
           (local.set $count (i32.sub (local.get $to) (local.get $from)))
           (if (ref.eq (local.get $out) (global.get $discard-output-port-value))
               (then
                (local.set $discard (ref.cast (ref $OutputStringPort) (local.get $out)))
                (if (ref.eq (struct.get $Location $line
                                        (struct.get $OutputStringPort $loc (local.get $discard)))
                            (global.get $false))
                    (then (if (local.get $count)
                              (then (call $advance-discard-output-port
                                          (local.get $discard) (local.get $count)
                                          (global.get $string:write-bytes:output-port-closed))))
                          (return (ref.i31 (i32.shl (local.get $count) (i32.const 1))))))))
           (if (ref.test (ref $CustomOutputPort) (local.get $out))
               (then
                (return_call $write-bytes/custom
                             (ref.cast (ref $CustomOutputPort) (local.get $out))
                             (local.get $bs)
                             (local.get $from)
                             (local.get $to))))
           (if (i32.eqz (ref.test (ref $OutputPort) (local.get $out)))
               (then (call $raise-check-string-port
                           (global.get $symbol:write-bytes)
                           (local.get $out))
                     (unreachable)))
           ;; --- Write the requested slice byte by byte ---
           (local.set $i (i32.const 0))
           (block $done
                  (loop $loop
                        (br_if $done (i32.ge_u (local.get $i) (local.get $count)))
                        (local.set $idx (i32.add (local.get $from) (local.get $i)))
                        (local.set $byte (call $i8array-ref (local.get $arr) (local.get $idx)))
                        (local.set $res
                                   (call $write-byte
                                         (ref.i31 (i32.shl (local.get $byte) (i32.const 1)))
                                         (local.get $out)))
                        (if (ref.eq (local.get $res) (global.get $false))
                            (then (return (global.get $false))))
                        (local.set $i (i32.add (local.get $i) (i32.const 1)))
                        (br $loop)))
           ;; --- Report number of bytes written ---
           (ref.i31 (i32.shl (local.get $count) (i32.const 1))))


     (func $raise-bad-string-range
           (param $who  (ref eq))
           (param $x    (ref eq))
           (param $from i32)
           (param $to   i32)

           (local $s       (ref $String))
           (local $len     i32)
           (local $out     (ref $GrowableArray))
           (local $message (ref $String))

           (local.set $s   (ref.cast (ref $String) (local.get $x)))
           (local.set $len
                      (call $i32array-length
                            (struct.get $String $codepoints (local.get $s))))

           (if (i32.gt_u (local.get $from) (local.get $len))
               (then
                (local.set $out
                           (call $make-growable-array (i32.const 9)))
                (call $growable-array-add! (local.get $out)
                      (call $format/display (local.get $who)))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:substring:starting-index-out-of-range))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:substring:starting-index))
                (call $growable-array-add! (local.get $out)
                      (call $format/display
                            (call $integer-from-i64
                                  (i64.extend_i32_u (local.get $from)))))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-ref:valid-range))
                (call $growable-array-add! (local.get $out)
                      (call $format/display
                            (call $integer-from-i64
                                  (i64.extend_i32_u (local.get $len)))))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-ref:valid-range-close))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-utf8:byte-string))
                (call $growable-array-add! (local.get $out)
                      (call $format/error-value->string (local.get $x)))
                (local.set $message
                           (call $growable-array-of-strings->string (local.get $out)))
                (call $raise
                      (call $exn:fail:contract/make
                            (local.get $message)
                            (call $current-continuation-marks (global.get $missing)))
                      (global.get $true))
                (unreachable)))

           (if (i32.gt_u (local.get $to) (local.get $len))
               (then
                (local.set $out
                           (call $make-growable-array (i32.const 9)))
                (call $growable-array-add! (local.get $out)
                      (call $format/display (local.get $who)))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:substring:ending-index-out-of-range))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:substring:ending-index))
                (call $growable-array-add! (local.get $out)
                      (call $format/display
                            (call $integer-from-i64
                                  (i64.extend_i32_u (local.get $to)))))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-ref:valid-range))
                (call $growable-array-add! (local.get $out)
                      (call $format/display
                            (call $integer-from-i64
                                  (i64.extend_i32_u (local.get $len)))))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-ref:valid-range-close))
                (call $growable-array-add! (local.get $out)
                      (global.get $string:string-utf8:byte-string))
                (call $growable-array-add! (local.get $out)
                      (call $format/error-value->string (local.get $x)))
                (local.set $message
                           (call $growable-array-of-strings->string (local.get $out)))
                (call $raise
                      (call $exn:fail:contract/make
                            (local.get $message)
                            (call $current-continuation-marks (global.get $missing)))
                      (global.get $true))
                (unreachable)))

           (local.set $out
                      (call $make-growable-array (i32.const 11)))
           (call $growable-array-add! (local.get $out)
                 (call $format/display (local.get $who)))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:substring:ending-index-before-start))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:substring:ending-index))
           (call $growable-array-add! (local.get $out)
                 (call $format/display
                       (call $integer-from-i64
                             (i64.extend_i32_u (local.get $to)))))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:substring:starting-index))
           (call $growable-array-add! (local.get $out)
                 (call $format/display
                       (call $integer-from-i64
                             (i64.extend_i32_u (local.get $from)))))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:string-ref:valid-range))
           (call $growable-array-add! (local.get $out)
                 (call $format/display
                       (call $integer-from-i64
                             (i64.extend_i32_u (local.get $len)))))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:string-ref:valid-range-close))
           (call $growable-array-add! (local.get $out)
                 (global.get $string:string-utf8:byte-string))
           (call $growable-array-add! (local.get $out)
                 (call $format/error-value->string (local.get $x)))
           (local.set $message
                      (call $growable-array-of-strings->string (local.get $out)))
           (call $raise
                 (call $exn:fail:contract/make
                       (local.get $message)
                       (call $current-continuation-marks (global.get $missing)))
                 (global.get $true))
           (unreachable))

     ;; Like Racket's write-string, but currently only string ports are supported
     ;; as output destinations. The port argument must be provided explicitly.
     (func $write-string (type $Prim14)
           (param $str   (ref eq)) ;; string?
           (param $out   (ref eq)) ;; output-port?               (optional, default = (current-output-port))
           (param $start (ref eq)) ;; exact-nonnegative-integer? (optional, default = 0)
           (param $end   (ref eq)) ;; exact-nonnegative-integer? (optional, default = (string-length str))
           (result       (ref eq))

           (local $s     (ref $String))
           (local $arr   (ref $I32Array))
           (local $len   i32)
           (local $from  i32)
           (local $to    i32)
           (local $count i32)
           (local $bytes (ref $Bytes))
           (local $res   (ref eq))

           ;; --- Validate string argument ---
           (if (i32.eqz (ref.test (ref $String) (local.get $str)))
               (then (call $raise-argument-error1
                           (global.get $symbol:write-string)
                           (global.get $string:string?)
                           (local.get $str))
                     (unreachable)))
           (local.set $s   (ref.cast (ref $String) (local.get $str)))
           (local.set $arr (struct.get $String $codepoints (local.get $s)))
           (local.set $len (call $i32array-length (local.get $arr)))
           ;; --- Determine output port ---
           (if (ref.eq (local.get $out) (global.get $missing))
               (then (local.set $out (call $current-output-port
                                           (global.get $missing)))))
           (if (i32.eqz (call $output-port-like?/i32 (local.get $out)))
               (then (call $raise-argument-error1
                           (global.get $symbol:write-string)
                           (global.get $string:output-port?)
                           (local.get $out))
                     (unreachable)))
           ;; --- Decode optional start index ---
           (if (ref.eq (local.get $start) (global.get $missing))
               (then (local.set $from (i32.const 0)))
               (else
                (local.set $from
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $start)))
                (if (i32.lt_s (local.get $from) (i32.const 0))
                    (then (call $raise-port-range-index-expected
                                (global.get $symbol:write-string)
                                (local.get $start))))))
           ;; --- Decode optional end index ---
           (if (ref.eq (local.get $end) (global.get $missing))
               (then (local.set $to (local.get $len)))
               (else
                (local.set $to
                           (call $exact-nonnegative-integer->i32/saturating
                                 (local.get $end)))
                (if (i32.lt_s (local.get $to) (i32.const 0))
                    (then (call $raise-port-range-index-expected
                                (global.get $symbol:write-string)
                                (local.get $end))))))
           ;; --- Bounds checks ---
           (if (i32.gt_u (local.get $from) (local.get $to))
               (then (call $raise-bad-string-range
                           (global.get $symbol:write-string)
                           (local.get $str)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))
           (if (i32.gt_u (local.get $to) (local.get $len))
               (then (call $raise-bad-string-range
                           (global.get $symbol:write-string)
                           (local.get $str)
                           (local.get $from)
                           (local.get $to))
                     (unreachable)))

           (local.set $count (i32.sub (local.get $to) (local.get $from)))
           ;; --- Convert requested slice to bytes ---
           (local.set $bytes
                      (ref.cast (ref $Bytes)
                                (call $string->bytes/utf-8
                                      (local.get $str)
                                      (global.get $false)
                                      (ref.i31 (i32.shl (local.get $from) (i32.const 1)))
                                      (ref.i31 (i32.shl (local.get $to)   (i32.const 1))))))
           ;; --- Delegate to write-bytes ---
           (local.set $res
                      (call $write-bytes
                            (local.get $bytes)
                            (local.get $out)
                            (global.get $missing)
                            (global.get $missing)))
           (if (ref.eq (local.get $res) (global.get $false))
               (then (return (global.get $false))))
           ;; --- Report number of characters written ---
           (ref.i31 (i32.shl (local.get $count) (i32.const 1)))))))

;; port-all-runtime-helpers : (listof core-runtime-helper?)
;;   Enumerate port helpers used by the monolithic runtime.
(define port-all-runtime-helpers
  (append port-predicate-runtime-only-helpers
          port-state-runtime-only-helpers
          port-location-runtime-only-helpers
          port-byte-string-runtime-only-helpers
          port-output-string-runtime-only-helpers
          port-custom-constructor-runtime-only-helpers
          port-capability-runtime-only-helpers
          port-custom-input-byte-runtime-only-helpers
          port-byte-char-input-runtime-only-helpers
          port-read-special-wrapper-runtime-only-helpers
          port-read-bytes-runtime-only-helpers
          port-read-string-runtime-only-helpers
          port-readiness-runtime-only-helpers
          port-read-line-runtime-only-helpers
          port-peek-bytes-runtime-only-helpers
          port-peek-string-runtime-only-helpers
          port-peek-single-runtime-only-helpers
          port-peek-wrapper-runtime-only-helpers
          port-byte-char-output-runtime-only-helpers
          port-byte-string-output-runtime-only-helpers))

;; port-core-runtime-helpers : (listof core-runtime-helper?)
;;   Enumerate port helpers available in the standalone core runtime.
(define port-core-runtime-helpers
  (select-runtime-helpers port-all-runtime-helpers
                          port-core-runtime-helper-names))

;; port-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate port helpers that still depend on monolithic runtime definitions.
(define port-runtime-only-helpers
  (remove-runtime-helpers port-all-runtime-helpers
                          port-core-runtime-helper-names))

(module+ test
  (require rackunit)

  ;; form-name : datum? -> symbol?
  ;;   Return the function name from a rendered helper form.
  (define (form-name form)
    (second form))

  (define port-helper-index
    (make-core-runtime-helper-index
     (append port-core-runtime-helpers
             port-runtime-only-helpers)))

  (check-equal? port-state-global-names
                '($current-input-port-value
                  $current-output-port-value
                  $current-error-port-value
                  $empty-input-port-value
                  $discard-output-port-value))

  (check-equal? port-primitive-global-names
                '($prim:make-input-port
                  $prim:make-output-port
                  $prim:peek-bytes-avail!
                  $prim:peek-bytes-avail!*))

  (check-equal?
   (map core-runtime-helper-name port-core-runtime-helpers)
   port-core-runtime-helper-names)

  (check-equal?
   (map form-name (port-predicate-runtime-helper-forms port-helper-index))
   port-predicate-runtime-only-helper-names)

  (check-equal?
   (map form-name (port-output-predicate-runtime-helper-forms port-helper-index))
   port-output-predicate-runtime-only-helper-names)

  (check-equal?
   (map form-name (port-state-runtime-helper-forms port-helper-index))
   port-state-runtime-only-helper-names)

  (check-equal?
   (map form-name (port-location-runtime-helper-forms port-helper-index))
   port-location-runtime-only-helper-names)

  (check-equal?
   (map form-name (port-string-constructor-runtime-helper-forms port-helper-index))
   port-string-constructor-runtime-only-helper-names)

  (check-equal?
   (map form-name (port-output-string-runtime-helper-forms port-helper-index))
   port-output-string-runtime-only-helper-names)

  (check-equal?
   (map form-name (port-custom-constructor-runtime-helper-forms port-helper-index))
   port-custom-constructor-runtime-only-helper-names)

  (check-equal?
   (map form-name (port-call-with-output-string-runtime-helper-forms port-helper-index))
   port-call-with-output-string-runtime-only-helper-names)

  (check-equal?
   (map form-name (port-input-runtime-helper-forms port-helper-index))
   port-input-runtime-only-helper-names)

  (check-equal?
   (map form-name (port-output-runtime-helper-forms port-helper-index))
   port-output-runtime-only-helper-names))
