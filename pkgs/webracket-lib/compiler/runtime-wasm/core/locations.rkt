#lang racket

(provide location-global-forms
         location-global-names
         source-location-core-runtime-helpers
         source-location-core-runtime-helper-forms
         location-initial-runtime-helper-forms
         location-runtime-string-constants
         location-runtime-symbol-constants
         location-runtime-only-helpers
         source-location-runtime-only-helper-names
         source-location-runtime-helper-forms)

(require "../core-helper.rkt")

;; location-runtime-string-constants : (listof (list/c symbol? string?))
;;   Declare string constants used by source-location helpers.
(define location-runtime-string-constants
  '((srcloc?                    "srcloc?")
    (srcloc-positive-or-false   "(or/c exact-positive-integer? #f)")
    (srcloc-nonnegative-or-false "(or/c exact-nonnegative-integer? #f)")))

;; location-runtime-symbol-constants : (listof symbol?)
;;   Declare symbols used by source-location helpers.
(define location-runtime-symbol-constants
  '(srcloc
    make-srcloc
    srcloc?
    srcloc-source
    srcloc-line
    srcloc-column
    srcloc-position
    srcloc-span
    srcloc->string))

;; location-global-forms : (listof datum?)
;;   Declare cached source-location struct type descriptors.
(define location-global-forms
  '(
         ;; Cached srcloc struct type descriptor
         (global $srcloc-type (mut (ref null $StructType)) (ref.null $StructType))))

;; location-global-names : (listof symbol?)
;;   Enumerate cached source-location struct type descriptor globals.
(define location-global-names
  '($srcloc-type))

;; source-location-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for source-location helpers.
(define source-location-all-runtime-helper-names
  '($ensure-srcloc-type
    $srcloc/make
    $srcloc-check-positive
    $srcloc-check-nonnegative
    $srcloc-build
    $srcloc
    $make-srcloc
    $srcloc?
    $raise-argument-error:srcloc-expected
    $srcloc-unwrap
    $srcloc-source
    $srcloc-line
    $srcloc-column
    $srcloc-position
    $srcloc-span
    $srcloc->string))

;; source-location-core-runtime-helper-names : (listof symbol?)
;;   Name source-location helpers available in the standalone core runtime.
(define source-location-core-runtime-helper-names
  '($ensure-srcloc-type
    $srcloc/make
    $srcloc-check-positive
    $srcloc-check-nonnegative
    $srcloc-build
    $srcloc
    $make-srcloc
    $srcloc?
    $raise-argument-error:srcloc-expected
    $srcloc-unwrap
    $srcloc-source
    $srcloc-line
    $srcloc-column
    $srcloc-position
    $srcloc-span
    $srcloc->string))

;; source-location-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime-only emission order for source-location helpers.
(define source-location-runtime-only-helper-names
  (remove* source-location-core-runtime-helper-names
           source-location-all-runtime-helper-names))

;; location-initial-runtime-only-helper-names : (listof symbol?)
;;   Preserve the runtime emission order for reader location bootstrap helpers.
(define location-initial-runtime-only-helper-names
  '($make-initial-location))

;; location-runtime-only-forms : (listof datum?)
;;   Enumerate reader and source-location helpers used by the monolithic runtime.
(define location-runtime-only-forms
  '(
    (func $make-initial-location (result (ref eq))
          ;; (location 1 0 1)
          (struct.new $Location
                      (i32.const 0)            ;; hash (placeholder)
                      (global.get $one)        ;; line
                      (global.get $zero)       ;; col
                      (global.get $one)))      ;; pos

    (func $ensure-srcloc-type
          (result (ref $StructType))

          (local $existing (ref null $StructType))
          (local $std      (ref $StructType))
          (local $indices  (ref eq))

          (local.set $existing (global.get $srcloc-type))
          (if (ref.is_null (local.get $existing))
              (then
               (local.set $indices (call $list-from-range/checked (i32.const 0) (i32.const 5)))
               (local.set $std
                          (struct.new $StructType
                                      (i32.const 0)
                                      (ref.cast (ref $Symbol) (global.get $symbol:srcloc))
                                      (global.get $false)
                                      (i32.const 5)
                                      (local.get $indices)
                                      (global.get $null)
                                      (global.get $null)
                                      (ref.cast (ref eq) (call $struct-type-property-table-empty))
                                      (global.get $false)
                                      (local.get $indices)
                                      (global.get $false)
                                      (ref.cast (ref $Symbol) (global.get $symbol:srcloc))))
               (global.set $srcloc-type (local.get $std))
               (local.set $existing (local.get $std))))
          (ref.as_non_null (local.get $existing)))

    (func $srcloc/make
          (param $source   (ref eq))
          (param $line     (ref eq))
          (param $column   (ref eq))
          (param $position (ref eq))
          (param $span     (ref eq))
          (result (ref $Struct))

          (local $std    (ref $StructType))
          (local $fields (ref $Array))

          (local.set $std (call $ensure-srcloc-type))
          (local.set $fields
                     (array.new_fixed $Array 5
                                      (local.get $source)
                                      (local.get $line)
                                      (local.get $column)
                                      (local.get $position)
                                      (local.get $span)))
          (struct.new $Struct
                      (i32.const 0)
                      (global.get $false)
                      (struct.new $ProcedureInfo
                        (ref.i31 (i32.const 0))
                        (global.get $false)
                        (ref.func $invoke-struct))
                      (local.get $std)
                      (local.get $fields)))

    (func $srcloc-check-positive
          (param $who (ref eq))
          (param $v   (ref eq))
          (result (ref eq))

          (if (result (ref eq))
              (ref.eq (local.get $v) (global.get $false))
              (then (local.get $v))
              (else (if (result (ref eq))
                        (ref.eq (call $exact-positive-integer? (local.get $v)) (global.get $true))
                        (then (local.get $v))
                        (else (call $raise-argument-error1 (local.get $who)
                                    (global.get $string:srcloc-positive-or-false)
                                    (local.get $v))
                              (unreachable))))))

    (func $srcloc-check-nonnegative
          (param $who (ref eq))
          (param $v   (ref eq))
          (result (ref eq))

          (if (result (ref eq))
              (ref.eq (local.get $v) (global.get $false))
              (then (local.get $v))
              (else (if (result (ref eq))
                        (ref.eq (call $exact-nonnegative-integer? (local.get $v)) (global.get $true))
                        (then (local.get $v))
                        (else (call $raise-argument-error1 (local.get $who)
                                    (global.get $string:srcloc-nonnegative-or-false)
                                    (local.get $v))
                              (unreachable))))))

    (func $srcloc-build
          (param $who (ref eq))
          (param $source   (ref eq))
          (param $line     (ref eq))
          (param $column   (ref eq))
          (param $position (ref eq))
          (param $span     (ref eq))
          (result (ref eq))

          (local $line-checked     (ref eq))
          (local $column-checked   (ref eq))
          (local $position-checked (ref eq))
          (local $span-checked     (ref eq))

          (local.set $line-checked
                     (call $srcloc-check-positive (local.get $who) (local.get $line)))
          (local.set $column-checked
                     (call $srcloc-check-nonnegative (local.get $who) (local.get $column)))
          (local.set $position-checked
                     (call $srcloc-check-positive (local.get $who) (local.get $position)))
          (local.set $span-checked
                     (call $srcloc-check-nonnegative (local.get $who) (local.get $span)))
          (call $srcloc/make
                (local.get $source)
                (local.get $line-checked)
                (local.get $column-checked)
                (local.get $position-checked)
                (local.get $span-checked)))

    (func $srcloc (type $Prim5)
          (param $source (ref eq))
          (param $line (ref eq))
          (param $column (ref eq))
          (param $position (ref eq))
          (param $span (ref eq))
          (result (ref eq))

          (call $srcloc-build
                (global.get $symbol:srcloc)
                (local.get $source)
                (local.get $line)
                (local.get $column)
                (local.get $position)
                (local.get $span)))

    (func $make-srcloc (type $Prim5)
          (param $source (ref eq))
          (param $line (ref eq))
          (param $column (ref eq))
          (param $position (ref eq))
          (param $span (ref eq))
          (result (ref eq))

          (call $srcloc-build
                (global.get $symbol:make-srcloc)
                (local.get $source)
                (local.get $line)
                (local.get $column)
                (local.get $position)
                (local.get $span)))

    (func $srcloc? (type $Prim1)
          (param $v (ref eq))
          (result   (ref eq))

          (local $struct (ref $Struct))
          (local $type   (ref eq))
          (local $std    (ref $StructType))
          (local $ok     i32)

          (local.set $std (call $ensure-srcloc-type))
          (if (result (ref eq))
              (ref.test (ref $Struct) (local.get $v))
              (then
               (local.set $struct (ref.cast (ref $Struct) (local.get $v)))
               (local.set $type   (struct.get $Struct $type (local.get $struct)))
               (local.set $ok     (call $struct-type-is-a?/i32
                                        (local.get $type)
                                        (local.get $std)))
               (if (result (ref eq))
                   (local.get $ok)
                   (then (global.get $true))
                   (else (global.get $false))))
              (else (global.get $false))))

    (func $raise-argument-error:srcloc-expected
          (param $who (ref eq))
          (param $got (ref eq))

          (call $raise-argument-error1
                (local.get $who)
                (global.get $string:srcloc?)
                (local.get $got)))

    (func $srcloc-unwrap
          (param $who (ref eq))
          (param $v   (ref eq))
          (result     (ref $Array))

          (local $struct (ref $Struct))
          (local $type   (ref eq))
          (local $std    (ref $StructType))
          (local $ok     i32)

          (local.set $std (call $ensure-srcloc-type))
          (if (i32.eqz (ref.test (ref $Struct) (local.get $v)))
              (then (call $raise-argument-error:srcloc-expected (local.get $who) (local.get $v))
                    (unreachable)))
          (local.set $struct (ref.cast (ref $Struct) (local.get $v)))
          (local.set $type   (struct.get $Struct $type (local.get $struct)))
          (local.set $ok     (call $struct-type-is-a?/i32 (local.get $type) (local.get $std)))
          (if (i32.eqz (local.get $ok))
              (then (call $raise-argument-error:srcloc-expected (local.get $who) (local.get $v))
                    (unreachable)))
          (struct.get $Struct $fields (local.get $struct)))

    (func $srcloc-source (type $Prim1)
          (param $loc (ref eq))
          (result (ref eq))

          (local $fields (ref $Array))

          (local.set $fields (call $srcloc-unwrap
                                   (global.get $symbol:srcloc-source)
                                   (local.get $loc)))
          (array.get $Array (local.get $fields) (i32.const 0)))

    (func $srcloc-line (type $Prim1)
          (param $loc (ref eq))
          (result (ref eq))

          (local $fields (ref $Array))

          (local.set $fields (call $srcloc-unwrap
                                   (global.get $symbol:srcloc-line)
                                   (local.get $loc)))
          (array.get $Array (local.get $fields) (i32.const 1)))

    (func $srcloc-column (type $Prim1)
          (param $loc (ref eq))
          (result (ref eq))

          (local $fields (ref $Array))

          (local.set $fields (call $srcloc-unwrap
                                   (global.get $symbol:srcloc-column)
                                   (local.get $loc)))
          (array.get $Array (local.get $fields) (i32.const 2)))

    (func $srcloc-position (type $Prim1)
          (param $loc (ref eq))
          (result (ref eq))

          (local $fields (ref $Array))

          (local.set $fields (call $srcloc-unwrap
                                   (global.get $symbol:srcloc-position)
                                   (local.get $loc)))
          (array.get $Array (local.get $fields) (i32.const 3)))

    (func $srcloc-span (type $Prim1)
          (param $loc (ref eq))
          (result (ref eq))

          (local $fields (ref $Array))

          (local.set $fields
                     (call $srcloc-unwrap
                           (global.get $symbol:srcloc-span)
                           (local.get $loc)))
          (array.get $Array (local.get $fields) (i32.const 4)))

    ;; srcloc->string : srcloc? -> (or/c string? #f)
    ;;   Format the source with its line and column or its position.
    (func $srcloc->string (type $Prim1)
          (param $loc (ref eq)) ;; srcloc?
          (result (ref eq))

          (local $fields         (ref $Array))
          (local $source         (ref eq))
          (local $line           (ref eq))
          (local $column         (ref eq))
          (local $position       (ref eq))
          (local $parts          (ref eq))
          (local $source-text    (ref eq))
          (local $relative       (ref eq))
          (local $relative-parts (ref eq))

          (local.set $fields (call $srcloc-unwrap
                                   (global.get $symbol:srcloc->string)
                                   (local.get $loc)))
          (local.set $source   (array.get $Array (local.get $fields) (i32.const 0)))
          (if (ref.eq (local.get $source) (global.get $false))
              (then (return (global.get $false))))
          (local.set $line     (array.get $Array (local.get $fields) (i32.const 1)))
          (local.set $column   (array.get $Array (local.get $fields) (i32.const 2)))
          (local.set $position (array.get $Array (local.get $fields) (i32.const 3)))

          (local.set $source-text
                     (if (result (ref eq)) (ref.test (ref $String) (local.get $source))
                         (then (local.get $source))
                         (else
                          (if (result (ref eq)) (ref.test (ref $Path) (local.get $source))
                              (then
                               (local.set $relative
                                          (call $find-relative-path
                                                (global.get $current-directory-for-user-path)
                                                (local.get $source)
                                                (global.get $false)
                                                (global.get $true)
                                                (global.get $true)))
                               (local.set $relative-parts (call $explode-path (local.get $relative)))
                               (if (ref.test (ref $Pair) (local.get $relative-parts))
                                   (then
                                    (if (ref.eq (struct.get $Pair $a
                                                            (ref.cast (ref $Pair) (local.get $relative-parts)))
                                                (global.get $symbol:up))
                                        (then (local.set $relative (local.get $source))))))
                               (call $path->string (local.get $relative)))
                              (else (call $format/display (local.get $source)))))))
          (local.set $parts (call $cons (local.get $source-text) (global.get $null)))

          (if (i32.or (ref.eq (local.get $line) (global.get $false))
                      (ref.eq (local.get $column) (global.get $false)))
              (then
               (if (i32.eqz (ref.eq (local.get $position) (global.get $false)))
                   (then (local.set $parts
                                    (call $cons (call $number->string (local.get $position) (global.get $missing))
                                          (call $cons (global.get $string:empty) (local.get $parts)))))))
              (else
               (local.set $parts
                          (call $cons (call $number->string (local.get $column) (global.get $missing))
                                (call $cons (call $number->string (local.get $line) (global.get $missing))
                                      (local.get $parts))))))

          (call $string-append* (call $add-between (call $reverse (local.get $parts)) (global.get $string:colon))
                (global.get $null)))))

;; location-all-runtime-helpers : (listof core-runtime-helper?)
;;   Enumerate reader and source-location helpers used by the monolithic runtime.
(define location-all-runtime-helpers
  (function-forms->runtime-helpers
   'location-all-runtime-helpers
   location-runtime-only-forms))

;; source-location-core-runtime-helpers : (listof core-runtime-helper?)
;;   Enumerate source-location helpers available in the standalone core runtime.
(define source-location-core-runtime-helpers
  (select-runtime-helpers location-all-runtime-helpers
                          source-location-core-runtime-helper-names))

;; location-runtime-only-helpers : (listof core-runtime-helper?)
;;   Enumerate source-location helpers that remain program/runtime-local.
(define location-runtime-only-helpers
  (remove-runtime-helpers location-all-runtime-helpers
                          source-location-core-runtime-helper-names))

;; location-helper-forms : hasheq? (listof symbol?) -> (listof datum?)
;;   Render the given location helper names from the runtime helper index.
(define (location-helper-forms helper-index names)
  (for/list ([name (in-list names)])
    (core-runtime-helper-form helper-index name)))

;; location-initial-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render reader location bootstrap helpers in runtime assembly order.
(define (location-initial-runtime-helper-forms helper-index)
  (location-helper-forms helper-index location-initial-runtime-only-helper-names))

;; source-location-core-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render source-location helpers that are shared with core runtime.
(define (source-location-core-runtime-helper-forms helper-index)
  (location-helper-forms helper-index source-location-core-runtime-helper-names))

;; source-location-runtime-helper-forms : hasheq? -> (listof datum?)
;;   Render source-location helpers in runtime assembly order.
(define (source-location-runtime-helper-forms helper-index)
  (location-helper-forms helper-index source-location-runtime-only-helper-names))

(module+ test
  (require rackunit)

  ;; form-name : datum? -> symbol?
  ;;   Return the function name from a rendered helper form.
  (define (form-name form)
    (second form))

  (define location-helper-index
    (make-core-runtime-helper-index
     (append source-location-core-runtime-helpers
             location-runtime-only-helpers)))

  (check-equal? location-global-names
                '($srcloc-type))

  (check-equal?
   (map form-name (core-runtime-helper-forms source-location-core-runtime-helpers))
   source-location-core-runtime-helper-names)

  (check-equal?
   (map form-name (source-location-core-runtime-helper-forms location-helper-index))
   source-location-core-runtime-helper-names)

  (check-equal?
   (map form-name (location-initial-runtime-helper-forms location-helper-index))
   location-initial-runtime-only-helper-names)

  (check-equal?
   (map form-name (source-location-runtime-helper-forms location-helper-index))
   source-location-runtime-only-helper-names))
