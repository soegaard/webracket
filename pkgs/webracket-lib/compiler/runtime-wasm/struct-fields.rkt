#lang racket/base

(provide struct-ref-body struct-set-body)

;; Shared by the checked access paths' raw helpers and the unsafe primitives.
;; $s is the structure, $i is the absolute field index and $v is the new value.
;; The caller is responsible for a valid index and any mutability checks.

;; struct-ref-body : (listof datum?)
;;   Read from the backing array when present, otherwise from the inline slots.
(define struct-ref-body
  '(
    (if (i32.eqz (ref.is_null (struct.get $Struct $fields (local.get $s))))
        (then (return (array.get $Array (struct.get $Struct $fields (local.get $s)) (local.get $i)))))
    (if (i32.eqz (local.get $i))
        (then (return (struct.get $Struct $slot0 (local.get $s)))))
    (if (i32.eq (local.get $i) (i32.const 1))
        (then (return (struct.get $Struct $slot1 (local.get $s)))))
    (if (i32.eq (local.get $i) (i32.const 2))
        (then (return (struct.get $Struct $slot2 (local.get $s)))))
    (unreachable)))

;; struct-set-body : datum? -> (listof datum?)
;;   Update the authoritative storage and return according to the caller's convention.
(define (struct-set-body done)
  `(
    (if (i32.eqz (ref.is_null (struct.get $Struct $fields (local.get $s))))
        (then (array.set $Array (struct.get $Struct $fields (local.get $s)) (local.get $i) (local.get $v))
              ,done))
    (if (i32.eqz (local.get $i))
        (then (struct.set $Struct $slot0 (local.get $s) (local.get $v)) ,done))
    (if (i32.eq (local.get $i) (i32.const 1))
        (then (struct.set $Struct $slot1 (local.get $s) (local.get $v)) ,done))
    (if (i32.eq (local.get $i) (i32.const 2))
        (then (struct.set $Struct $slot2 (local.get $s) (local.get $v)) ,done))
    (unreachable)))
