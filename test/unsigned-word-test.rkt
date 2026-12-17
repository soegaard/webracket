#lang racket/base

(require racket/file racket/runtime-path racket/system rackunit
         "../pkgs/webracket-lib/compiler/private/unsigned-word.rkt"
         (only-in "../pkgs/webracket-lib/compiler/assembler.rkt" wasm-tools-executable))

(define-runtime-path local "../local")

;; conversion-module : -> datum?
;;   Exercise the actual folded instructions independently of worker selection.
(define (conversion-module)
  `(module
     (type $I32Array (array (mut i32)))
     (type $Bignum (struct (field $hash (mut i32)) (field $sign i32) (field $limbs (ref $I32Array))))
     ,@(unsigned-word-helpers)
     (func (export "roundtrip") (param $w i64) (result i32 i32 i64)
       (local $v (ref eq)) (local $fallback (ref null eq)) (local $bits i64)
       (local.set $v (call $u64.box (ref.null eq) (local.get $w)))
       (call $u64.unpack (local.get $v)) (local.set $bits) (local.set $fallback)
       (if (result i32) (ref.test (ref i31) (local.get $v))
           (then (i32.const 0))
           (else (array.len (struct.get $Bignum $limbs (ref.cast (ref $Bignum) (local.get $v))))))
       (ref.is_null (local.get $fallback)) (local.get $bits))
     (func $same (param $v (ref eq)) (result i32)
       (ref.eq (local.get $v) (call $u64.box (call $u64.unpack (local.get $v)))))
     (func (export "fallback") (result i32 i32 i32 i32)
       (call $same (ref.i31 (i32.const -2)))
       (call $same (ref.i31 (i32.const 1)))
       (call $same (struct.new $Bignum (i32.const 0) (i32.const -1)
                     (array.new_fixed $I32Array 1 (i32.const -1))))
       (call $same (struct.new $Bignum (i32.const 0) (i32.const 1)
                     (array.new_fixed $I32Array 3 (i32.const 0) (i32.const 0) (i32.const 1)))))))

(module+ test
  (make-directory* local)
  (define work (make-temporary-file "word-~a" 'directory local))
  (dynamic-wind
    void
    (lambda ()
      (parameterize ([current-directory work])
        (write-to-file (conversion-module) "word.wat")
        (check-true (system* (wasm-tools-executable) "parse" "word.wat" "-o" "word.wasm"))
        (check-true
         (system* (find-executable-path "node") "-e"
                  "const assert = require('node:assert/strict');
const mod = new WebAssembly.Module(require('node:fs').readFileSync('word.wasm'));
const {roundtrip, fallback} = new WebAssembly.Instance(mod).exports;
for (const x of [0n, 1n, 0x1fffffffn, 0x20000000n, 0xffffffffn, 0x100000000n,
                 0x8000000000000000n, 0xffffffffffffffffn]) {
  const limbs = x < 2n**29n ? 0 : x < 2n**32n ? 1 : 2;
  assert.deepEqual(roundtrip(x), [limbs, 1, BigInt.asIntN(64, x)]);
}
assert.deepEqual(fallback(), [1, 1, 1, 1]);"))))
    (lambda () (delete-directory/files work))))
