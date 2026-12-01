#lang racket/base

(require (for-syntax racket/base) ffi/unsafe racket/runtime-path)
(provide compress-brotli verify-brotli brotli-version)

;; Use the native libraries distributed by the libbrotli package. The one-shot
;; calls keep buffers in FFI arguments for the entire call. In particular, no
;; raw pointer into a movable Racket byte string survives an allocation between
;; streaming calls. The package's growing decoder fails on larger Wasm inputs.
(define-runtime-path encoder-path '(so "libbrotlienc"))
(define-runtime-path decoder-path '(so "libbrotlidec"))
(define-runtime-path common-path '(so "libbrotlicommon"))
(void (ffi-lib common-path))
(define encoder (ffi-lib encoder-path))
(define decoder (ffi-lib decoder-path))
(define maximum-size
  (get-ffi-obj "BrotliEncoderMaxCompressedSize" encoder (_fun _size -> _size)))
(define encode
  (get-ffi-obj "BrotliEncoderCompress" encoder
               (_fun _int _int _int _size _bytes [size : (_ptr io _size)] _bytes
                     -> [ok : _int] -> (values ok size))))
(define decode
  (get-ffi-obj "BrotliDecoderDecompress" decoder
               (_fun _size _bytes [size : (_ptr io _size)] _bytes
                     -> [result : _int] -> (values result size))))
(define brotli-version ((get-ffi-obj "BrotliEncoderVersion" encoder (_fun -> _uint32))))

;; compress-brotli : bytes? (integer-in 0 11) -> bytes?
;;   Compress in one native call, with all buffers retained by the FFI.
(define (compress-brotli input quality)
  (define capacity (maximum-size (bytes-length input)))
  (when (zero? capacity) (error 'compress-brotli "input exceeds Brotli size limit"))
  (define output (make-bytes capacity))
  (define-values (ok size) (encode quality 22 0 (bytes-length input) input capacity output))
  (unless (= ok 1) (error 'compress-brotli "native compression failed"))
  (subbytes output 0 size))

;; verify-brotli : bytes? bytes? -> boolean?
;;   Decode into the known original size and compare every byte.
(define (verify-brotli compressed original)
  (define size (bytes-length original))
  (define output (make-bytes size))
  (define-values (result written) (decode (bytes-length compressed) compressed size output))
  (and (= result 1) (= written size) (bytes=? output original)))
