;; Text buffers copy, and secrets are wiped, at every byte alignment.
(import stdlib.crypto_secret)
(import stdlib.iterator)
(import stdlib.string)
(import stdlib.text_buf)
(import stdlib.text_buf_borrowed)

(define pattern : String
  "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ0123456789")

;; Each buffer holds `lead` bytes, then `length` bytes read from byte `skew`.
(define (copies-ok? [lead : i64] [skew : i64] [length : i64]) : bool
  (let
    [text (& pattern)]
    [expected : String
      (string.append
        (& (string.substring text 0 lead))
        (& (string.substring text skew length)))]
    [chunk : String
      (unsafe
        (string-from-bytes (ptr-offset (string-data text) skew) length))]
    [owned : text_buf.TextBuf
      (text_buf.append
        (text_buf.append (text_buf.empty) (string.substring text 0 lead))
        chunk)]
    [borrowed
      (text_buf_borrowed.append-slice
        (text_buf_borrowed.append-slice
          (text_buf_borrowed.empty-like text)
          text
          0
          lead)
        text
        skew
        length)]
    (and
      (string.eq (text_buf.render owned) (& expected))
      (string.eq (text_buf_borrowed.render borrowed) (& expected)))))

(define (wipe-ok? [skew : i64] [length : i64]) : bool
  (let
    [bytes : (Array u8 40) (make-array u8 40)]
    [ok : bool true]
    (for [i (iterator.range 0 40)]
      (set! (array-ref bytes i) (cast 0xa5 : u8)))
    (unsafe
      (crypto_secret.wipe-bytes!
        (ptr-offset (ptr-cast (ptr-addr-of bytes) : (MutPtr u8)) (+ 8 skew))
        length))
    (for [i (iterator.range 0 40)]
      (let
        [inside (and (>= i (+ 8 skew)) (< i (+ 8 skew length)))]
        (when
          (!=
            (array-ref bytes i)
            (if inside
              (cast 0 : u8)
              (cast 0xa5 : u8)))
          (set! ok false))))
    ok))

(define (main) : i64
  (for [skew (iterator.range 0 8)]
    (for [length (iterator.range 0 41)]
      (for [lead (iterator.range 0 8)]
        (unless (copies-ok? lead skew length) (return 1))))
    (for [length (iterator.range 0 21)]
      (unless (wipe-ok? skew length) (return 2))))
  42)