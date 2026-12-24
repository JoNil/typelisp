;; Expected exit 42 at --opt-level 0, 1, 2 and s.
;;
;; A byte array from binary data is static as well. Another array has its bytes
;; elsewhere. (C442 PR 5)
(import stdlib.io)
(import stdlib.comptime)

(defmacro (binary) : (__tl_dyn-array u8)
  `,(comptime.expr-binary-data "AB"))

(define bytes : (__tl_dyn-array u8)
  (binary))

(define (same-data? [n : i64])
  (:cold) : bool
  (let
    [x
      (+
        (unsafe
          (ptr-read (ptr-cast (ptr-addr-of bytes) : (Ptr i64))))
        n)]
    (set! bytes (__tl_make-array u8 5))
    (=
      x
      (+
        (unsafe
          (ptr-read (ptr-cast (ptr-addr-of bytes) : (Ptr i64))))
        n))))

(define (main) : i64
  (if (same-data? (io.arg-count))
    1
    42))