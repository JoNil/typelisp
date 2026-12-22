;; #12540: as 12540-late-store-load, where the stale length lets a bounds check
;; pass.
;; Expected exit 134, an index out of bounds, at --opt-level 0, 1, 2 and s (opt2
;; and opts exited 4).
(defstruct V
  (n i64)
  (d (__tl_dyn-array i64))
  (e (__tl_dyn-array i64)))

(define (f [k : i64]) : i64
  (let
    [v : V (V 0 (__tl_make-array i64 8) (__tl_make-array i64 1))]
    [w : V (V 0 (__tl_make-array i64 8) (__tl_make-array i64 1))]
    [x : V (V 0 (__tl_make-array i64 4) (__tl_make-array i64 4))]
    [pd : (MutPtr (__tl_dyn-array i64))
      (unsafe
        (ptr-addr-of v.d))]
    [pe : (MutPtr (__tl_dyn-array i64))
      (unsafe
        (ptr-addr-of v.e))]
    [xe
      (unsafe
        (ptr-cast (ptr-addr-of x.e) : (MutPtr (&mut w V))))]
    [i : i64 0]
    [s : i64 0]
    [r2
      (if (> k 3)
        (&mut v)
        (&mut w))]
    (while (< i k)
      (set! s (+ s (+ 1 (array-ref r2.d i))))
      (unsafe
        (ptr-write! pd (ptr-read pe)))
      (set! i (+ i 1)))
    (unsafe
      (ptr-write! xe r2))
    s))

(define (main) : i64
  (f 4))