;; #12540: after the loop, `r2` is stored as the data word of an array. LICM took
;; it for element storage from then on, and before: a store in `v` did not hold
;; back the load through `r2`.
;; Expected exit 155 at --opt-level 0, 1, 2 and s (opt2 and opts exited 20).
(defstruct V
  (n i64)
  (d (__tl_dyn-array i64))
  (e (__tl_dyn-array i64)))

(define (f [k : i64]) : i64
  (let
    [v : V (V 0 (__tl_make-array i64 4) (__tl_make-array i64 4))]
    [w : V (V 0 (__tl_make-array i64 4) (__tl_make-array i64 4))]
    [x : V (V 0 (__tl_make-array i64 4) (__tl_make-array i64 4))]
    [dw : (MutPtr (MutPtr i64))
      (unsafe
        (ptr-cast (ptr-addr-of v.d) : (MutPtr (MutPtr i64))))]
    [ew : (MutPtr (MutPtr i64))
      (unsafe
        (ptr-cast (ptr-addr-of v.e) : (MutPtr (MutPtr i64))))]
    [xe
      (unsafe
        (ptr-cast (ptr-addr-of x.e) : (MutPtr (&mut w V))))]
    [d : (MutPtr i64)
      (unsafe
        (ptr-read dw))]
    [e : (MutPtr i64)
      (unsafe
        (ptr-read ew))]
    [i : i64 0]
    [s : i64 0]
    (unsafe
      (ptr-write! d 5))
    (unsafe
      (ptr-write! e 50))
    (let
      [r2
        (if (> k 3)
          (&mut v)
          (&mut w))]
      (while (< i k)
        (set! s (+ s (array-ref r2.d 0)))
        (unsafe
          (ptr-write! dw e))
        (set! i (+ i 1)))
      (unsafe
        (ptr-write! xe r2))
      (+ s (array-ref x.e 0)))))

(define (main) : i64
  (f 4))