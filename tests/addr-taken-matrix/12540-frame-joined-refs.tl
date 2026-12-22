;; #12540: no address of a reference is taken here. `r2` is one of two references
;; to locals, and LICM moved the load of its data word past the store in `v`.
;; Expected exit 155 at --opt-level 0, 1, 2 and s (opt2 exited 20).
(defstruct V
  (n i64)
  (d (__tl_dyn-array i64))
  (e (__tl_dyn-array i64)))

(define (f [k : i64]) : i64
  (let
    [v : V (V 0 (__tl_make-array i64 4) (__tl_make-array i64 4))]
    [w : V (V 0 (__tl_make-array i64 4) (__tl_make-array i64 4))]
    [dw : (MutPtr (MutPtr i64))
      (unsafe
        (ptr-cast (ptr-addr-of v.d) : (MutPtr (MutPtr i64))))]
    [ew : (MutPtr (MutPtr i64))
      (unsafe
        (ptr-cast (ptr-addr-of v.e) : (MutPtr (MutPtr i64))))]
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
          (&mut v.d)
          (&mut w.d))]
      (while (< i k)
        (set! s (+ s (array-ref r2 0)))
        (unsafe
          (ptr-write! dw e))
        (set! i (+ i 1)))
      s)))

(define (main) : i64
  (f 4))