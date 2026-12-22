;; #12540: as 12540-late-store-store, with a joined pointer.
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
    [ww : (MutPtr (MutPtr i64))
      (unsafe
        (ptr-cast (ptr-addr-of w.d) : (MutPtr (MutPtr i64))))]
    [xe : (MutPtr (MutPtr (MutPtr i64)))
      (unsafe
        (ptr-cast (ptr-addr-of x.e) : (MutPtr (MutPtr (MutPtr i64)))))]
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
      [p
        (if (> k 3)
          dw
          ww)]
      (while (< i k)
        (set! s (+ s (array-ref v.d 0)))
        (unsafe
          (ptr-write! p e))
        (set! i (+ i 1)))
      (unsafe
        (ptr-write! xe p))
      s)))

(define (main) : i64
  (f 4))