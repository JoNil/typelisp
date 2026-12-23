;; #12540: `r` first points at `a`, and the store through `p` makes it point at
;; `b`. LICM still took a store through `r` for a store in `a`, so it moved the
;; load of `b.n` out of the loop.
;; Expected exit 6 at --opt-level 0, 1, 2 and s.
(defstruct V
  (n i64)
  (d (__tl_dyn-array i64)))

(define (f [k : i64]) : i64
  (let
    [a : V (V 1 (__tl_make-array i64 1))]
    [b : V (V 9 (__tl_make-array i64 1))]
    [r : (MutPtr i64)
      (unsafe
        (ptr-cast (ptr-addr-of a) : (MutPtr i64)))]
    [p : (MutPtr (MutPtr i64))
      (unsafe
        (ptr-addr-of r))]
    [i : i64 0]
    [s : i64 0]
    (unsafe
      (ptr-write! p (ptr-cast (ptr-addr-of b) : (MutPtr i64))))
    (while (< i k)
      (unsafe
        (ptr-write! r i))
      (set! s (+ s b.n))
      (set! i (+ i 1)))
    (+ s (- a.n 1))))

(define (main) : i64
  (let
    [xs : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    (f (array-length xs))))