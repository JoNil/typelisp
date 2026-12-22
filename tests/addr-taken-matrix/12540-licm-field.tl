;; #12540: as 12540-licm-length, but the store through `p` changes the plain
;; field `m`, which lies next to the array header that `r` points at.
;; Expected exit 6 at --opt-level 0, 1, 2 and s.
(defstruct V
  (m i64)
  (d (__tl_dyn-array i64)))

(define (f [v : (&mut V)]) : i64
  (let
    [r (&mut v.d)]
    [i : i64 0]
    [s : i64 0]
    [p
      (unsafe
        (ptr-cast (ptr-addr-of r) : (Ptr (MutPtr i64))))]
    (while (< i 4)
      (unsafe
        (ptr-write! (ptr-offset (ptr-read p) -1) i))
      (set! s (+ s v.m))
      (set! i (+ i 1)))
    s))

(define (main) : i64
  (let
    [v : V (V 9 (__tl_make-array i64 9))]
    (f (&mut v))))