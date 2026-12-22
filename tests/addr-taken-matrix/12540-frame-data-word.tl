;; #12540: `r` was handed to a call by address, so LICM knows nothing about its
;; copy `r2`. It must then assume that `r2` may point at the local `v`, whose data
;; word the loop replaces.
;; Expected exit 155 at --opt-level 0, 1, 2 and s.
(defstruct V
  (n i64)
  (d (__tl_dyn-array i64))
  (e (__tl_dyn-array i64)))

(define (keep [p : (MutPtr (MutPtr i64))])
  (:cold) : i64
  (unsafe
    (ptr-read (ptr-offset (ptr-read p) 1))))

(define (f [k : i64]) : i64
  (let
    [v : V (V 0 (__tl_make-array i64 4) (__tl_make-array i64 4))]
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
      [r (&mut v.d)]
      [p
        (unsafe
          (ptr-cast (ptr-addr-of r) : (MutPtr (MutPtr i64))))]
      [z (keep p)]
      [r2 r]
      (while (< i k)
        (set! s (+ s (array-ref r2 0)))
        (unsafe
          (ptr-write! dw e))
        (set! i (+ i 1)))
      (+ s (- z 4)))))

(define (main) : i64
  (f 4))