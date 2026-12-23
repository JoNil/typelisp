;; #12540: the parameter `r` is moved to the local `v` through its address, so its
;; copy `r2` no longer points at what the caller passed.
;; Expected exit 155 at --opt-level 0, 1, 2 and s (opt2 exited 20).
(defstruct V
  (n i64)
  (d (__tl_dyn-array i64))
  (e (__tl_dyn-array i64)))

(define (set [p : (MutPtr (MutPtr i64))] [q : (MutPtr i64)])
  (:cold) : unit
  (unsafe
    (ptr-write! p q)))

(define (f [r : (&mut (__tl_dyn-array i64))] [k : i64]) : i64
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
    [p
      (unsafe
        (ptr-cast (ptr-addr-of r) : (MutPtr (MutPtr i64))))]
    [i : i64 0]
    [s : i64 0]
    (unsafe
      (ptr-write! d 5))
    (unsafe
      (ptr-write! e 50))
    (set
      p
      (unsafe
        (ptr-cast dw : (MutPtr i64))))
    (let
      [r2 r]
      (while (< i k)
        (set! s (+ s (array-ref r2 0)))
        (unsafe
          (ptr-write! dw e))
        (set! i (+ i 1)))
      s)))

(define (main) : i64
  (let
    [a : (__tl_dyn-array i64) (__tl_make-array i64 4)]
    (f (&mut a) 4)))