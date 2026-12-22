;; #12573: `r` is moved through its address by a store of another type. Load CSE
;; still gave the second read through `r` the value of the first one.
;; Expected exit 34 at --opt-level 0, 1, 2 and s (opts exited 33).
(define (g [a : (MutPtr i32)] [b : (MutPtr i32)])
  (:cold) : i64
  (let
    [r : (MutPtr i32) a]
    [p0 : (MutPtr (MutPtr i32))
      (unsafe
        (ptr-addr-of r))]
    [p1 : (MutPtr (MutPtr i32))
      (unsafe
        (ptr-offset p0 1))]
    [pf : (MutPtr (MutPtr i32))
      (unsafe
        (ptr-offset p1 -1))]
    [u : i32
      (unsafe
        (ptr-read r))]
    (unsafe
      (ptr-write! pf b))
    (+
      (* 10 (cast u : i64))
      (cast
        (unsafe
          (ptr-read r))
        : i64))))

(define (main) : i64
  (let
    [v : i32 3]
    [w : i32 4]
    (unsafe
      (g (ptr-addr-of v) (ptr-addr-of w)))))