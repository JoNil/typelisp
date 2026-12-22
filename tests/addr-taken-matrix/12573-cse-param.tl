;; #12573: the parameter `a` is moved to the struct of `b` through its address.
;; `q` still points into the old struct, but load CSE took the address of `a.n`
;; for the same word before and after the move.
;; Expected exit 33 at --opt-level 0, 1, 2 and s (all but opt0 exited 7).
(defstruct V
  (n i64)
  (m i64))

(define (g [a : (&mut V)] [b : (&mut V)] [k : i64])
  (:cold) : i64
  (let
    [q (&mut a.n)]
    [p
      (unsafe
        (ptr-cast (ptr-addr-of a) : (MutPtr (MutPtr V))))]
    [pb
      (unsafe
        (ptr-cast (ptr-addr-of b) : (MutPtr (MutPtr V))))]
    (unsafe
      (ptr-write! p (ptr-read pb)))
    (set! (deref q) k)
    a.n))

(define (main) : i64
  (let
    [v : V (V 11 22)]
    [w : V (V 33 44)]
    (g (&mut v) (&mut w) 7)))