;; #12574: as 12574-call-frame, but `ping` only passes the moved reference on, to
;; a function of the same call cycle that writes through it.
;; Expected exit 8 at --opt-level 0, 1, 2 and s (opt2 and opts exited 33).
(defstruct V
  (n i64)
  (m i64)
  (k i64))

(define (pong [q : (&mut i64)] [b : (&mut V)] [k : i64])
  (:cold) : unit
  (begin
    (set! (deref q) (+ k 5))
    (when (> k 9) (ping b (- k 1)))))

(define (ping [b : (&mut V)] [k : i64])
  (:cold) : unit
  (let
    [l : V (V 1 2 3)]
    [o : V (V 1 2 3)]
    [r (&mut l.n)]
    [s (&mut b.n)]
    [p
      (unsafe
        (ptr-cast (ptr-addr-of r) : (MutPtr (MutPtr i64))))]
    [t
      (unsafe
        (ptr-cast (ptr-addr-of s) : (MutPtr (MutPtr i64))))]
    (unsafe
      (ptr-write! p (ptr-read t)))
    (pong r (&mut o) k)))

(define (main) : i64
  (let
    [w : V (V 33 44 55)]
    (ping (&mut w) 3)
    w.n))