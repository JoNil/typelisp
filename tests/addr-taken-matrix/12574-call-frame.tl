;; #12574: `r` starts in the frame of `g` and is moved to the caller's struct, so
;; the call summary said that `g` writes nothing its caller can see.
;; Expected exit 5 at --opt-level 0, 1, 2 and s (opt2 and opts exited 33).
(defstruct V
  (n i64)
  (m i64)
  (k i64))

(define (g [b : (MutPtr i64)])
  (:cold) : unit
  (let
    [l : V (V 1 2 3)]
    [r : (MutPtr i64)
      (unsafe
        (ptr-addr-of l.n))]
    [p : (MutPtr (MutPtr i64))
      (unsafe
        (ptr-addr-of r))]
    (unsafe
      (ptr-write! p b))
    (unsafe
      (ptr-write! r 5))))

(define (main) : i64
  (let
    [w : V (V 33 44 55)]
    (unsafe
      (g (ptr-addr-of w.n)))
    w.n))