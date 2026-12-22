;; #12573: `r` first points at `l.n`, and the store through `p` makes it point at
;; `o`. Load CSE still took the store through `r` for a store in `l.n`.
;; Expected exit 1 at --opt-level 0, 1, 2 and s (all but opt0 exited 7).
(defstruct V
  (n i64)
  (m i64)
  (k i64))

(define (g [x : i64])
  (:cold) : i64
  (let
    [l : V (V 1 2 3)]
    [o : i64 4]
    [r : (MutPtr i64)
      (unsafe
        (ptr-addr-of l.n))]
    [p : (MutPtr (MutPtr i64))
      (unsafe
        (ptr-addr-of r))]
    (unsafe
      (ptr-write! p (ptr-addr-of o)))
    (unsafe
      (ptr-write! r x))
    l.n))

(define (main) : i64
  (g 7))