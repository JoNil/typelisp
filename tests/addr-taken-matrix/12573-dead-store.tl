;; #12573: the first store through `r` goes to `o` and the second one to `l.n`.
;; Dead-store removal took both for stores in `l.n` and dropped the first.
;; Expected exit 57 at --opt-level 0, 1, 2 and s (all but opt0 exited 47).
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
      (ptr-write! r 5))
    (set! l.n x)
    (+ l.n (* 10 o))))

(define (main) : i64
  (g 7))