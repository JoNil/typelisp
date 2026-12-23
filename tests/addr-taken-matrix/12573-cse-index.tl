;; #12573: the index `i` is changed through its address between the two offsets.
;; Load CSE took both pointers for the same element.
;; Expected exit 22 at --opt-level 0, 1, 2 and s (all but opt0 exited 7).
(defstruct V
  (a i64)
  (b i64)
  (c i64))

(define (g [x : i64])
  (:cold) : i64
  (let
    [l : V (V 11 22 33)]
    [i : i64 0]
    [pi : (MutPtr i64)
      (unsafe
        (ptr-addr-of i))]
    [b0 : (MutPtr i64)
      (unsafe
        (ptr-addr-of l.a))]
    [q1 : (MutPtr i64)
      (unsafe
        (ptr-offset b0 i))]
    (unsafe
      (ptr-write! pi 1))
    (let
      [q2 : (MutPtr i64)
        (unsafe
          (ptr-offset b0 i))]
      (unsafe
        (ptr-write! q1 x))
      (unsafe
        (ptr-read q2)))))

(define (main) : i64
  (g 7))