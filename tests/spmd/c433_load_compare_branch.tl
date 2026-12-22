;; #12497: with every register occupied, a load+compare+branch borrows one for
;; its spilled pointer. It took the register holding the compared value, so the
;; branch compared the pointer with its own target.
(define (spilled-compares
  [p0 : (& l i64)]
  [p1 : (& l i64)]
  [p2 : (& l i64)]
  [p3 : (& l i64)]
  [a : i64]
  [b : i64]
  [c : i64]
  [d : i64]
  [e : i64]
  [f : i64]
  [g : i64]
  [h : i64]
  [k : i64]
  [src : (& (Slice u32))]
  [lanes : (& (Slice u32))]
  [dst : (&mut (Slice u32))]
  [n : i64])
  (:cold) : i64
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (bit-xor
        (spmd-broadcast (array-ref src i) 0)
        (array-ref lanes (program-index)))))
  (let
    [w0 : i64 a]
    [w1 : i64 b]
    [w2 : i64 c]
    [w3 : i64 d]
    [w4 : i64 e]
    [w5 : i64 f]
    [w6 : i64 g]
    [w7 : i64 h]
    [w8 : i64 k]
    [round : i64 0]
    [acc : i64 0]
    [r0 p0]
    [r1 p1]
    [r2 p2]
    [r3 p3]
    (while (< round 1)
      (when (= (deref r2) w1) (+= acc w3))
      (when (!= (deref r1) w0) (+= acc w0))
      (when (<= (deref r3) w1) (+= acc w7))
      (when (< (deref r0) w1) (+= acc w2) (+= w5 1))
      (when (!= (deref r3) w7) (+= acc w0))
      (+= w0 (bit-and acc 7))
      (+= w1 (bit-and acc 3))
      (+= w2 (bit-and acc 3))
      (+= w3 (bit-and acc 1))
      (+= w4 (bit-and acc 7))
      (+= w5 (bit-and acc 7))
      (+= w6 (bit-and acc 3))
      (+= w7 (bit-and acc 1))
      (+= w8 (bit-and acc 1))
      (let
        [first r0]
        (set! r0 r1)
        (set! r1 r2)
        (set! r2 r3)
        (set! r3 first))
      (+= round 1))
    (+ acc (+ w0 (+ w1 (+ w2 (+ w3 (+ w4 (+ w5 (+ w6 (+ w7 w8)))))))))))

(define (main) : i64
  (let
    [src (make-array u32 32)]
    [lanes (make-array u32 32)]
    [dst (make-array u32 32)]
    [q0 : i64 54]
    [q1 : i64 24]
    [q2 : i64 48]
    [q3 : i64 56]
    (if (=
      (spilled-compares
        (& q0)
        (& q1)
        (& q2)
        (& q3)
        26
        2
        16
        32
        31
        58
        50
        53
        37
        (& src)
        (& lanes)
        (&mut dst)
        16)
      369)
      42
      1)))