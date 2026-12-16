;; Win64 form (a) shrink-wrap: a cold frontier makes the saving block cold.
;; Cold-block sinking must stop at the saving block, which carries the prologue
;; and the .pdata row start; framed blocks before it would run and unwind with
;; no row at their return PCs (#11985). The last match arm is a warm framed
;; block, and `f` is reached from `main` with a non-constant guard result.
(define (cold [x : i64])
  (:cold) : i64
  (+ (* x 3) 7))

(define (f [q : i64] [r : i64] [w : (MutPtr i64)]) : i64
  (when (< q 0) (return 0))
  (let
    [k : i64 (cold r)]
    (let
      [j : i64 0]
      (while (< j q)
        (set! r (bit-xor r (+ j k)))
        (set! j (+ j 1))))
    (match (bit-and r 3)
      [0 (cold k)]
      [1 (cold (+ k 1))]
      [2 (cold (+ k 2))]
      [_
        (unsafe
          (ptr-read w))])))

(define (main) : i64
  (f
    1
    4
    (unsafe
      (int->ptr (cast 8 : u64) : (MutPtr i64)))))