;; #12492: the SSE2 kernel reloaded `t` into the register holding `b` and then
;; read `t` at `i` where it wanted `b` at `i`. Lanes 0 to 3 of one gang; exits
;; 42 when all three outputs match, else with the first check that failed. Not
;; for scalar mode, where the lane index is always 0.
(define (broadcast-and-mix
  [a : (& (Slice u32))]
  [b : (& (Slice u32))]
  [t : (& (Slice u32))]
  [lane : i64]
  [first-a : (&mut (Slice u32))]
  [first-b : (&mut (Slice u32))]
  [mixed : (&mut (Slice u32))]
  [start : i64]
  [end : i64])
  (:cold) : unit
  (foreach
    ([i : i64 start end])
    (begin
      (set! (array-ref first-a i) (spmd-broadcast (array-ref a i) lane))
      (set! (array-ref first-b i) (spmd-broadcast (array-ref b i) lane))
      (set!
        (array-ref mixed i)
        (bit-xor
          (array-ref a i)
          (bit-xor (array-ref t (program-index)) (array-ref b i)))))))

(define (main) : i64
  (let
    [a (make-array u32 8)]
    [b (make-array u32 8)]
    [t (make-array u32 8)]
    [first-a (make-array u32 8)]
    [first-b (make-array u32 8)]
    [mixed (make-array u32 8)]
    [j : i64 0]
    (while (< j 8)
      (set! (array-ref a j) (cast (+ j 1) : u32))
      (set! (array-ref b j) (cast (+ j 17) : u32))
      (set! (array-ref t j) (cast (+ j 65) : u32))
      (+= j 1))
    (broadcast-and-mix
      (& a)
      (& b)
      (& t)
      0
      (&mut first-a)
      (&mut first-b)
      (&mut mixed)
      0
      4)
    (set! j 0)
    (while (< j 4)
      (when (!= (array-ref first-a j) (cast 1 : u32)) (return 1))
      (when (!= (array-ref first-b j) (cast 17 : u32)) (return 2))
      (when
        (!=
          (array-ref mixed j)
          (bit-xor (array-ref a j) (bit-xor (array-ref t j) (array-ref b j))))
        (return (+ 10 j)))
      (+= j 1))
    42))