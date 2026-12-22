;; #12492: reads past the end of `t`, in safe code. `t` has 16 elements and only
;; its first lanes are ever indexed, but the SSE2 and AVX2 kernels read `t` at
;; `i`, up to 63, where they wanted `b` at `i`. `marked` lies past `t` and must
;; never be read: every other input is zero, so any nonzero output came from it.
;; Exits 42, or 77 when `marked` was read.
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

(define (fill [xs : (&mut (Slice u32))] [n : i64])
  (:cold) : unit
  (let
    [j : i64 0]
    (while (< j n)
      (set! (array-ref xs j) (cast 77 : u32))
      (+= j 1))))

(define (main) : i64
  (let
    [a (make-array u32 64)]
    [b (make-array u32 64)]
    [first-a (make-array u32 64)]
    [first-b (make-array u32 64)]
    [mixed (make-array u32 64)]
    [marked (make-array u32 64)]
    [t (make-array u32 16)]
    [j : i64 0]
    [seen : i64 42]
    (fill (&mut marked) 64)
    (broadcast-and-mix
      (& a)
      (& b)
      (& t)
      0
      (&mut first-a)
      (&mut first-b)
      (&mut mixed)
      0
      64)
    (while (< j 64)
      (when
        (!= (array-ref mixed j) (cast 0 : u32))
        (set! seen (cast (array-ref mixed j) : i64)))
      (+= j 1))
    (if (= (array-ref marked 0) (cast 77 : u32))
      seen
      3)))