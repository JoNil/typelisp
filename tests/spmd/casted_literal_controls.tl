(define (controls [dst : (&mut (Slice f64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (let
        [letter : f64 (cast 'A' : f64)]
        [nested : f64 (cast (ann (ann 16777217.0 : f32) : f32) : f64)]
        [unsigned : f64 (cast (ann 9223372036854775808 : u64) : f64)]
        (+ letter (+ (- nested 16777216.0) (- unsigned 9223372036854775808.0)))))))

(define (main) : i64
  (let
    [dst (make-array f64 10)]
    (controls (&mut dst) 9)
    (if (and
      (= (array-ref dst 0) 65.0)
      (= (array-ref dst 8) 65.0)
      (= (array-ref dst 9) 0.0))
      42
      1)))