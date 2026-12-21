;; A value-let must round at f32 before widening. Nine elements exercise a
;; full gang and a one-element tail at every f64 SIMD width.
(define (fill [dst : (&mut (Slice f64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (let
        [weight : f64 (cast (ann 16777217.0 : f32) : f64)]
        (+ weight 1.0)))))

(define (masked [dst : (&mut (Slice f64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (when (!= i 1) (set! (array-ref dst i) (cast 4294967297 : f64)))))

(define (letters [dst : (&mut (Slice i64))] [n : i64]) : unit
  (foreach
    ([i : i64 0 n])
    (set!
      (array-ref dst i)
      (let
        [code : i64 (cast 'A' : i64)]
        (+ code 1)))))

(define (main) : i64
  (let
    [dst (make-array f64 10)]
    [codes (make-array i64 10)]
    (fill (&mut dst) 9)
    (unless
      (and (= (array-ref dst 0) 16777217.0) (= (array-ref dst 8) 16777217.0))
      (return 1))
    (letters (&mut codes) 9)
    (unless
      (and (= (array-ref codes 0) 66) (= (array-ref codes 8) 66))
      (return 2))
    (masked (&mut dst) 9)
    (if (and
      (= (array-ref dst 0) 4294967297.0)
      (= (array-ref dst 1) 16777217.0)
      (= (array-ref dst 8) 4294967297.0)
      (= (array-ref dst 9) 0.0))
      42
      3)))