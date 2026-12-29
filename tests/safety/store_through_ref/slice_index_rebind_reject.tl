(define (go [t : (&mut r (Slice i64))] [u : (&mut r (Slice i64))]) : i64
  (let
    [s (slice-mut-view t 0 2)]
    (set!
      (array-ref
        s
        (begin
          (set! s u)
          1))
      99)
    (array-ref s 1)))

(define (main) : i64
  (let
    [a : (Array i64 2) (array 1 2)]
    [b : (Array i64 2) (array 3 4)]
    (go (&mut a) (&mut b))))