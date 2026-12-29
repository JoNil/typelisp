(define (run
  [r1 : (&mut r i64)]
  [r2 : (&mut r i64)]
  [r3 : (&mut r i64)]
  [i : i64]) : i64
  (let
    [v : (Array (&mut r i64) 2) (array r1 r2)]
    (set!
      (deref (array-ref v i))
      (begin
        (set! (array-ref v 0) r3)
        9))
    (deref (array-ref v 0))))

(define (main) : i64
  (let
    [a : i64 1]
    [b : i64 2]
    [c : i64 3]
    (run (&mut a) (&mut b) (&mut c) 0)))