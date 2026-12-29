;; The index swaps the box through a function it calls.
(define (swap!
  [x : (&mut (Box (Array i64 2)))]
  [y : (&mut (Box (Array i64 2)))]) : i64
  (let
    [o (replace! (deref x) (box (array 0 0)))]
    (set! (deref x) (replace! (deref y) o))
    1))

(define (main) : i64
  (let
    [b : (Box (Array i64 2)) (box (array 0 0))]
    [c : (Box (Array i64 2)) (box (array 0 0))]
    (let
      [x (&mut (array-ref (deref b) (swap! (&mut b) (&mut c))))]
      [y (&mut (array-ref (deref c) 1))]
      (set! (deref x) 7)
      (deref y))))