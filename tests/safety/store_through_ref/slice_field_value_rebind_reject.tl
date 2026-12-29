(defstruct H
  (:lifetimes r)
  (s (&mut r (Slice i64))))

(define (go [t : (&mut r (Slice i64))] [u : (&mut r (Slice i64))]) : i64
  (let
    [h (H (slice-mut-view t 0 2))]
    (set!
      (array-ref h.s 1)
      (begin
        (set! h.s u)
        99))
    (array-ref h.s 1)))

(define (main) : i64
  (let
    [a : (Array i64 2) (array 1 2)]
    [b : (Array i64 2) (array 3 4)]
    (go (&mut a) (&mut b))))