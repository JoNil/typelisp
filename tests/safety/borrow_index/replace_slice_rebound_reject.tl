;; `replace!` through a slice the index rebinds while it borrows the old one.
(define (go
  [t : (&mut r (Slice i64))]
  [u : (&mut r (Slice i64))]
  [z : (&mut r i64)]) : i64
  (let
    [s (slice-mut-view t 0 2)]
    [y z]
    (replace!
      (array-ref
        s
        (begin
          (set! s u)
          (set! y (&mut (array-ref t 1)))
          1))
      5)
    (deref y)))

(define (main) : i64
  (let
    [m : (Array i64 2) (array 0 0)]
    [n : (Array i64 2) (array 0 0)]
    [z : i64 0]
    (go (&mut m) (&mut n) (&mut z))))