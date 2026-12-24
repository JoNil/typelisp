;; The index rebinds the slice variable the borrow goes through.
(define (go [t : (&mut r (Slice i64))] [u : (&mut r (Slice i64))]) : i64
  (let
    [s (slice-mut-view t 0 2)]
    (let
      [x
        (&mut
          (array-ref
            s
            (begin
              (set! s u)
              1)))]
      (set! (array-ref t 1) 5)
      (deref x))))

(define (main) : i64
  (let
    [m : (Array i64 2) (array 0 0)]
    [n : (Array i64 2) (array 0 0)]
    (go (&mut m) (&mut n))))